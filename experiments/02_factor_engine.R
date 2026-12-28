# ==============================================================================
# 02_factor_engine.R
# Extended market preparation, 12-factor Alpha158-derived library,
# cross-sectional rank/z-score normalization, and 6 multi-factor scoring models.
# Zero look-ahead bias guaranteed across all dynamic/ML weighting schemes.
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(nanoparquet)
  library(glmnet)
})

# Extended prepare_market preserving volume & raw trading amount (turnover proxy)
# Also supports flexible adjustments (uses regular adjustments where date overlaps)
prepare_market_ext <- function(settings, dates, apply_adjustments = TRUE) {
  members <- read_membership(settings$membership_file, settings$start, settings$end)
  if (apply_adjustments && file.exists(settings$adjustments_file)) {
    membership <- member_calendar(members, dates, settings$adjustments_file)
  } else {
    membership <- members[, .(date = dates[dates >= start & dates <= end]),
      by = .(code, start, end)][, .(date, code)]
    setkey(membership, code, date)
  }

  stocks <- lapply(unique(membership$code), function(symbol) {
    path <- file.path(settings$source_dir, paste0(symbol, ".parquet"))
    if (!file.exists(path)) stop("Missing price data for: ", path)
    d <- as.data.table(nanoparquet::read_parquet(path))
    d[, date := as.Date(date)]
    setorder(d, date)
    valid <- is.finite(d$close) & d$close > 0 & is.finite(d$factor) & d$factor > 0
    tradable <- valid & is.finite(d$volume) & d$volume > 0
    if ("paused" %in% names(d)) tradable <- tradable & (is.na(d$paused) | d$paused == 0)
    is_st <- if ("is_st" %in% names(d)) d$is_st else rep(NA_real_, nrow(d))
    d[, `:=`(
      amount   = close * volume,
      eligible = tradable & cumsum(valid & date >= settings$start) >= settings$minimum_history &
                 (is.na(is_st) | is_st == 0),
      is_st    = is_st
    )]
    selected <- match(dates, d$date)
    stock <- d[selected, .(open, high, low, close, volume, amount, factor, is_st, eligible)]
    stock[, `:=`(date = dates, code = symbol)]
    rows <- membership[.(symbol), date]
    stock[, `:=`(
      in_index = date %in% rows,
      eligible = !is.na(eligible) & eligible & date %in% rows
    )]
    for (field in c("open", "high", "low", "close")) {
      set(stock, j = field, value = stock[[field]] * stock$factor)
    }
    stock
  })
  rbindlist(stocks)
}

# Helper: fast rolling correlation between two vectors of equal length
roll_cor_vec <- function(x, y, n = 20L) {
  len <- length(x)
  out <- rep(NA_real_, len)
  if (len < n) return(out)
  # Use rolling sums via frollsum for speed & exactness
  ok <- is.finite(x) & is.finite(y)
  xv <- ifelse(ok, x, NA_real_)
  yv <- ifelse(ok, y, NA_real_)
  sx  <- frollsum(xv, n, align = "right", na.rm = FALSE)
  sy  <- frollsum(yv, n, align = "right", na.rm = FALSE)
  sxx <- frollsum(xv * xv, n, align = "right", na.rm = FALSE)
  syy <- frollsum(yv * yv, n, align = "right", na.rm = FALSE)
  sxy <- frollsum(xv * yv, n, align = "right", na.rm = FALSE)
  num <- n * sxy - sx * sy
  den <- sqrt(pmax(0, (n * sxx - sx * sx) * (n * syy - sy * sy)))
  res <- ifelse(den > 1e-12, num / den, NA_real_)
  res
}

# Compute all 12 Alpha158-inspired factors + forward returns (for IC / OOS training)
compute_factor_panel <- function(market, signal_dates) {
  setorder(market, code, date)

  panel <- market[, {
    n <- .N
    ret1 <- close / shift(close, 1L) - 1
    ret1[!is.finite(ret1)] <- NA_real_

    hi60 <- frollapply(high, 60L, function(v) if (any(!is.finite(v))) NA_real_ else max(v), align = "right")
    lo60 <- frollapply(low,  60L, function(v) if (any(!is.finite(v))) NA_real_ else min(v), align = "right")
    hi20 <- frollapply(high, 20L, function(v) if (any(!is.finite(v))) NA_real_ else max(v), align = "right")
    lo20 <- frollapply(low,  20L, function(v) if (any(!is.finite(v))) NA_real_ else min(v), align = "right")

    sd20 <- frollapply(close, 20L, function(v) if (any(!is.finite(v))) NA_real_ else stats::sd(v), align = "right")
    sd60 <- frollapply(close, 60L, function(v) if (any(!is.finite(v))) NA_real_ else stats::sd(v), align = "right")
    ma20 <- frollmean(close, 20L, align = "right", na.rm = FALSE)

    max20 <- frollapply(ret1, 20L, function(v) if (any(!is.finite(v))) NA_real_ else max(v), align = "right")
    vma5  <- frollmean(volume, 5L,  align = "right", na.rm = FALSE)
    vma20 <- frollmean(volume, 20L, align = "right", na.rm = FALSE)
    corr20 <- roll_cor_vec(close, log1p(pmax(volume, 0)), 20L)

    illiq_d <- ifelse(is.finite(ret1) & is.finite(amount) & amount > 0, abs(ret1) / (amount / 1e6), NA_real_)
    amihud20 <- frollmean(illiq_d, 20L, align = "right", na.rm = FALSE)

    # Forward returns (open_{t+1} to close_{t+h} or close_t to close_{t+h})
    # For signal formed at close_t, next-open-to-close_h realistic forward returns AND close-to-close
    fwd_1d  <- shift(close, -1L)  / close - 1
    fwd_5d  <- shift(close, -5L)  / close - 1
    fwd_10d <- shift(close, -10L) / close - 1
    fwd_20d <- shift(close, -20L) / close - 1
    fwd_60d <- shift(close, -60L) / close - 1

    # Also executable forward 1d return from next day's open to next day's close / open_{t+2}
    next_open <- shift(open, -1L)
    fwd_exec_5d  <- shift(open, -6L)  / next_open - 1
    fwd_exec_10d <- shift(open, -11L) / next_open - 1

    keep <- which(eligible & date %in% signal_dates)
    list(
      date        = date[keep],
      ROC60       = (shift(close, 60L) / close)[keep],
      ROC20       = (shift(close, 20L) / close)[keep],
      RSV60       = ((close - lo60) / (hi60 - lo60 + 1e-12))[keep],
      STD20       = (sd20 / close)[keep],
      ROC5        = (close / shift(close, 5L) - 1)[keep],
      STD60       = (sd60 / close)[keep],
      MAX20       = max20[keep],
      BIAS20      = (close / ma20 - 1)[keep],
      RSV20       = ((close - lo20) / (hi20 - lo20 + 1e-12))[keep],
      VROC20      = (vma5 / (vma20 + 1e-12))[keep],
      CORR20      = corr20[keep],
      AMIHUD20    = amihud20[keep],
      fwd_1d      = fwd_1d[keep],
      fwd_5d      = fwd_5d[keep],
      fwd_10d     = fwd_10d[keep],
      fwd_20d     = fwd_20d[keep],
      fwd_60d     = fwd_60d[keep],
      fwd_exec_5d = fwd_exec_5d[keep],
      fwd_exec_10d = fwd_exec_10d[keep]
    )
  }, by = code]

  setorder(panel, date, code)
  panel
}

FACTOR_NAMES_ALL <- c(
  "ROC60", "ROC20", "RSV60", "STD20",
  "ROC5", "STD60", "MAX20", "BIAS20", "RSV20", "VROC20", "CORR20", "AMIHUD20"
)

FACTOR_META <- data.table(
  factor = FACTOR_NAMES_ALL,
  label_cn = c(
    "60日倒数动量 (ROC60)", "20日倒数动量 (ROC20)", "60日价格分位 (RSV60)", "20日归一化波动 (STD20)",
    "5日短期反转 (ROC5)", "60日归一化波动 (STD60)", "20日最大单日涨幅 (MAX20)", "20日均线乖离 (BIAS20)",
    "20日价格分位 (RSV20)", "20日异常成交量比 (VROC20)", "20日量价相关性 (CORR20)", "20日Amihud非流动性 (AMIHUD20)"
  ),
  category = c(
    "动量趋势", "动量趋势", "动量趋势", "防御低波",
    "短期反转", "防御低波", "防御低波", "动量趋势",
    "动量趋势", "量价流动", "量价流动", "量价流动"
  ),
  is_base = c(rep(TRUE, 4L), rep(FALSE, 8L)),
  econ_sign = c(-1, -1, +1, -1, -1, -1, -1, -1, +1, -1, -1, -1)
)

# Cross-sectional centered rank standardization matching R/strategy.R exactly
rank_center_vec <- function(x) {
  x[!is.finite(x)] <- NA_real_
  r <- frank(x, ties.method = "average", na.last = "keep")
  r <- (r - 0.5) / max(1L, sum(is.finite(r))) - 0.5
  r[is.na(r)] <- 0
  r
}

add_ranked_factors <- function(panel, factors = FACTOR_NAMES_ALL) {
  rp <- copy(panel)
  r_cols <- paste0("r_", factors)
  rp[, (r_cols) := lapply(.SD, rank_center_vec), by = date, .SDcols = factors]
  rp
}

# Build score table from fixed weights on ranked factors
score_from_weights <- function(rp, weights_named) {
  r_cols <- paste0("r_", names(weights_named))
  sc <- round(drop(as.matrix(rp[, ..r_cols]) %*% as.numeric(weights_named)), 12L)
  out <- data.table(date = rp$date, code = rp$code, score = sc)
  setorder(out, date, -score, code)
  out
}

# M3: Strictly Out-Of-Sample Rolling ICIR Dynamic Weighting on the 4 base factors
# On signal date t, only forward returns realized on or before t (i.e., signal dates <= t - horizon)
# are observable! Zero look-ahead bias.
score_dynamic_icir <- function(rp, factors = c("ROC60", "ROC20", "RSV60", "STD20"),
                               horizon = 10L, window = 120L,
                               prior_weights = c(ROC60 = -1/9, ROC20 = -1/9, RSV60 = 1/9, STD20 = -2/3)) {
  all_dates <- sort(unique(rp$date))
  # Compute daily Spearman Rank IC for each factor vs fwd_10d
  fwd_col <- paste0("fwd_", horizon, "d")
  ic_dt <- rp[, lapply(.SD, function(x) {
    ok <- is.finite(x) & is.finite(get(fwd_col))
    if (sum(ok) < 30L) return(NA_real_)
    suppressWarnings(cor(x[ok], get(fwd_col)[ok], method = "spearman"))
  }), by = date, .SDcols = factors]
  setorder(ic_dt, date)

  w_list <- vector("list", length(all_dates))
  for (i in seq_along(all_dates)) {
    # Strict lag: only observations whose forward return has finished by date i (i - horizon)
    end_idx <- i - horizon
    start_idx <- max(1L, end_idx - window + 1L)
    if (end_idx < 30L) {
      w <- prior_weights
    } else {
      sub <- ic_dt[start_idx:end_idx, ..factors]
      mu <- vapply(sub, function(v) mean(v, na.rm = TRUE), numeric(1))
      sdv <- vapply(sub, function(v) sd(v, na.rm = TRUE), numeric(1))
      icir <- ifelse(is.finite(sdv) & sdv > 1e-6, mu / sdv, 0)
      # Shrinkage toward prior (50% empirical ICIR + 50% normalized prior) for stability
      if (sum(abs(icir)) > 1e-6) {
        w_emp <- icir / sum(abs(icir))
        w_pri <- prior_weights / sum(abs(prior_weights))
        w <- 0.65 * w_emp + 0.35 * w_pri
        w <- w / sum(abs(w))
      } else {
        w <- prior_weights
      }
    }
    w_list[[i]] <- c(list(date = all_dates[i]), as.list(w))
  }
  w_dt <- rbindlist(w_list)

  # Merge weights onto rp and compute score
  r_cols <- paste0("r_", factors)
  tmp <- merge(rp[, c("date", "code", r_cols), with = FALSE], w_dt, by = "date", sort = FALSE)
  sc <- rep(0, nrow(tmp))
  for (f in factors) {
    sc <- sc + tmp[[paste0("r_", f)]] * tmp[[f]]
  }
  out <- data.table(date = tmp$date, code = tmp$code, score = round(sc, 12L))
  setorder(out, date, -score, code)
  list(scores = out, weights = w_dt)
}

# M5: Strictly Out-Of-Sample Walk-Forward Ridge Regression over all 12 factors
# Refit every `step` trading days on trailing `train_win` days, strictly lagged by `horizon`
score_oos_ridge <- function(rp, factors = FACTOR_NAMES_ALL, horizon = 10L,
                            train_win = 180L, step = 20L, lambda = 0.5) {
  all_dates <- sort(unique(rp$date))
  r_cols <- paste0("r_", factors)
  fwd_col <- paste0("fwd_", horizon, "d")

  # Cross-sectionally rank-normalize target return within each training day to resist outlier distortion
  train_dt <- rp[, c("date", "code", r_cols, fwd_col), with = FALSE]
  train_dt[, y_rank := rank_center_vec(get(fwd_col)), by = date]

  coef_list <- list()
  pred_list <- vector("list", length(all_dates))
  current_beta <- setNames(rep(0, length(factors)), factors)
  # Warm-start fallback before enough training history
  fallback_w <- setNames(FACTOR_META$econ_sign[match(factors, FACTOR_META$factor)], factors)
  fallback_w <- fallback_w / sum(abs(fallback_w))

  for (i in seq_along(all_dates)) {
    d_now <- all_dates[i]
    end_idx <- i - horizon
    if (end_idx >= 60L && ((i - 1L) %% step == 0L || all(current_beta == 0))) {
      start_idx <- max(1L, end_idx - train_win + 1L)
      tr_dates <- all_dates[start_idx:end_idx]
      sub <- train_dt[date %in% tr_dates & is.finite(get(fwd_col))]
      if (nrow(sub) >= 500L) {
        X <- as.matrix(sub[, ..r_cols])
        y <- sub$y_rank
        fit <- glmnet::glmnet(X, y, alpha = 0, lambda = lambda, standardize = FALSE)
        b <- as.numeric(coef(fit))[-1L]
        if (sum(abs(b)) > 1e-8) {
          current_beta <- setNames(b / sum(abs(b)), factors)
        }
      }
    }
    w_use <- if (sum(abs(current_beta)) > 1e-8) current_beta else fallback_w
    coef_list[[i]] <- c(list(date = d_now), as.list(w_use))

    day_sub <- rp[date == d_now, c("date", "code", r_cols), with = FALSE]
    sc <- drop(as.matrix(day_sub[, ..r_cols]) %*% w_use)
    pred_list[[i]] <- data.table(date = day_sub$date, code = day_sub$code, score = round(sc, 12L))
  }

  scores <- rbindlist(pred_list)
  setorder(scores, date, -score, code)
  weights_dt <- rbindlist(coef_list)
  list(scores = scores, weights = weights_dt)
}

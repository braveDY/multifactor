# ==============================================================================
# 03_run_experiments.R
# Comprehensive Experimental Suite for CSI 300 Multi-Factor Stock Selection
# Covers:
#   Exp A: Baseline reproduction audit, rolling CAPM, monthly returns, trade P&L
#   Exp B: Universe board structure, tradability, factor EDA & correlation cluster
#   Exp C: Single-factor IC/RankIC, multi-horizon decay, 10-quantile sort, Fama-MacBeth
#   Exp D: 6 Multi-factor model comparison + Factor ablation & standalone tests
#   Exp E: 2D (top_k x exit_rank) grid sensitivity + Slippage/cost stress test
#   Exp F: Market regime attribution + 300-trial Monte Carlo permutation test
#   Exp G: Extended 8-year multi-cycle out-of-sample backtest (2019-2026)
# ==============================================================================

entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
root <- if (is.na(entry) || !nzchar(entry)) getwd() else dirname(dirname(normalizePath(entry, mustWork = TRUE)))
.libPaths(c(file.path(root, ".library"), .libPaths()))
suppressPackageStartupMessages({
  library(data.table)
  library(nanoparquet)
  library(yaml)
  library(sandwich)
  library(lmtest)
  library(glmnet)
  library(zoo)
})
data.table::setDTthreads(4L)

source(file.path(root, "R/common.R"))
source(file.path(root, "R/market.R"))
source(file.path(root, "R/strategy.R"))
source(file.path(root, "R/auction.R"))
source(file.path(root, "experiments/00_common_plot_theme.R"))
source(file.path(root, "experiments/02_factor_engine.R"))

out_dir <- file.path(root, "output/experiments")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

config <- read_config(root)
calendar <- as.Date(readLines(file.path(root, "data/csi300/trading_calendar.txt")))
index_24_26 <- fread(config$data$benchmark_file, colClasses = c(date = "character"))
index_24_26[, date := as.Date(date)]
setorder(index_24_26, date)

base_date <- max(index_24_26[date < config$backtest$start, date])
last_date <- config$backtest$end
dates <- index_24_26[date >= base_date & date <= last_date, date]
signal_dates <- head(dates, -1L)
bench_prices <- index_24_26$close[match(dates, index_24_26$date)]
bench_nav <- bench_prices / bench_prices[1L]
bench_nav_daily <- bench_nav[-1L]

message("==================================================================")
message("Step 1: Loading market data (2022-09 to 2026-11 for OOS warm-up)...")
message("==================================================================")
# Warm-up window from 2022-09 so 2023 has full 60d lookback and M3/M5 have full 2023 OOS history
warmup_start <- as.Date("2022-09-01")
history_ext <- calendar[calendar >= warmup_start & calendar <= last_date]
# Build exact primary market (matching run.R dates & regular adjustments)
first_idx <- match(base_date, calendar)
history_base <- calendar[seq.int(max(1L, first_idx - 60L), match(last_date, calendar))]
market_primary <- prepare_market_ext(config$data, history_base, apply_adjustments = TRUE)

# Extended warm-up market for OOS dynamic models (2023-01-01 to 2026-11-27)
market_warm <- prepare_market_ext(config$data, history_ext, apply_adjustments = TRUE)
warm_signal_dates <- calendar[calendar >= as.Date("2023-01-01") & calendar <= tail(signal_dates, 1L)]

message("Computing 12-factor panel...")
panel_warm <- compute_factor_panel(market_warm, warm_signal_dates)
rp_warm <- add_ranked_factors(panel_warm, FACTOR_NAMES_ALL)

# Strictly align primary panel to exact `signal_dates` of 2024-2026 using `market_primary`
panel_primary <- compute_factor_panel(market_primary, signal_dates)
rp_primary <- add_ranked_factors(panel_primary, FACTOR_NAMES_ALL)

# ------------------------------------------------------------------------------
# Verify EXACT equivalence with original R/strategy.R defensive_ranking()
# ------------------------------------------------------------------------------
w_base <- c(ROC60 = -1/9, ROC20 = -1/9, RSV60 = 1/9, STD20 = -2/3)
scores_m1 <- score_from_weights(rp_primary, w_base)
scores_orig <- defensive_ranking(market_primary, signal_dates)
stopifnot(
  nrow(scores_m1) == nrow(scores_orig),
  identical(scores_m1$code, scores_orig$code),
  max(abs(scores_m1$score - scores_orig$score)) < 1e-11
)
message("VERIFIED: M1_Baseline matches original defensive_ranking() identically!")

# Prepare universal auction book covering all constituents appearing in 2024-2026
all_codes_24_26 <- sort(unique(rp_primary$code))
book_primary <- auction_book(market_primary, dates, all_codes_24_26)

# ==============================================================================
# EXP B: Universe & Exploratory Factor Diagnostics
# ==============================================================================
message("\n--- Running Exp B: Universe & Factor EDA ---")
classify_board <- function(code) {
  fcase(
    grepl("^SH688", code), "科创板 (STAR)",
    grepl("^SZ30",  code), "创业板 (ChiNext)",
    grepl("^SH60",  code), "沪市主板 (SH Main)",
    grepl("^SZ00",  code), "深市主板 (SZ Main)",
    default = "其他"
  )
}

# Full 2019-2026 membership board evolution
members_all <- read_membership(config$data$membership_file, as.Date("2018-12-28"), last_date)
dates_19_26 <- calendar[calendar >= as.Date("2019-01-01") & calendar <= last_date]
mem_19_26 <- members_all[, .(date = dates_19_26[dates_19_26 >= start & dates_19_26 <= end]),
                         by = .(code, start, end)][, .(date, code)]
mem_19_26[, board := classify_board(code)]
board_monthly <- mem_19_26[, ym := format(date, "%Y-%m")][
  , .SD[date == max(date)], by = ym][
  , .(count = .N), by = .(date, board)]

# Eligibility diagnostics on primary window
elig_daily <- market_primary[date %in% signal_dates & in_index == TRUE, .(
  total_members = .N,
  eligible_n    = sum(eligible),
  ineligible_n  = sum(!eligible),
  star_n        = sum(grepl("^SH688", code)),
  chinext_n     = sum(grepl("^SZ30", code))
), by = date]

# Factor summary stats & cross-sectional correlation matrix (average daily Spearman corr)
factor_stats <- rbindlist(lapply(FACTOR_NAMES_ALL, function(f) {
  v <- panel_primary[[f]]
  v <- v[is.finite(v)]
  data.table(
    factor = f,
    n_obs  = length(v),
    na_pct = 1 - length(v) / nrow(panel_primary),
    mean   = mean(v),
    sd     = sd(v),
    p05    = quantile(v, 0.05),
    median = median(v),
    p95    = quantile(v, 0.95),
    skew   = mean((v - mean(v))^3) / sd(v)^3
  )
}))

# Average cross-sectional Spearman correlation matrix across trading days
sample_days <- signal_dates[seq(1L, length(signal_dates), by = 5L)]
corr_list <- lapply(sample_days, function(d) {
  sub <- as.matrix(panel_primary[date == d, ..FACTOR_NAMES_ALL])
  suppressWarnings(cor(sub, use = "pairwise.complete.obs", method = "spearman"))
})
corr_mean <- Reduce("+", corr_list) / length(corr_list)

# Factor cross-sectional dispersion (Winsorized raw z-score distribution sample for ridge plot)
ridge_dt <- melt(
  panel_primary[date %in% sample_days, c("date", "code", FACTOR_NAMES_ALL), with = FALSE],
  id.vars = c("date", "code"), variable.name = "factor", value.name = "val"
)
ridge_dt <- ridge_dt[is.finite(val)]
ridge_dt[, z_val := {
  m <- median(val)
  s <- mad(val, constant = 1.4826)
  z <- if (is.finite(s) && s > 1e-12) (val - m) / s else (val - mean(val)) / sd(val)
  pmax(-3.5, pmin(3.5, z))
}, by = .(date, factor)]

# ==============================================================================
# EXP C: Single-Factor Efficacy (IC/RankIC, Decay, Deciles, Fama-MacBeth)
# ==============================================================================
message("\n--- Running Exp C: Single-Factor IC, Decay, Deciles & Fama-MacBeth ---")

# Attach composite scores M1 and M4 to rp_primary for joint IC evaluation
w_m4 <- c(STD20 = -0.30, STD60 = -0.15, MAX20 = -0.10, ROC60 = -0.10,
          RSV60 = +0.10, ROC5 = -0.10, CORR20 = -0.08, VROC20 = -0.07)
scores_m4_tmp <- score_from_weights(rp_primary, w_m4)

eval_dt <- copy(rp_primary)
eval_dt[scores_m1, on = .(date, code), COMP_M1 := i.score]
eval_dt[scores_m4_tmp, on = .(date, code), COMP_M4 := i.score]

eval_factors <- c(FACTOR_NAMES_ALL, "COMP_M1", "COMP_M4")
horizons <- c(1L, 5L, 10L, 20L, 60L)

# Newey-West t-statistic helper for a time series of daily ICs
nw_tstat <- function(x, lag_h = 1L) {
  x <- x[is.finite(x)]
  if (length(x) < 20L) return(NA_real_)
  fit <- lm(x ~ 1)
  vc <- sandwich::NeweyWest(fit, lag = max(1L, lag_h), prewhite = FALSE)
  unname(coef(fit)[1L] / sqrt(vc[1L, 1L]))
}

ic_daily_list <- list()
ic_summary_list <- list()

for (h in horizons) {
  fcol <- paste0("fwd_", h, "d")
  # Compute daily Pearson & Spearman IC for all eval_factors
  day_ic <- eval_dt[, {
    y <- get(fcol)
    res <- list()
    for (fac in eval_factors) {
      x <- get(fac)
      ok <- is.finite(x) & is.finite(y)
      if (sum(ok) >= 30L) {
        res[[paste0("pic_", fac)]] <- suppressWarnings(cor(x[ok], y[ok], method = "pearson"))
        res[[paste0("ric_", fac)]] <- suppressWarnings(cor(x[ok], y[ok], method = "spearman"))
      } else {
        res[[paste0("pic_", fac)]] <- NA_real_
        res[[paste0("ric_", fac)]] <- NA_real_
      }
    }
    res
  }, by = date]
  setorder(day_ic, date)
  ic_daily_list[[paste0("h", h)]] <- day_ic

  # Summarize each factor at horizon h
  for (fac in eval_factors) {
    ric <- day_ic[[paste0("ric_", fac)]]
    pic <- day_ic[[paste0("pic_", fac)]]
    ric_ok <- ric[is.finite(ric)]
    pic_ok <- pic[is.finite(pic)]
    ic_summary_list[[length(ic_summary_list) + 1L]] <- data.table(
      factor        = fac,
      horizon       = h,
      mean_ic       = mean(pic_ok),
      mean_rank_ic  = mean(ric_ok),
      sd_rank_ic    = sd(ric_ok),
      icir          = mean(ric_ok) / sd(ric_ok),
      icir_ann      = mean(ric_ok) / sd(ric_ok) * sqrt(242 / h),
      nw_tstat      = nw_tstat(ric_ok, lag_h = max(1L, h - 1L)),
      pos_rate      = mean(ric_ok > 0),
      abs_mean_ric  = abs(mean(ric_ok)),
      n_days        = length(ric_ok)
    )
  }
}
ic_summary <- rbindlist(ic_summary_list)
ic_summary[, p_value := 2 * pt(-abs(nw_tstat), df = pmax(1L, n_days - 1L))]
ic_summary[, sig := fcase(
  p_value < 0.01, "***",
  p_value < 0.05, "**",
  p_value < 0.10, "*",
  default = ""
)]

# 10-Quantile (Decile) Portfolio Sort using non-overlapping daily returns (fwd_1d)
# Direction-aligned so D10 = highest expected return (long leg), D1 = lowest (short leg)
decile_factors <- c("COMP_M1", "COMP_M4", "STD20", "ROC60", "ROC20", "RSV60", "ROC5", "CORR20")
decile_signs <- c(COMP_M1 = +1, COMP_M4 = +1, STD20 = -1, ROC60 = -1,
                  ROC20 = -1, RSV60 = +1, ROC5 = -1, CORR20 = -1)

decile_nav_list <- list()
decile_stat_list <- list()

for (fac in decile_factors) {
  sgn <- decile_signs[[fac]]
  sub <- eval_dt[is.finite(get(fac)) & is.finite(fwd_1d), .(date, code, val = sgn * get(fac), ret = fwd_1d)]
  sub[, decile := as.integer(cut(frank(val, ties.method = "first"), breaks = 10L, labels = 1:10)), by = date]
  dret <- sub[, .(ret = mean(ret)), by = .(date, decile)]
  setorder(dret, decile, date)
  dret[, nav := cumprod(1 + ret), by = decile]
  dret[, factor := fac]
  decile_nav_list[[fac]] <- dret

  # Long-Short D10 - D1 daily spread
  wide <- dcast(dret, date ~ decile, value.var = "ret")
  ls_ret <- wide[["10"]] - wide[["1"]]
  ls_dt <- data.table(
    factor = fac, decile = 11L, label = "D10-D1 多空",
    ann_ret = (prod(1 + ls_ret))^(242 / length(ls_ret)) - 1,
    ann_vol = sd(ls_ret) * sqrt(242),
    sharpe  = mean(ls_ret) / sd(ls_ret) * sqrt(242),
    t_stat  = nw_tstat(ls_ret, lag_h = 3L)
  )
  st <- dret[, .(
    ann_ret = (prod(1 + ret))^(242 / .N) - 1,
    ann_vol = sd(ret) * sqrt(242),
    sharpe  = mean(ret) / sd(ret) * sqrt(242),
    t_stat  = nw_tstat(ret, lag_h = 3L)
  ), by = decile]
  st[, `:=`(factor = fac, label = paste0("D", decile))]
  decile_stat_list[[fac]] <- rbindlist(list(st, ls_dt), use.names = TRUE)
}
decile_nav_all <- rbindlist(decile_nav_list)
decile_stats_all <- rbindlist(decile_stat_list)

# Fama-MacBeth Cross-Sectional Regressions (daily non-overlapping fwd_1d on rank-centered factors)
# Univariate (all 12) + Multivariate (base 4 & expanded 8)
fm_uni_list <- lapply(FACTOR_NAMES_ALL, function(fac) {
  rc <- paste0("r_", fac)
  slopes <- eval_dt[is.finite(fwd_1d), {
    fit <- lm(fwd_1d ~ get(rc))
    .(beta = unname(coef(fit)[2L]))
  }, by = date]
  b <- slopes$beta[is.finite(slopes$beta)]
  t_nw <- nw_tstat(b, lag_h = 5L)
  se_nw <- abs(mean(b) / t_nw)
  data.table(
    spec = "单变量回归 (Univariate)", factor = fac,
    ann_premium = mean(b) * 242, se_ann = se_nw * 242,
    t_stat = t_nw, p_val = 2 * pt(-abs(t_nw), df = length(b) - 1L)
  )
})

fm_multi_vars <- c("STD20", "ROC60", "ROC20", "RSV60", "ROC5", "MAX20", "CORR20", "VROC20")
fm_rcols <- paste0("r_", fm_multi_vars)
fm_multi_slopes <- eval_dt[is.finite(fwd_1d), {
  X <- as.matrix(.SD)
  fit <- lm.fit(cbind(1, X), fwd_1d)
  as.list(setNames(fit$coefficients[-1L], fm_multi_vars))
}, by = date, .SDcols = fm_rcols]

fm_multi_list <- lapply(fm_multi_vars, function(fac) {
  b <- fm_multi_slopes[[fac]]
  b <- b[is.finite(b)]
  t_nw <- nw_tstat(b, lag_h = 5L)
  se_nw <- abs(mean(b) / t_nw)
  data.table(
    spec = "多变量联合回归 (Multivariate 8F)", factor = fac,
    ann_premium = mean(b) * 242, se_ann = se_nw * 242,
    t_stat = t_nw, p_val = 2 * pt(-abs(t_nw), df = length(b) - 1L)
  )
})
fm_results <- rbindlist(c(fm_uni_list, fm_multi_list))

# ==============================================================================
# EXP D: 6 Multi-Factor Models + Ablation Study on Exact Auction Engine
# ==============================================================================
message("\n--- Running Exp D: 6 Multi-Factor Models & Ablation Study ---")

# M1: Baseline (already verified)
# M2: Equal Weight 4 Base Factors
w_m2 <- c(ROC60 = -0.25, ROC20 = -0.25, RSV60 = +0.25, STD20 = -0.25)
scores_m2 <- score_from_weights(rp_primary, w_m2)

# M3: Dynamic ICIR 4 Base Factors (strictly OOS warmed up from 2023)
m3_res <- score_dynamic_icir(rp_warm, factors = c("ROC60", "ROC20", "RSV60", "STD20"),
                             horizon = 10L, window = 120L, prior_weights = w_base)
scores_m3 <- m3_res$scores[date %in% signal_dates]
weights_m3 <- m3_res$weights[date %in% signal_dates]

# M4: Expanded 8-Factor Defensive + Reversal + Price-Volume
scores_m4 <- score_from_weights(rp_primary, w_m4)

# M5: Strictly OOS Walk-Forward Ridge Regression on 12 factors (warmed up from 2023)
m5_res <- score_oos_ridge(rp_warm, factors = FACTOR_NAMES_ALL, horizon = 10L,
                          train_win = 180L, step = 20L, lambda = 0.5)
scores_m5 <- m5_res$scores[date %in% signal_dates]
weights_m5 <- m5_res$weights[date %in% signal_dates]

# M6: Low-Turnover Optimized Portfolio (M4 signal + K=15, exit_rank=90 to cut friction drag)
cfg_lowturn <- copy(config)
cfg_lowturn$backtest$top_k <- 15L
cfg_lowturn$backtest$exit_rank <- 90L

run_model <- function(sc, cfg, name) {
  res <- simulate_auction(sc, book_primary, dates, cfg, NULL)
  res$daily[, benchmark_nav := bench_nav_daily]
  met <- compute_perf_metrics(res$daily, bench_nav_daily, name = name)
  list(daily = res$daily, trades = res$trades, metrics = met)
}

models_out <- list(
  M1_Baseline     = run_model(scores_m1, config, "M1_Baseline"),
  M2_EqualWeight4 = run_model(scores_m2, config, "M2_EqualWeight4"),
  M3_DynamicICIR4 = run_model(scores_m3, config, "M3_DynamicICIR4"),
  M4_ExpandedDef8 = run_model(scores_m4, config, "M4_ExpandedDef8"),
  M5_OOS_Ridge12  = run_model(scores_m5, config, "M5_OOS_Ridge12"),
  M6_LowTurn_Opt  = run_model(scores_m4, cfg_lowturn, "M6_LowTurn_Opt")
)

# Benchmark row for comparison table
bench_daily_pseudo <- data.table(
  date = dates[-1L], nav = bench_nav_daily, equity = bench_nav_daily * 1e6,
  cost = 0, turnover = 0, drawdown = bench_nav_daily / cummax(c(1, bench_nav_daily))[-1L] - 1
)
bench_met <- compute_perf_metrics(bench_daily_pseudo, bench_nav_daily, name = "CSI300_TR")

model_metrics <- rbindlist(c(lapply(models_out, `[[`, "metrics"), list(bench_met)))
print(model_metrics[, .(model, total_return = round(total_return, 4), cagr = round(cagr, 4),
                        ann_vol = round(ann_vol, 4), sharpe = round(sharpe, 3),
                        max_drawdown = round(max_drawdown, 4), alpha_ann = round(alpha_ann, 4),
                        beta = round(beta, 3), total_cost = round(total_cost, 0),
                        mean_turnover = round(mean_turnover, 4))])

# Factor Ablation Study (Leave-One-Factor-Out + Single-Factor Standalone on Baseline)
ablation_specs <- list(
  "Full_M1 (完整4因子)"   = w_base,
  "Drop_STD20 (剔除低波)" = c(ROC60 = -1/3, ROC20 = -1/3, RSV60 = 1/3),
  "Drop_ROC60 (剔除60日动量)" = c(ROC20 = -1/8, RSV60 = 1/8, STD20 = -6/8),
  "Drop_ROC20 (剔除20日动量)" = c(ROC60 = -1/8, RSV60 = 1/8, STD20 = -6/8),
  "Drop_RSV60 (剔除价格分位)" = c(ROC60 = -1/8, ROC20 = -1/8, STD20 = -6/8),
  "Only_STD20 (仅20日低波)"   = c(STD20 = -1),
  "Only_ROC60 (仅60日动量)"   = c(ROC60 = -1),
  "Only_ROC20 (仅20日动量)"   = c(ROC20 = -1),
  "Only_RSV60 (仅60日分位)"   = c(RSV60 = +1)
)
ablation_metrics <- rbindlist(lapply(names(ablation_specs), function(nm) {
  sc <- score_from_weights(rp_primary, ablation_specs[[nm]])
  run_model(sc, config, nm)$metrics
}))

# ==============================================================================
# EXP A+: Trade-Level Round-Trip P&L, Execution Audit & Rolling CAPM
# ==============================================================================
message("\n--- Running Exp A+: Trade Round-Trip P&L, Execution Audit & Rolling CAPM ---")
m1_daily <- copy(models_out$M1_Baseline$daily)
m1_trades <- copy(models_out$M1_Baseline$trades)
m1_daily[, `:=`(
  ret      = c(nav[1L] - 1, nav[-1L] / nav[-.N] - 1),
  bret     = c(benchmark_nav[1L] - 1, benchmark_nav[-1L] / benchmark_nav[-.N] - 1),
  cash_pct = cash / equity
)]
m1_daily[, ex_ret := ret - bret]

# Opening gap of executed trades
# Need prior close on signal_date for each trade
prior_close_dt <- market_primary[, .(signal_date = date, code, prior_raw_close = close / factor)]
m1_trades <- merge(m1_trades, prior_close_dt, by = c("signal_date", "code"), all.x = TRUE)
m1_trades[, open_gap := raw_open / prior_raw_close - 1]

# Compute exact per-stock P&L and round-trip holding periods (FIFO per stock)
buy_fee_rate  <- config$backtest$buy_cost + config$backtest$slippage
sell_fee_rate <- config$backtest$sell_cost + config$backtest$slippage

stock_pnl_list <- list()
roundtrip_list <- list()
setorder(m1_trades, code, date, side)

for (cd in unique(m1_trades$code)) {
  tr <- m1_trades[code == cd]
  setorder(tr, date)
  cash_flow <- 0
  units_held <- 0
  open_date <- as.Date(NA)
  open_cost <- 0
  for (r in seq_len(nrow(tr))) {
    if (tr$side[r] == "buy") {
      cost_r <- tr$amount[r] * (1 + buy_fee_rate)
      cash_flow <- cash_flow - cost_r
      if (units_held <= 1e-9) {
        open_date <- tr$date[r]
        open_cost <- cost_r
      } else {
        open_cost <- open_cost + cost_r
      }
      units_held <- units_held + tr$submitted_units[r]
    } else {
      proc_r <- tr$amount[r] * (1 - sell_fee_rate)
      cash_flow <- cash_flow + proc_r
      hold_days <- match(tr$date[r], dates) - match(open_date, dates)
      roundtrip_list[[length(roundtrip_list) + 1L]] <- data.table(
        code = cd, entry_date = open_date, exit_date = tr$date[r],
        hold_days = hold_days, pnl = proc_r - open_cost,
        ret_pct = proc_r / open_cost - 1
      )
      units_held <- max(0, units_held - tr$submitted_units[r])
      open_date <- as.Date(NA)
      open_cost <- 0
    }
  }
  # Mark-to-market any open position at end date
  mtm_val <- 0
  if (units_held > 1e-9) {
    last_px <- book_primary$close[nrow(book_primary$close), cd]
    if (is.finite(last_px)) mtm_val <- units_held * last_px
  }
  stock_pnl_list[[cd]] <- data.table(
    code = cd, n_buys = sum(tr$side == "buy"), n_sells = sum(tr$side == "sell"),
    net_pnl = cash_flow + mtm_val, still_held = units_held > 1e-9
  )
}
stock_pnl <- rbindlist(stock_pnl_list)
setorder(stock_pnl, -net_pnl)
roundtrips <- rbindlist(roundtrip_list)

# Rolling 120-day Alpha, Beta, Sharpe for M1 and M6
compute_rolling_stats <- function(daily_dt, win = 120L, rf_annual = 0.015) {
  d <- copy(daily_dt)
  n <- nrow(d)
  r <- c(d$nav[1L] - 1, d$nav[-1L] / d$nav[-n] - 1)
  b <- c(d$benchmark_nav[1L] - 1, d$benchmark_nav[-1L] / d$benchmark_nav[-n] - 1)
  rf <- (1 + rf_annual)^(1 / 242) - 1
  out <- vector("list", n - win + 1L)
  for (i in win:n) {
    idx <- (i - win + 1L):i
    ri <- r[idx]; bi <- b[idx]
    fit <- lm.fit(cbind(1, bi - rf), ri - rf)
    out[[i - win + 1L]] <- data.table(
      date        = d$date[i],
      roll_alpha  = fit$coefficients[1L] * 242,
      roll_beta   = fit$coefficients[2L],
      roll_sharpe = mean(ri - rf) / sd(ri) * sqrt(242),
      roll_ir     = mean(ri - bi) / sd(ri - bi) * sqrt(242),
      roll_vol    = sd(ri) * sqrt(242)
    )
  }
  rbindlist(out)
}
rolling_m1 <- compute_rolling_stats(models_out$M1_Baseline$daily, 120L)
rolling_m6 <- compute_rolling_stats(models_out$M6_LowTurn_Opt$daily, 120L)

# ==============================================================================
# EXP E: 2D Parameter Grid (top_k x exit_rank) & Cost/Slippage Stress Test
# ==============================================================================
message("\n--- Running Exp E: 2D Parameter Grid & Cost Stress Test (4 cores) ---")
t0_e <- proc.time()[3L]
top_k_grid <- c(5L, 10L, 15L, 20L, 30L, 50L)
exit_grid  <- c(10L, 20L, 40L, 60L, 90L, 120L, 150L)
grid_pairs <- CJ(top_k = top_k_grid, exit_rank = exit_grid)[exit_rank >= top_k]

data.table::setDTthreads(1L)
grid_res <- rbindlist(parallel::mclapply(seq_len(nrow(grid_pairs)), function(idx) {
  tk <- grid_pairs$top_k[idx]
  er <- grid_pairs$exit_rank[idx]
  cfg_g <- copy(config)
  cfg_g$backtest$top_k <- tk
  cfg_g$backtest$exit_rank <- er
  m <- run_model(scores_m1, cfg_g, paste0("K", tk, "_E", er))$metrics
  m[, `:=`(top_k = tk, exit_rank = er)]
  m
}, mc.cores = 4L))

# Slippage & Cost Stress Test
slip_grid <- c(0, 0.0005, 0.0010, 0.0015, 0.0020, 0.0030, 0.0050)
cost_specs <- list(
  list(name = "M1_Baseline (K=10, Buf=60)", scores = scores_m1, tk = 10L, er = 60L),
  list(name = "M1_LowTurn (K=15, Buf=90)",  scores = scores_m1, tk = 15L, er = 90L),
  list(name = "M4_ExpandedDef8 (K=10, Buf=60)", scores = scores_m4, tk = 10L, er = 60L),
  list(name = "M6_LowTurn_Opt (K=15, Buf=90)",  scores = scores_m4, tk = 15L, er = 90L)
)
cost_tasks <- unlist(lapply(seq_along(cost_specs), function(i) {
  lapply(slip_grid, function(sl) list(sp_i = i, sl = sl))
}), recursive = FALSE)

cost_stress <- rbindlist(parallel::mclapply(cost_tasks, function(tk_item) {
  sp <- cost_specs[[tk_item$sp_i]]
  sl <- tk_item$sl
  cfg_c <- copy(config)
  cfg_c$backtest$top_k <- sp$tk
  cfg_c$backtest$exit_rank <- sp$er
  cfg_c$backtest$slippage <- sl
  m <- run_model(sp$scores, cfg_c, sp$name)$metrics
  m[, slippage_bps := sl * 10000]
  m
}, mc.cores = 4L))
message(sprintf("Exp E finished in %.1fs", proc.time()[3L] - t0_e))

# ==============================================================================
# EXP F: Market Regimes & 200-Trial Monte Carlo Permutation Test
# ==============================================================================
message("\n--- Running Exp F: Market Regimes & 200-Trial Monte Carlo Permutation (4 cores) ---")
t0_f <- proc.time()[3L]

idx_ext <- fread(file.path(root, "data/csi300/index_h00300_2019_2026.csv"), colClasses = c(date = "character"))
idx_ext[, date := as.Date(date)]
setorder(idx_ext, date)
idx_ext[, bret := close / shift(close, 1L) - 1]
idx_ext[, b_ret60 := close / shift(close, 60L) - 1]
idx_ext[, b_vol20 := frollapply(bret, 20L, sd, align = "right") * sqrt(242)]
idx_ext[, `:=`(lag_ret60 = shift(b_ret60, 1L), lag_vol20 = shift(b_vol20, 1L))]
reg_24_26 <- idx_ext[date %in% dates[-1L]]
med_vol <- median(reg_24_26$lag_vol20, na.rm = TRUE)
reg_24_26[, trend_regime := ifelse(lag_ret60 >= 0, "上行趋势 (Bull)", "下行震荡 (Bear)")]
reg_24_26[, vol_regime   := ifelse(lag_vol20 >= med_vol, "高波动环境 (High Vol)", "低波动环境 (Low Vol)")]

regime_summary <- rbindlist(lapply(c("M1_Baseline", "M3_DynamicICIR4", "M4_ExpandedDef8", "M6_LowTurn_Opt"), function(mn) {
  dd <- copy(models_out[[mn]]$daily)
  dd[, ret := c(nav[1L] - 1, nav[-1L] / nav[-.N] - 1)]
  dd <- merge(dd[, .(date, ret)], reg_24_26[, .(date, bret, trend_regime, vol_regime)], by = "date")
  s1 <- dd[, .(
    regime_type = "趋势状态", regime = trend_regime[1L], n_days = .N,
    ann_ret = mean(ret) * 242, bench_ann = mean(bret) * 242,
    excess_ann = mean(ret - bret) * 242, win_rate = mean(ret > bret),
    sharpe = mean(ret) / sd(ret) * sqrt(242)
  ), by = trend_regime]
  s2 <- dd[, .(
    regime_type = "波动状态", regime = vol_regime[1L], n_days = .N,
    ann_ret = mean(ret) * 242, bench_ann = mean(bret) * 242,
    excess_ann = mean(ret - bret) * 242, win_rate = mean(ret > bret),
    sharpe = mean(ret) / sd(ret) * sqrt(242)
  ), by = vol_regime]
  res <- rbindlist(list(s1[, -"trend_regime"], s2[, -"vol_regime"]))
  res[, model := mn]
  res
}))

# Monte Carlo Permutation Test (200 trials, parallelized across 4 cores)
# Simulates persistent AR(1) random cross-sectional factors (rho = 0.955)
# with the exact same daily eligible universe and opening auction rules as M1_Baseline!
n_mc <- 200L
unique_codes <- all_codes_24_26
n_days_sig <- length(signal_dates)
n_stocks   <- length(unique_codes)
rho_sim    <- 0.955
s_eps      <- sqrt(1 - rho_sim^2)
date_idx_dt <- data.table(date = signal_dates, d_i = seq_len(n_days_sig))
sc_template <- merge(scores_m1[, .(date, code)], date_idx_dt, by = "date", sort = FALSE)
sc_template[, c_i := match(code, unique_codes)]
lin_idx <- cbind(sc_template$d_i, sc_template$c_i)
rf_d <- (1 + 0.015)^(1 / 242) - 1

mc_res_list <- parallel::mclapply(seq_len(n_mc), function(k) {
  set.seed(20261221L + k * 7919L)
  Z <- matrix(rnorm(n_days_sig * n_stocks), nrow = n_days_sig, ncol = n_stocks)
  X <- matrix(0, nrow = n_days_sig, ncol = n_stocks)
  X[1L, ] <- Z[1L, ]
  for (t in 2:n_days_sig) {
    X[t, ] <- rho_sim * X[t - 1L, ] + s_eps * Z[t, ]
  }
  sc_rand <- data.table(date = sc_template$date, code = sc_template$code, score = X[lin_idx])
  setorder(sc_rand, date, -score, code)
  sim <- simulate_auction(sc_rand, book_primary, dates, config, NULL)
  nav_v <- sim$daily$nav
  r_v <- c(nav_v[1L] - 1, nav_v[-1L] / nav_v[-length(nav_v)] - 1)
  data.table(
    trial         = k,
    total_return  = tail(nav_v, 1L) - 1,
    cagr          = tail(nav_v, 1L)^(242 / length(nav_v)) - 1,
    sharpe        = mean(r_v - rf_d) / sd(r_v) * sqrt(242),
    max_drawdown  = min(sim$daily$drawdown),
    mean_turnover = mean(sim$daily$turnover)
  )
}, mc.cores = 4L)

mc_results <- rbindlist(mc_res_list)
cat(sprintf("MC %d trials done in %.1fs! Mean random Sharpe=%.3f, Mean turnover=%.4f (M1=%.4f)\n",
            n_mc, proc.time()[3L] - t0_f, mean(mc_results$sharpe),
            mean(mc_results$mean_turnover), models_out$M1_Baseline$metrics$mean_turnover))

# ==============================================================================
# EXP G: Extended 8-Year Multi-Cycle Out-of-Sample Stress Test (2019-2026)
# ==============================================================================
message("\n--- Running Exp G: Extended 8-Year Multi-Cycle Stress Test (2019-2026) ---")
t0_g <- proc.time()[3L]
data.table::setDTthreads(4L)
base_date_19 <- max(idx_ext[date < as.Date("2019-01-01"), date])
dates_19 <- idx_ext[date >= base_date_19 & date <= last_date, date]
sig_19 <- head(dates_19, -1L)
bench_19_px <- idx_ext$close[match(dates_19, idx_ext$date)]
bench_19_nav <- bench_19_px / bench_19_px[1L]
bench_19_daily <- bench_19_nav[-1L]

first_19 <- match(base_date_19, calendar)
hist_19 <- calendar[seq.int(max(1L, first_19 - 60L), match(last_date, calendar))]
market_19 <- prepare_market_ext(config$data, hist_19, apply_adjustments = TRUE)
panel_19 <- compute_factor_panel(market_19, sig_19)
rp_19 <- add_ranked_factors(panel_19, FACTOR_NAMES_ALL)

book_19 <- auction_book(market_19, dates_19, sort(unique(rp_19$code)))
sc19_m1 <- score_from_weights(rp_19, w_base)
sc19_m2 <- score_from_weights(rp_19, w_m2)
sc19_m4 <- score_from_weights(rp_19, w_m4)

run_19 <- function(sc, cfg, nm) {
  res <- simulate_auction(sc, book_19, dates_19, cfg, NULL)
  res$daily[, benchmark_nav := bench_19_daily]
  met <- compute_perf_metrics(res$daily, bench_19_daily, name = nm)
  list(daily = res$daily, metrics = met)
}

long_specs <- list(
  list(nm = "M1_Baseline",     sc = sc19_m1, cfg = config),
  list(nm = "M2_EqualWeight4", sc = sc19_m2, cfg = config),
  list(nm = "M4_ExpandedDef8", sc = sc19_m4, cfg = config),
  list(nm = "M6_LowTurn_Opt",  sc = sc19_m4, cfg = cfg_lowturn)
)
data.table::setDTthreads(1L)
long_out_list <- parallel::mclapply(long_specs, function(sp) {
  run_19(sp$sc, sp$cfg, sp$nm)
}, mc.cores = 4L)
names(long_out_list) <- vapply(long_specs, `[[`, character(1), "nm")
long_out <- long_out_list
data.table::setDTthreads(4L)
message(sprintf("Exp G finished in %.1fs", proc.time()[3L] - t0_g))
bench19_pseudo <- data.table(
  date = dates_19[-1L], nav = bench_19_daily, equity = bench_19_daily * 1e6,
  cost = 0, turnover = 0, drawdown = bench_19_daily / cummax(c(1, bench_19_daily))[-1L] - 1
)
long_metrics <- rbindlist(c(lapply(long_out, `[[`, "metrics"),
                            list(compute_perf_metrics(bench19_pseudo, bench_19_daily, "CSI300_TR"))))
print(long_metrics[, .(model, total_return = round(total_return, 4), cagr = round(cagr, 4),
                       sharpe = round(sharpe, 3), max_drawdown = round(max_drawdown, 4),
                       alpha_ann = round(alpha_ann, 4), beta = round(beta, 3))])

# Save all structured results & key CSV tables
results <- list(
  dates = dates,
  signal_dates = signal_dates,
  bench_nav = bench_nav,
  board_monthly = board_monthly,
  elig_daily = elig_daily,
  factor_stats = factor_stats,
  corr_mean = corr_mean,
  ridge_dt = ridge_dt,
  ic_daily = ic_daily_list,
  ic_summary = ic_summary,
  decile_nav = decile_nav_all,
  decile_stats = decile_stats_all,
  fm_results = fm_results,
  models_out = models_out,
  model_metrics = model_metrics,
  weights_m3 = weights_m3,
  weights_m5 = weights_m5,
  ablation_metrics = ablation_metrics,
  m1_daily = m1_daily,
  m1_trades = m1_trades,
  stock_pnl = stock_pnl,
  roundtrips = roundtrips,
  rolling_m1 = rolling_m1,
  rolling_m6 = rolling_m6,
  grid_res = grid_res,
  cost_stress = cost_stress,
  regime_summary = regime_summary,
  mc_results = mc_results,
  long_dates = dates_19,
  long_bench_nav = bench_19_nav,
  long_out = long_out,
  long_metrics = long_metrics
)

saveRDS(results, file.path(out_dir, "all_experiment_results.rds"))
write_csv(model_metrics, file.path(out_dir, "table_model_comparison_2024_2026.csv"))
write_csv(ic_summary, file.path(out_dir, "table_factor_ic_summary.csv"))
write_csv(fm_results, file.path(out_dir, "table_fama_macbeth.csv"))
write_csv(ablation_metrics, file.path(out_dir, "table_ablation_study.csv"))
write_csv(grid_res, file.path(out_dir, "table_param_grid.csv"))
write_csv(cost_stress, file.path(out_dir, "table_cost_stress.csv"))
write_csv(regime_summary, file.path(out_dir, "table_regime_attribution.csv"))
write_csv(long_metrics, file.path(out_dir, "table_long_cycle_2019_2026.csv"))

message("\nALL EXPERIMENTS COMPLETED SUCCESSFULLY!")

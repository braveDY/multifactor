factor_weights <- list(
  defensive = c(ROC60 = -1/9, ROC20 = -1/9, RSV60 = 1/9, STD20 = -2/3),
  balanced = c(MOM120_20 = 0.35, MOM60_5 = 0.20, VOL60 = -0.35, REV5 = -0.10)
)

factor_panel <- function(market, signal_dates) {
  rolling <- function(x, n, fun) data.table::frollapply(x, n, function(values) {
    if (any(!is.finite(values))) NA_real_ else fun(values)
  }, align = "right")
  panel <- market[, {
    price <- function(n) data.table::shift(close, n)
    hi <- rolling(high, 60L, max)
    lo <- rolling(low, 60L, min)
    columns <- list(ROC60 = price(60L) / close, ROC20 = price(20L) / close,
      RSV60 = (close - lo) / (hi - lo + 1e-12),
      STD20 = rolling(close, 20L, stats::sd) / close,
      MOM120_20 = price(20L) / price(120L) - 1,
      MOM60_5 = price(5L) / price(60L) - 1,
      VOL60 = rolling(close / price(1L) - 1, 60L, stats::sd),
      REV5 = close / price(5L) - 1,
      forward_end = data.table::shift(date, 5L, type = "lead"),
      forward_return = data.table::shift(close, 5L, type = "lead") /
        data.table::shift(open, 1L, type = "lead") - 1)
    keep <- which(eligible & date %in% signal_dates)
    c(list(date = date[keep]), lapply(columns, function(x) x[keep]))
  }, by = code]
  stopifnot(setequal(panel$date, signal_dates))
  data.table::setorder(panel, date, code)
  panel
}

rank_factors <- function(panel, method) {
  weights <- factor_weights[[method]]
  input <- panel
  if (method == "balanced") {
    complete <- Reduce("&", lapply(panel[, names(weights), with = FALSE], is.finite))
    input <- panel[complete]
  }
  ranked <- input[, lapply(.SD, function(x) {
    x[!is.finite(x)] <- NA_real_
    r <- data.table::frank(x, ties.method = "average", na.last = "keep")
    r <- (r - 0.5) / max(1L, sum(is.finite(r))) - 0.5
    r[is.na(r)] <- 0
    r
  }), by = date, .SDcols = names(weights)]
  result <- input[, .(date, code)]
  result[, score := round(drop(as.matrix(ranked[, names(weights), with = FALSE]) %*% weights), 12L)]
  data.table::setorder(result, date, -score, code)
  result
}

defensive_ranking <- function(market, signal_dates) {
  rank_factors(factor_panel(market, signal_dates), "defensive")
}

market_slots <- function(index, signal_dates, top_k, regime) {
  average <- data.table::frollmean(index$close, regime$trend_days)
  returns <- index$close / data.table::shift(index$close) - 1
  volatility <- data.table::frollapply(returns, regime$volatility_days, stats::sd) * sqrt(252)
  weak <- !is.na(average) & index$close < average
  turbulent <- !is.na(volatility) & volatility >= regime$annual_volatility
  slots <- pmax(1L, floor(top_k * c(1, regime$cautious_fraction, regime$defensive_fraction)[
    1L + weak + turbulent]))
  stopifnot(all(signal_dates %in% index$date))
  slots[match(signal_dates, index$date)]
}

ranked_targets <- function(ordering, held, top_k, exit_rank) {
  buffer <- head(ordering, exit_rank)
  retained <- buffer[buffer %in% held]
  head(unique(c(retained, head(ordering, top_k))), top_k)
}

defensive_ranking <- function(market, signal_dates) {
  rolling <- function(x, n, fun) data.table::frollapply(x, n, function(values) {
    if (any(!is.finite(values))) NA_real_ else fun(values)
  }, align = "right")
  panel <- market[, {
    hi <- rolling(high, 60L, max)
    lo <- rolling(low, 60L, min)
    columns <- list(ROC60 = data.table::shift(close, 60L) / close,
      ROC20 = data.table::shift(close, 20L) / close,
      RSV60 = (close - lo) / (hi - lo + 1e-12),
      STD20 = rolling(close, 20L, stats::sd) / close)
    keep <- which(eligible & date %in% signal_dates)
    c(list(date = date[keep]), lapply(columns, function(x) x[keep]))
  }, by = code]
  stopifnot(setequal(panel$date, signal_dates))
  data.table::setorder(panel, date, code)
  weights <- c(ROC60 = -1/9, ROC20 = -1/9, RSV60 = 1/9, STD20 = -2/3)
  ranked <- panel[, lapply(.SD, function(x) {
    x[!is.finite(x)] <- NA_real_
    r <- data.table::frank(x, ties.method = "average", na.last = "keep")
    r <- (r - 0.5) / max(1L, sum(is.finite(r))) - 0.5
    r[is.na(r)] <- 0
    r
  }), by = date, .SDcols = names(weights)]
  panel[, score := round(drop(as.matrix(ranked[, names(weights), with = FALSE]) %*% weights), 12L)]
  data.table::setorder(panel, date, -score, code)
  panel[, .(date, code, score)]
}

ranked_targets <- function(ordering, held, top_k, exit_rank) {
  buffer <- head(ordering, exit_rank)
  retained <- buffer[buffer %in% held]
  head(unique(c(retained, head(ordering, top_k))), top_k)
}

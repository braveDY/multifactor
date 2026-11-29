strategy_variants <- data.table::data.table(
  strategy = c("defensive", "diversified", "balanced", "defensive_risk", "balanced_risk", "benchmark"),
  model = c("defensive", "defensive", "balanced", "defensive", "balanced", NA_character_),
  regime = c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE)
)

compare_strategies <- function(rankings, book, dates, index, benchmark, config, settlements) {
  settings <- config$comparison
  capital <- config$backtest$initial_capital
  risk_slots <- market_slots(index, head(dates, -1L), settings$top_k, settings$regime)
  scenarios <- c(base = 1, stress = settings$stress_cost_multiplier)
  variants <- strategy_variants[!is.na(model)]
  baseline <- NULL
  daily <- trades <- list()
  for (scenario in names(scenarios)) {
    scenario_config <- config
    for (field in c("buy_cost", "sell_cost", "slippage")) {
      scenario_config$backtest[[field]] <- config$backtest[[field]] * scenarios[[scenario]]
    }
    for (i in seq_len(nrow(variants))) {
      variant <- variants[i]
      strategy <- variant$strategy
      rules <- scenario_config
      if (strategy != "defensive") {
        rules$backtest$top_k <- settings$top_k
        rules$backtest$exit_rank <- settings$exit_rank
      }
      slots <- if (variant$regime) risk_slots else rep(rules$backtest$top_k, length(dates) - 1L)
      result <- simulate_auction(rankings[[variant$model]], book, dates, rules, settlements, slots)
      if (scenario == "base" && strategy == "defensive") baseline <- result
      key <- paste(scenario, strategy)
      daily[[key]] <- data.table::copy(result$daily)[, `:=`(scenario = scenario, strategy = strategy)]
      if (nrow(result$trades)) {
        trades[[key]] <- data.table::copy(result$trades)[, `:=`(scenario = scenario, strategy = strategy)]
      }
    }
    daily[[paste(scenario, "benchmark")]] <- data.table::data.table(
      date = dates[-1L], equity = capital * benchmark[-1L], nav = benchmark[-1L],
      cost = 0, exposure = 1, scenario = scenario, strategy = "benchmark")
  }
  daily <- data.table::rbindlist(daily, fill = TRUE)
  daily[, c("net_return", "before_cost_return") := {
    previous <- data.table::shift(equity, fill = capital)
    list(equity / previous - 1, (equity + cost) / previous - 1)
  }, by = .(scenario, strategy)]
  periods <- data.table::data.table(period = c("full", "development", "holdout"),
    start = c(dates[2L], dates[2L], max(dates[2L], settings$holdout_start)),
    end = c(tail(dates, 1L), min(tail(dates, 1L), settings$holdout_start - 1L), tail(dates, 1L)))
  periods <- periods[vapply(seq_len(.N), function(i) any(daily$date >= start[i] & daily$date <= end[i]),
    logical(1))]
  summary <- data.table::rbindlist(lapply(seq_len(nrow(periods)), function(i) {
    interval <- periods[i]
    daily[date >= interval$start & date <= interval$end, {
      path <- cumprod(1 + net_return)
      drawdown <- min(path / cummax(c(1, path))[-1L] - 1)
      annual <- tail(path, 1L) ^ (252 / .N) - 1
      volatility <- stats::sd(net_return) * sqrt(252)
      list(period = interval$period, start = min(date), end = max(date), trading_days = .N,
        total_return = tail(path, 1L) - 1, annual_return = annual, max_drawdown = drawdown,
        calmar = if (drawdown < 0) annual / -drawdown else NA_real_,
        sharpe = if (is.finite(volatility) && volatility > 0) mean(net_return) * 252 / volatility else NA_real_,
        net_profit = tail(equity, 1L) - equity[1L] / (1 + net_return[1L]),
        cost = sum(cost), cost_drag = prod(1 + before_cost_return) - tail(path, 1L),
        mean_turnover = mean(turnover), mean_exposure = mean(exposure),
        blocked_buys = sum(blocked_buys), blocked_sells = sum(blocked_sells),
        mean_stale_exposure = mean(missing_value / equity))
    }, by = .(scenario, strategy)]
  }))
  baseline_metrics <- summary[strategy == "defensive", .(scenario, period,
    baseline_return = total_return, baseline_drawdown = max_drawdown)]
  index_metrics <- summary[strategy == "benchmark", .(scenario, period, index_return = total_return)]
  summary <- merge(summary, baseline_metrics, by = c("scenario", "period"), sort = FALSE)
  summary <- merge(summary, index_metrics, by = c("scenario", "period"), sort = FALSE)
  summary[, c("vs_baseline", "drawdown_improvement", "vs_index") :=
    list(total_return - baseline_return, max_drawdown - baseline_drawdown, total_return - index_return)]
  summary[, c("baseline_return", "baseline_drawdown", "index_return") := NULL]
  candidates <- summary[period == "development" & !strategy %in% c("defensive", "benchmark"),
    .(passes = all(vs_baseline > 0 & drawdown_improvement > 0), calmar = calmar[scenario == "base"]),
    by = strategy]
  selection <- candidates[passes & is.finite(calmar)][order(-calmar, strategy), head(strategy, 1L)]
  monthly <- data.table::rbindlist(lapply(seq_len(nrow(periods)), function(i) {
    interval <- periods[i]
    daily[date >= interval$start & date <= interval$end,
      .(period = interval$period, net_return = prod(1 + net_return) - 1),
      by = .(scenario, strategy, month = format(date, "%Y-%m"))]
  }))
  list(daily = daily, trades = data.table::rbindlist(trades), summary = summary,
    monthly = monthly, periods = periods, selection = selection, baseline = baseline)
}

factor_diagnostics <- function(panel, periods) {
  weights <- unlist(factor_weights, use.names = FALSE)
  factors <- unlist(lapply(factor_weights, names), use.names = FALSE)
  daily <- data.table::rbindlist(lapply(seq_along(factors), function(i) {
    factor <- factors[i]
    d <- panel[, .(date, forward_end, forward_return, value = get(factor) * sign(weights[i]))]
    d <- d[is.finite(value) & is.finite(forward_return) & !is.na(forward_end)]
    d[, {
      ic <- if (.N >= 20L && data.table::uniqueN(value) > 1L && data.table::uniqueN(forward_return) > 1L)
        stats::cor(value, forward_return, method = "spearman") else NA_real_
      list(factor = factor, rank_ic = ic, stocks = .N)
    }, by = .(date, forward_end)]
  }))
  data.table::rbindlist(lapply(seq_len(nrow(periods)), function(i) {
    interval <- periods[i]
    daily[date >= interval$start & forward_end <= interval$end & is.finite(rank_ic),
      .(period = interval$period, mean_ic = mean(rank_ic), positive_ic = mean(rank_ic > 0),
        observations = .N, mean_stocks = mean(stocks)), by = factor]
  }))
}

write_comparison <- function(result, panel, config, root) {
  output <- file.path(root, "output", "comparison")
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  ic <- factor_diagnostics(panel, result$periods)
  write_csv(result$summary, file.path(output, "performance.csv"))
  write_csv(result$daily, file.path(output, "daily.csv"))
  write_csv(result$trades, file.path(output, "trades.csv"))
  write_csv(result$monthly, file.path(output, "monthly.csv"))
  write_csv(ic, file.path(output, "factor_ic.csv"))
  report <- list(
    strategies = strategy_variants$strategy,
    periods = as.data.frame(result$periods), selection = result$selection,
    summary = as.data.frame(result$summary), monthly = as.data.frame(result$monthly),
    factors = as.data.frame(ic), stress_multiplier = config$comparison$stress_cost_multiplier,
    daily = as.data.frame(result$daily[, .(date, strategy, scenario, net_return,
      exposure, target_slots)]))
  template <- readLines(file.path(root, "report", "comparison.html"), encoding = "UTF-8")
  marker <- match("REPORT_DATA", template)
  stopifnot(!is.na(marker))
  template[marker] <- jsonlite::toJSON(report, digits = 10, na = "null", auto_unbox = TRUE)
  writeLines(enc2utf8(template), file.path(output, "report.html"), useBytes = TRUE)
}

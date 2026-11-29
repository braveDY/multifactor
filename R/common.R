project_root <- function() {
  entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  path <- dirname(normalizePath(entry, mustWork = TRUE))
  if (basename(path) == "scripts") dirname(path) else path
}

use_local_library <- function(root) {
  .libPaths(c(file.path(root, ".library"), .libPaths()))
}

check_dependencies <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing R packages: ", paste(missing, collapse = ", "),
    ". Run Rscript --vanilla scripts/install_dependencies.R to install them.")
}

read_config <- function(root) {
  cfg <- yaml::read_yaml(file.path(root, "config/default.yml"))
  fields <- c("source_dir", "membership_file", "benchmark_file", "adjustments_file")
  for (field in fields) cfg$data[[field]] <- file.path(root, cfg$data[[field]])
  for (section in c("data", "backtest")) {
    for (field in c("start", "end")) cfg[[section]][[field]] <- as.Date(cfg[[section]][[field]])
  }
  backtest <- cfg$backtest
  costs <- unlist(backtest[c("buy_cost", "sell_cost", "slippage")])
  stopifnot(cfg$data$start <= backtest$start, backtest$start < backtest$end,
    backtest$end <= cfg$data$end, backtest$top_k > 0, backtest$top_k == floor(backtest$top_k),
    backtest$exit_rank >= backtest$top_k, backtest$exit_rank == floor(backtest$exit_rank),
    is.finite(backtest$initial_capital), backtest$initial_capital > 0,
    length(costs) == 3L, all(is.finite(costs) & costs >= 0))
  comparison <- cfg$comparison
  cfg$comparison$holdout_start <- as.Date(comparison$holdout_start)
  stopifnot(!is.na(cfg$comparison$holdout_start),
    comparison$top_k >= 1, comparison$top_k == floor(comparison$top_k),
    comparison$exit_rank >= comparison$top_k, comparison$exit_rank == floor(comparison$exit_rank),
    is.finite(comparison$stress_cost_multiplier), comparison$stress_cost_multiplier > 1)
  regime <- comparison$regime
  stopifnot(regime$trend_days >= 2, regime$trend_days == floor(regime$trend_days),
    regime$volatility_days >= 2, regime$volatility_days == floor(regime$volatility_days),
    regime$annual_volatility > 0, regime$defensive_fraction > 0,
    regime$defensive_fraction <= regime$cautious_fraction, regime$cautious_fraction <= 1)
  cfg
}

write_csv <- function(x, path) data.table::fwrite(x, path, bom = TRUE)

entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
source(file.path(dirname(normalizePath(entry)), "R/common.R"))
root <- project_root()
use_local_library(root)
check_dependencies(c("data.table", "nanoparquet", "yaml", "ggplot2"))
library(data.table)
data.table::setDTthreads(2L)
for (module in c("market", "strategy", "auction")) {
  source(file.path(root, "R", paste0(module, ".R")))
}
config <- read_config(root)
inputs <- c(config$data$source_dir, config$data$membership_file, config$data$benchmark_file)
if (!all(file.exists(inputs))) stop("Backtest inputs are missing. Run Rscript --vanilla scripts/pull_data.R first.")
index <- fread(config$data$benchmark_file, colClasses = c(date = "character"))
index[, date := as.Date(date)]
stopifnot(!anyNA(index$date), !anyDuplicated(index$date), all(is.finite(index$close) & index$close > 0))
setorder(index, date)
base_date <- max(index[date < config$backtest$start, date])
last_date <- config$backtest$end
dates <- index[date >= base_date & date <= last_date, date]
stopifnot(length(dates) > 1L, tail(dates, 1L) == last_date)

# Preserve the exact exchange calendar, including individual stocks' quote gaps.
calendar_path <- file.path(dirname(config$data$membership_file), "trading_calendar.txt")
if (!file.exists(calendar_path)) stop("Trading calendar is missing. Run Rscript --vanilla scripts/pull_data.R first.")
calendar <- as.Date(readLines(calendar_path))
stopifnot(!anyNA(calendar), !is.unsorted(calendar, strictly = TRUE),
  identical(calendar[calendar >= base_date & calendar <= last_date], dates))
first <- match(base_date, calendar)
history <- calendar[seq.int(max(1L, first - 60L), match(last_date, calendar))]
market <- prepare_market(config$data, history)
scores <- defensive_ranking(market, head(dates, -1L))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript --vanilla run.R [delisting-settlements.csv]")
settlements <- NULL
if (length(args)) {
  settlements <- fread(args[1L], colClasses = c(date = "character", code = "character"))
  stopifnot(all(c("date", "code", "recovery_per_share") %in% names(settlements)))
  settlements[, date := as.Date(date)]
  stopifnot(!anyNA(settlements), !anyDuplicated(settlements$code),
    all(grepl("^(SH|SZ)[0-9]{6}$", settlements$code)),
    all(is.finite(settlements$recovery_per_share) & settlements$recovery_per_share >= 0))
}

book <- auction_book(market, dates, sort(unique(scores$code)))
result <- simulate_auction(scores, book, dates, config, settlements)
base_indices <- index$close[match(dates, index$date)]
benchmark <- base_indices / base_indices[1L]
daily <- result$daily
daily[, benchmark_nav := benchmark[-1L]]
nav <- rbindlist(list(data.table(date = base_date, strategy_nav = 1, benchmark_nav = 1),
  daily[, .(date, strategy_nav = nav, benchmark_nav)]))
total <- tail(daily$nav, 1L) - 1
benchmark_total <- tail(benchmark, 1L) - 1
performance <- data.table(start = min(daily$date), end = max(daily$date), trading_days = nrow(daily),
  strategy_return = total, benchmark_return = benchmark_total, excess = total - benchmark_total,
  max_drawdown = min(daily$drawdown), benchmark_drawdown = min(benchmark / cummax(benchmark) - 1),
  total_cost = sum(daily$cost), mean_turnover = mean(daily$turnover),
  ending_equity = tail(daily$equity, 1L))

output <- file.path(root, "output", "defensive")
dir.create(output, recursive = TRUE, showWarnings = FALSE)
write_csv(performance, file.path(output, "performance.csv"))
write_csv(daily, file.path(output, "daily.csv"))
write_csv(result$trades, file.path(output, "trades.csv"))
write_csv(nav, file.path(output, "nav.csv"))
plot_data <- melt(nav, id.vars = "date", variable.name = "series", value.name = "nav")
plot <- ggplot2::ggplot(plot_data, ggplot2::aes(date, nav, color = series)) +
  ggplot2::geom_hline(yintercept = 1, color = "#b8c0c9", linewidth = 0.35) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::scale_color_manual(values = c(strategy_nav = "#007a65", benchmark_nav = "#355e99"),
    labels = c(strategy_nav = "Defensive strategy", benchmark_nav = "CSI 300 Total Return")) +
  ggplot2::scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  ggplot2::labs(title = "CSI 300 defensive strategy", subtitle = paste(min(daily$date), "to", max(daily$date)),
    x = NULL, y = "Cumulative NAV", color = NULL) +
  ggplot2::theme_minimal(base_size = 12) + ggplot2::theme(legend.position = "bottom")
ggplot2::ggsave(file.path(output, "nav.png"), plot, width = 9, height = 5, dpi = 160, bg = "white")
print(performance)

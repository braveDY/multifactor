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
  stopifnot(cfg$data$start <= cfg$backtest$start, cfg$backtest$start < cfg$backtest$end,
    cfg$backtest$end <= cfg$data$end, cfg$backtest$top_k > 0,
    cfg$backtest$exit_rank >= cfg$backtest$top_k)
  cfg
}

write_csv <- function(x, path) data.table::fwrite(x, path, bom = TRUE)

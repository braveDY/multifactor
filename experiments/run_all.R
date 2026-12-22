# ==============================================================================
# experiments/run_all.R
# Master one-click entry point to reproduce all experiments and 25 R figures.
# Usage: Rscript --vanilla experiments/run_all.R
# ==============================================================================

entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
root <- if (is.na(entry) || !nzchar(entry)) getwd() else dirname(dirname(normalizePath(entry, mustWork = TRUE)))
run_step <- function(script) {
  message("\n>>> Executing: ", script)
  status <- system2("Rscript", c("--vanilla", file.path(root, script)))
  if (status != 0L) stop("Step failed: ", script)
}

run_step("run.R")
run_step("experiments/01_fetch_extended_benchmark.R")
run_step("experiments/03_run_experiments.R")
run_step("experiments/04a_generate_plots_part1.R")
run_step("experiments/04b_generate_plots_part2.R")

message("\nAll baseline + extended experiments and 25 publication-grade figures are up to date!")

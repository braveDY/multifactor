# ==============================================================================
# 01_fetch_extended_benchmark.R
# Downloads CSI 300 Total Return Index (H00300) for 2018-12-28 to 2026-11-27
# into a separate file without modifying the original benchmark CSV.
# ==============================================================================

entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
root <- if (is.na(entry) || !nzchar(entry)) getwd() else dirname(dirname(normalizePath(entry, mustWork = TRUE)))
.libPaths(c(file.path(root, ".library"), .libPaths()))
suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
})

out_path <- file.path(root, "data/csi300/index_h00300_2019_2026.csv")
cal <- as.Date(readLines(file.path(root, "data/csi300/trading_calendar.txt")))
base_date <- max(cal[cal < as.Date("2019-01-01")])
dates <- cal[cal >= base_date & cal <= as.Date("2026-11-27")]

if (!file.exists(out_path)) {
  message("Downloading extended CSI 300 Total Return Index (H00300) for 2018-12-28 to 2026-11-27...")
  years <- unique(format(dates, "%Y"))
  slices <- lapply(years, function(yr) {
    days <- dates[format(dates, "%Y") == yr]
    url <- sprintf(
      "https://www.csindex.com.cn/csindex-home/perf/index-perf?indexCode=H00300&startDate=%s&endDate=%s",
      format(min(days), "%Y%m%d"), format(max(days), "%Y%m%d")
    )
    tmp <- tempfile(fileext = ".json")
    on.exit(unlink(tmp), add = TRUE)
    st <- system2("curl", c("--fail", "--silent", "--show-error", "--location",
      "--retry", "2", "--max-time", "60", shQuote(url), "-o", shQuote(tmp)))
    if (st != 0L) stop("Failed to download H00300 for year: ", yr)
    js <- jsonlite::fromJSON(tmp)
    if (!identical(as.character(js$code), "200") || !is.data.frame(js$data) || !nrow(js$data)) {
      stop("Invalid API payload for year: ", yr)
    }
    data.table(date = as.Date(js$data$tradeDate, "%Y%m%d"), close = as.numeric(js$data$close))
  })
  idx <- rbindlist(slices)
  setorder(idx, date)
  idx <- unique(idx, by = "date")
  stopifnot(all(dates %in% idx$date))
  idx <- idx[date %in% dates]
  fwrite(idx, out_path)
  message(sprintf("Saved %d trading days to %s", nrow(idx), out_path))
} else {
  message("Extended benchmark already exists: ", out_path)
}

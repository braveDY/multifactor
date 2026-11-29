entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
source(file.path(dirname(dirname(normalizePath(entry))), "R/common.R"))
root <- project_root()
use_local_library(root)
check_dependencies(c("data.table", "nanoparquet", "yaml", "jsonlite"))
source(file.path(root, "R/market.R"))
config <- read_config(root)
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 1L) stop("Usage: Rscript --vanilla scripts/pull_data.R [local-qlib-archive.tar.gz]")
archive_sha256 <- "0c3873c930aa60573078f9922bb17418b75be821dca45d2c247578e0b9e55f9b"
cache <- file.path(root, ".cache")
dir.create(cache, showWarnings = FALSE)
archive <- if (length(args)) normalizePath(args[1L], mustWork = TRUE) else
  file.path(cache, "multifactor-csi300-20261128.tar.gz")
download <- function(url, destination) {
  partial <- tempfile(tmpdir = dirname(destination))
  on.exit(unlink(partial))
  status <- system2("curl", c("--fail", "--silent", "--show-error", "--location",
    "--retry", "2", "--max-time", "900", shQuote(url), "-o", shQuote(partial)))
  if (status != 0L || !file.rename(partial, destination)) stop("Failed to download or save: ", url)
}
hash <- function(path) {
  if (nzchar(Sys.which("sha256sum"))) {
    output <- system2("sha256sum", shQuote(path), stdout = TRUE)
  } else if (nzchar(Sys.which("shasum"))) {
    output <- system2("shasum", c("-a", "256", shQuote(path)), stdout = TRUE)
  } else if (nzchar(Sys.which("certutil"))) {
    windows_path <- normalizePath(path, winslash = "\\", mustWork = TRUE)
    output <- system2("certutil", c("-hashfile", shQuote(windows_path), "SHA256"), stdout = TRUE)
    if (!is.null(attr(output, "status"))) stop("Failed to compute SHA-256.")
    output <- gsub("[[:space:]]", "", output)
    output <- output[grepl("^[0-9a-fA-F]{64}$", output)]
  } else {
    stop("Install sha256sum or shasum to verify downloads.")
  }
  if (length(output) != 1L || !is.null(attr(output, "status"))) stop("Failed to compute SHA-256.")
  tolower(strsplit(output, " +")[[1L]][1L])
}
if (!file.exists(archive)) {
  message("Downloading the pinned Qlib archive.")
  download(paste0("https://github.com/chenditc/investment_data/releases/download/2026-11-28/",
    "qlib_bin.tar.gz"), archive)
} else {
  message("Using local Qlib archive: ", archive)
}
if (!identical(hash(archive), archive_sha256)) stop("Qlib archive SHA-256 mismatch: ", archive)

message("Extracting historical CSI 300 constituents and price data.")
temp <- tempfile()
dir.create(temp)
extract <- function(args) {
  if (system2("tar", c("-xzf", shQuote(archive), "-C", shQuote(temp), args)) != 0L) {
    stop("Failed to extract the Qlib archive.")
  }
}
extract(c("qlib_bin/calendars/day.txt", "qlib_bin/instruments/csi300.txt"))
source <- file.path(temp, "qlib_bin")
membership <- file.path(source, "instruments/csi300.txt")
calendar <- as.Date(readLines(file.path(source, "calendars/day.txt")))
stopifnot(!anyNA(calendar), !is.unsorted(calendar, strictly = TRUE))
members <- read_membership(membership, config$data$start, config$data$end)
codes <- unique(members$code)
positions <- which(calendar >= config$data$start & calendar <= config$data$end)
fields <- c("open", "high", "low", "close", "volume", "factor")
files <- file.path(temp, "extract.txt")
writeLines(unlist(lapply(tolower(codes), function(code) {
  file.path("qlib_bin/features", code, paste0(fields, ".day.bin"))
})), files)
extract(c("-T", shQuote(files)))

read_field <- function(code, field) {
  path <- file.path(source, "features", tolower(code), paste0(field, ".day.bin"))
  values <- readBin(path, double(), n = as.integer(file.size(path) / 4L), size = 4L, endian = "little")
  first <- values[1L] + 1L
  stopifnot(length(values) > 1L, is.finite(first), first == floor(first),
    first >= 1L, first + length(values) - 2L <= length(calendar))
  offsets <- positions - first + 2L
  offsets[offsets < 2L] <- NA_integer_
  values[offsets]
}

dir.create(config$data$source_dir, recursive = TRUE, showWarnings = FALSE)
for (code in codes) {
  bar <- setNames(lapply(fields, function(field) read_field(code, field)), fields)
  valid <- is.finite(bar$close) & bar$close > 0 & is.finite(bar$factor) & bar$factor > 0
  if (!any(valid)) stop("No valid price data for: ", code)
  d <- data.frame(date = format(calendar[positions]), factor = bar$factor, adjclose = bar$close,
    open = bar$open / bar$factor, high = bar$high / bar$factor, low = bar$low / bar$factor,
    close = bar$close / bar$factor, volume = bar$volume * bar$factor)
  nanoparquet::write_parquet(d[valid, ], file.path(config$data$source_dir, paste0(code, ".parquet")))
}
stopifnot(file.copy(membership, config$data$membership_file, overwrite = TRUE))
writeLines(format(calendar[positions]), file.path(dirname(config$data$membership_file), "trading_calendar.txt"))

base_index <- max(which(calendar < config$backtest$start))
benchmark_warmup <- max(config$comparison$regime$trend_days - 1L,
  config$comparison$regime$volatility_days)
dates <- calendar[seq.int(max(1L, base_index - benchmark_warmup),
  max(which(calendar <= config$backtest$end)))]
benchmark_path <- config$data$benchmark_file
index <- if (file.exists(benchmark_path)) {
  data.table::fread(benchmark_path, colClasses = c(date = "character"))[
    , date := as.Date(date)]
} else {
  data.table::data.table(date = as.Date(character()), close = numeric())
}
missing <- dates[!dates %in% index$date[is.finite(index$close) & index$close > 0]]
if (length(missing)) {
  message("Downloading the CSI 300 Total Return Index (H00300).")
  years <- unique(format(missing, "%Y"))
  slices <- lapply(years, function(year) {
    days <- missing[format(missing, "%Y") == year]
    url <- sprintf(paste0("https://www.csindex.com.cn/csindex-home/perf/",
      "index-perf?indexCode=H00300&startDate=%s&endDate=%s"), format(min(days), "%Y%m%d"),
      format(max(days), "%Y%m%d"))
    dest <- file.path(temp, paste0(year, ".json"))
    download(url, dest)
    data <- jsonlite::fromJSON(dest)
    if (!identical(as.character(data$code), "200") || !is.data.frame(data$data) || !nrow(data$data) || any(data$data$indexCode != "H00300")) {
      stop("The CSI 300 Total Return Index API returned no valid levels for: ", year)
    }
    levels <- data.table::data.table(date = as.Date(data$data$tradeDate, "%Y%m%d"), close = data$data$close)
    # The provider can echo a holiday at the start of a request. Use the exchange calendar.
    levels <- levels[date %in% days]
    stopifnot(!anyDuplicated(levels$date), setequal(levels$date, days),
      all(is.finite(levels$close) & levels$close > 0))
    levels
  })
  index <- data.table::rbindlist(c(list(index[!date %in% missing]), slices))
  data.table::setorder(index, date)
}
checked <- index$close[match(dates, index$date)]
if (anyNA(index$date) || anyDuplicated(index$date) || any(!is.finite(checked) | checked <= 0)) {
  stop("CSI 300 Total Return Index levels are missing or invalid for one or more trading days: ",
    benchmark_path)
}
if (length(missing)) data.table::fwrite(index, benchmark_path)
cat(sprintf("Imported %d historical constituents. Benchmark CSV SHA-256: %s\n",
  length(codes), hash(benchmark_path)))

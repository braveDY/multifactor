read_membership <- function(path, start_date, end_date) {
  members <- data.table::fread(path, sep = "\t", header = FALSE,
    col.names = c("code", "start", "end"), colClasses = "character")
  members[, `:=`(start = as.Date(start), end = as.Date(end))]
  members <- members[start <= end_date & end >= start_date]
  stopifnot(nrow(members) > 0, !anyNA(members), all(members$start <= members$end),
    all(grepl("^(SH|SZ)[0-9]{6}$", members$code)))
  data.table::setorder(members, code, start, end)
  overlap <- members[, any(start <= data.table::shift(end), na.rm = TRUE), by = code]
  if (any(overlap$V1)) stop("Overlapping CSI 300 membership periods.")
  members
}

member_calendar <- function(members, dates, adjustments_path) {
  membership <- members[, .(date = dates[dates >= start & dates <= end]),
    by = .(code, start, end)][, .(date, code)]
  changes <- data.table::fread(adjustments_path)
  for (i in seq_len(nrow(changes))) {
    effective <- as.Date(changes$effective_close[i])
    snapshot <- as.Date(changes$snapshot_date[i])
    if (effective > max(dates) || snapshot <= min(dates)) next
    old <- members[start < snapshot & end >= snapshot - 1L, code]
    new <- members[start <= snapshot & end >= snapshot, code]
    added <- setdiff(new, old)
    removed <- setdiff(old, new)
    stopifnot(length(added) == changes$count[i], length(removed) == changes$count[i],
      changes$anchor_code[i] %in% added)
    membership <- membership[date < effective | date >= snapshot | !code %in% removed]
    replacement <- data.table::CJ(date = dates[dates >= effective & dates < snapshot], code = added)
    membership <- data.table::rbindlist(list(membership, replacement))
  }
  counts <- membership[, .N, by = date]
  stopifnot(nrow(counts) == length(dates), all(counts$N == 300L),
    !anyDuplicated(membership, by = c("date", "code")))
  data.table::setkey(membership, code, date)
  membership
}

prepare_market <- function(settings, dates) {
  members <- read_membership(settings$membership_file, settings$start, settings$end)
  membership <- member_calendar(members, dates, settings$adjustments_file)
  stocks <- lapply(unique(membership$code), function(symbol) {
    path <- file.path(settings$source_dir, paste0(symbol, ".parquet"))
    if (!file.exists(path)) stop("Missing price data for a CSI 300 constituent: ", path)
    d <- data.table::as.data.table(nanoparquet::read_parquet(path))
    required <- c("date", "open", "high", "low", "close", "factor", "adjclose", "volume")
    if (!all(required %in% names(d))) stop("Price data is missing required columns: ", path)
    d[, date := as.Date(date)]
    stopifnot(!anyNA(d$date), !anyDuplicated(d$date))
    data.table::setorder(d, date)
    valid <- is.finite(d$close) & d$close > 0 & is.finite(d$factor) & d$factor > 0
    adjusted <- d$close[valid] * d$factor[valid]
    if (any(!is.finite(d$adjclose[valid]) | abs(adjusted - d$adjclose[valid]) > 0.01)) {
      stop("Adjusted close does not match the adjustment factor: ", path)
    }
    tradable <- valid & is.finite(d$volume) & d$volume > 0
    if ("paused" %in% names(d)) tradable <- tradable & (is.na(d$paused) | d$paused == 0)
    is_st <- if ("is_st" %in% names(d)) d$is_st else rep(NA_real_, nrow(d))
    d[, traded := tradable]
    d[, `:=`(eligible = traded & cumsum(valid & date >= settings$start) >= settings$minimum_history &
      (is.na(is_st) | is_st == 0), is_st = is_st)]
    selected <- match(dates, d$date)
    stock <- d[selected, .(open, high, low, close, factor, is_st, eligible, traded)]
    stock[, `:=`(date = dates, code = symbol)]
    rows <- membership[.(symbol), date]
    stock[, eligible := !is.na(eligible) & eligible & date %in% rows]
    for (field in c("open", "high", "low", "close")) {
      data.table::set(stock, j = field, value = stock[[field]] * stock$factor)
    }
    stock
  })
  data.table::rbindlist(stocks)
}

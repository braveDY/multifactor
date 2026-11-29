auction_book <- function(market, calendar, codes) {
  fields <- c("open", "close", "factor", "is_st", "traded")
  d <- market[date %in% calendar & code %in% codes, c("date", "code", fields), with = FALSE]
  values <- lapply(fields, function(field) {
    result <- matrix(NA_real_, length(calendar), length(codes), dimnames = list(NULL, codes))
    result[cbind(match(d$date, calendar), match(d$code, codes))] <- d[[field]]
    result
  })
  setNames(values, fields)
}

simulate_auction <- function(scores, book, dates, config, terminal_events = NULL,
                             target_slots = rep(config$backtest$top_k, length(dates) - 1L)) {
  codes <- colnames(book$close)
  quantity <- setNames(numeric(length(codes)), codes)
  last <- quantity * NA_real_
  last_factor <- last
  terminated <- setNames(codes %in% terminal_events$code[terminal_events$date <= dates[1L]], codes)
  cash <- config$backtest$initial_capital
  buy_fee <- config$backtest$buy_cost + config$backtest$slippage
  sell_fee <- config$backtest$sell_cost + config$backtest$slippage
  max_holdings <- config$backtest$top_k
  stopifnot(length(target_slots) == length(dates) - 1L,
    all(target_slots >= 1L & target_slots <= max_holdings & target_slots == floor(target_slots)))
  known <- split(scores$code, as.character(scores$date))
  rows <- vector("list", length(dates) - 1L)
  trades <- rows
  known_st <- rep(FALSE, length(codes))
  names(known_st) <- codes
  # The first row is the formation close, it is also the benchmark base.
  prior_valid <- is.finite(book$close[1L, ]) & is.finite(book$factor[1L, ])
  last[prior_valid] <- book$close[1L, prior_valid]
  last_factor[prior_valid] <- book$factor[1L, prior_valid]
  known_st[] <- !is.na(book$is_st[1L, ]) & book$is_st[1L, ] != 0
  for (i in seq.int(2L, length(dates))) {
    held <- names(quantity)[quantity > 0]
    ordering <- known[[as.character(dates[i-1L])]]
    ordering <- ordering[!terminated[ordering]]
    slots <- target_slots[i-1L]
    targets <- ranked_targets(ordering, held, slots, config$backtest$exit_rank)
    sale_codes <- setdiff(held, targets)
    # Size buys at the formation close using available cash and already empty slots.
    # The limit price bounds cash usage even if every order fills.
    next_buys <- head(setdiff(targets, held), max(0L, slots - length(held)))
    next_buys <- next_buys[is.finite(last[next_buys]) & is.finite(last_factor[next_buys])]
    holding_value <- quantity[held] * last[held]
    prior_value <- cash + sum(holding_value)
    fixed_sell <- quantity[sale_codes]
    limits <- setNames(numeric(), character())
    shares <- limits
    if (length(next_buys)) {
      limits <- round(last[next_buys] / last_factor[next_buys] * 1.03, 2)
      budget <- min(cash / length(next_buys), prior_value / max_holdings)
      shares <- 100 * floor(budget / ((1 + buy_fee) * limits * 100))
      shares[grepl("^SH688", names(shares)) & shares < 200] <- 0
    }
    open <- book$open[i, ]
    factor <- book$factor[i, ]
    available <- is.finite(open) & open > 0 & is.finite(factor) & factor > 0 &
      !is.na(book$traded[i, ]) & book$traded[i, ] != 0
    events <- if (!is.null(terminal_events)) terminal_events[date == dates[i] & code %in% codes]
    if (length(events$code)) available[events$code] <- FALSE
    gap <- open / last - 1
    threshold <- rep(config$backtest$limit_threshold, length(codes))
    wide <- grepl("^SH688", codes) | (dates[i] >= as.Date("2020-08-24") & grepl("^SZ30", codes))
    threshold[wide] <- config$backtest$growth_limit_threshold
    threshold[known_st] <- 0.045
    # Corporate action terms are unavailable. Leave those orders unfilled when
    # the conversion factor changes materially between submission and auction.
    stable_factor <- abs(factor / last_factor - 1) < 0.001
    can_buy <- available & stable_factor & is.finite(gap) & gap < threshold
    can_sell <- available & stable_factor & is.finite(gap) & gap > -threshold
    fills_buy <- shares > 0 & can_buy[next_buys] & open[next_buys] / factor[next_buys] <= limits
    fills_sell <- can_sell[names(fixed_sell)]
    buy_codes <- next_buys[which(fills_buy)]
    sell_codes <- names(fixed_sell)[which(fills_sell)]
    buy_units <- shares[buy_codes] / factor[buy_codes]
    sold <- sum(fixed_sell[sell_codes] * open[sell_codes])
    bought <- sum(buy_units * open[buy_codes])
    stopifnot(bought * (1 + buy_fee) <= cash + 1e-7)
    cash <- cash - bought * (1 + buy_fee) + sold * (1 - sell_fee)
    quantity[sell_codes] <- quantity[sell_codes] - fixed_sell[sell_codes]
    quantity[buy_codes] <- quantity[buy_codes] + buy_units
    loss <- 0
    recovery <- 0
    if (length(events$code)) {
      writeoff <- events[code %in% names(quantity)[quantity > 0]]
      previous_value <- sum(quantity[writeoff$code] * last[writeoff$code])
      recovery <- sum(quantity[writeoff$code] * last_factor[writeoff$code] * writeoff$recovery_per_share)
      cash <- cash + recovery
      loss <- previous_value - recovery
      quantity[writeoff$code] <- 0
      terminated[events$code] <- TRUE
    }
    close <- book$close[i, ]
    quoted <- is.finite(close) & close > 0 & is.finite(factor) & factor > 0
    last[quoted] <- close[quoted]
    last_factor[quoted] <- factor[quoted]
    known_st[quoted] <- !is.na(book$is_st[i, quoted]) & book$is_st[i, quoted] != 0
    held <- names(quantity)[quantity > 0]
    gross_stale <- sum(quantity[held[!quoted[held]]] * last[held[!quoted[held]]])
    equity <- cash + sum(quantity[held] * last[held])
    stopifnot(length(held) <= max_holdings, is.finite(equity), equity > 0, cash >= -1e-7)
    rows[[i-1L]] <- data.table::data.table(date = dates[i], equity = equity, cash = cash,
      nav = equity / config$backtest$initial_capital, holdings = length(held),
      cost = bought * buy_fee + sold * sell_fee, turnover = (sold + bought) / prior_value,
      exposure = 1 - cash / equity, target_slots = slots,
      missing_value = gross_stale, written_off = loss, cash_recovery = recovery,
      blocked_sells = length(fixed_sell) - length(sell_codes),
      blocked_buys = sum(shares > 0) - length(buy_codes),
      holdings_outside_target = sum(!held %in% targets))
    fills <- c(sell_codes, buy_codes)
    if (length(fills)) trades[[i-1L]] <- data.table::data.table(date = dates[i], signal_date = dates[i-1L],
      code = fills, side = c(rep("sell", length(sell_codes)), rep("buy", length(buy_codes))),
      submitted_units = c(fixed_sell[sell_codes], buy_units),
      submitted_raw_buy_shares = c(rep(NA_real_, length(sell_codes)), shares[buy_codes]),
      buy_limit = c(rep(NA_real_, length(sell_codes)), limits[buy_codes]),
      raw_open = open[fills] / factor[fills], amount = c(fixed_sell[sell_codes], buy_units) * open[fills])
  }
  daily <- data.table::rbindlist(rows)
  daily[, drawdown := nav / cummax(c(1, nav))[-1L] - 1]
  list(daily = daily, trades = data.table::rbindlist(trades))
}

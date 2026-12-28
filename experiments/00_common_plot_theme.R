# ==============================================================================
# 00_common_plot_theme.R
# Unified publication-grade ggplot2 theme, color palette, and performance metrics
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
  library(ragg)
})

# Cohesive institutional quantitative finance palette
QUANT_PALETTE <- c(
  navy     = "#1B365D",
  teal     = "#007A65",
  crimson  = "#C83E37",
  amber    = "#D97706",
  purple   = "#635BFF",
  sky      = "#2B7DE9",
  slate    = "#475569",
  muted    = "#94A3B8",
  bg_light = "#F8FAFC",
  grid     = "#E2E8F0"
)

MODEL_COLORS <- c(
  "M1_Baseline"       = "#007A65",
  "M2_EqualWeight4"   = "#2B7DE9",
  "M3_DynamicICIR4"   = "#D97706",
  "M4_ExpandedDef8"   = "#635BFF",
  "M5_OOS_Ridge12"    = "#C83E37",
  "M6_LowTurn_Opt"    = "#1B365D",
  "CSI300_TR"         = "#475569"
)

MODEL_LABELS <- c(
  "M1_Baseline"       = "M1 基准防御模型 (原版4因子)",
  "M2_EqualWeight4"   = "M2 等权4因子模型",
  "M3_DynamicICIR4"   = "M3 滚动ICIR动态加权",
  "M4_ExpandedDef8"   = "M4 扩展8因子防御+量价",
  "M5_OOS_Ridge12"    = "M5 样本外滚动Ridge回归(12因子)",
  "M6_LowTurn_Opt"    = "M6 低换手优化组合 (K=15, Buf=90)",
  "CSI300_TR"         = "沪深300全收益指数 (H00300)"
)

CJK_FONT <- "Noto Sans CJK SC"

theme_quant <- function(base_size = 11, base_family = CJK_FONT) {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.background   = element_rect(fill = "white", color = NA),
      panel.background  = element_rect(fill = "white", color = NA),
      panel.grid.major  = element_line(color = "#E8EDF2", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      panel.border      = element_rect(color = "#CBD5E1", fill = NA, linewidth = 0.5),
      plot.title        = element_text(face = "bold", size = base_size + 2.5, color = "#0F172A",
                                       margin = margin(b = 4)),
      plot.subtitle     = element_text(size = base_size - 0.5, color = "#475569",
                                       margin = margin(b = 10)),
      plot.caption      = element_text(size = base_size - 2, color = "#64748B", hjust = 1,
                                       margin = margin(t = 8)),
      axis.title        = element_text(face = "bold", size = base_size - 0.5, color = "#1E293B"),
      axis.text         = element_text(size = base_size - 1.2, color = "#334155"),
      axis.ticks        = element_line(color = "#CBD5E1", linewidth = 0.4),
      legend.position   = "bottom",
      legend.title      = element_text(face = "bold", size = base_size - 1, color = "#1E293B"),
      legend.text       = element_text(size = base_size - 1.2, color = "#334155"),
      legend.key.width  = unit(1.3, "cm"),
      legend.background = element_rect(fill = "white", color = NA),
      strip.background  = element_rect(fill = "#F1F5F9", color = "#CBD5E1", linewidth = 0.4),
      strip.text        = element_text(face = "bold", size = base_size - 0.8, color = "#0F172A"),
      plot.margin       = margin(12, 16, 10, 12)
    )
}

save_pub_plot <- function(plot_obj, filename, width = 10.5, height = 6.2, dpi = 300) {
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ragg::agg_png(filename, width = width, height = height, units = "in", res = dpi, background = "white")
  print(plot_obj)
  dev.off()
  invisible(filename)
}

# Comprehensive quantitative performance evaluation
compute_perf_metrics <- function(daily_dt, bench_nav_vec, name = "Strategy", rf_annual = 0.015) {
  # daily_dt has columns: date, nav, equity, cost, turnover, drawdown
  # bench_nav_vec aligns with daily_dt$date (with base = 1.0 on day 0)
  n <- nrow(daily_dt)
  nav <- daily_dt$nav
  bnav <- bench_nav_vec
  ret <- c(nav[1L] / 1 - 1, nav[-1L] / nav[-n] - 1)
  bret <- c(bnav[1L] / 1 - 1, bnav[-1L] / bnav[-n] - 1)
  ex_ret <- ret - bret

  ann_factor <- 242
  rf_daily <- (1 + rf_annual)^(1 / ann_factor) - 1

  total_ret <- tail(nav, 1L) - 1
  bench_tot <- tail(bnav, 1L) - 1
  cagr <- (1 + total_ret)^(ann_factor / n) - 1
  bench_cagr <- (1 + bench_tot)^(ann_factor / n) - 1
  ann_vol <- sd(ret) * sqrt(ann_factor)
  bench_vol <- sd(bret) * sqrt(ann_factor)

  sharpe <- mean(ret - rf_daily) / sd(ret) * sqrt(ann_factor)
  down_dev <- sqrt(mean(pmin(ret - rf_daily, 0)^2)) * sqrt(ann_factor)
  sortino <- (mean(ret - rf_daily) * ann_factor) / down_dev

  dd <- nav / cummax(c(1, nav))[-1L] - 1
  max_dd <- min(dd)
  bdd <- bnav / cummax(c(1, bnav))[-1L] - 1
  bench_max_dd <- min(bdd)
  calmar <- ifelse(abs(max_dd) > 1e-9, cagr / abs(max_dd), NA_real_)

  # Max drawdown duration in trading days
  peak_idx <- which(dd == 0)
  underwater <- dd < 0
  rle_u <- rle(underwater)
  max_dd_days <- if (any(rle_u$values)) max(rle_u$lengths[rle_u$values]) else 0L

  te <- sd(ex_ret) * sqrt(ann_factor)
  ir <- ifelse(te > 1e-9, mean(ex_ret) * ann_factor / te, NA_real_)

  # CAPM regression with Newey-West t-stat for Alpha
  fit <- lm(I(ret - rf_daily) ~ I(bret - rf_daily))
  beta <- unname(coef(fit)[2L])
  alpha_daily <- unname(coef(fit)[1L])
  alpha_ann <- alpha_daily * ann_factor
  nw_vcov <- sandwich::NeweyWest(fit, lag = 5L, prewhite = FALSE)
  alpha_t <- alpha_daily / sqrt(nw_vcov[1L, 1L])

  # Up/Down capture
  up_idx <- bret > 0
  dn_idx <- bret < 0
  up_cap <- ifelse(sum(up_idx) > 0, mean(ret[up_idx]) / mean(bret[up_idx]), NA_real_)
  dn_cap <- ifelse(sum(dn_idx) > 0, mean(ret[dn_idx]) / mean(bret[dn_idx]), NA_real_)

  # Win rate, P/L ratio, Tail risk
  win_rate <- mean(ret > 0)
  ex_win_rate <- mean(ex_ret > 0)
  pl_ratio <- mean(ret[ret > 0]) / abs(mean(ret[ret < 0]))
  var_95 <- unname(quantile(ret, 0.05))
  cvar_95 <- mean(ret[ret <= var_95])
  skew <- mean((ret - mean(ret))^3) / (sd(ret)^3)
  kurt <- mean((ret - mean(ret))^4) / (sd(ret)^4) - 3

  data.table(
    model             = name,
    trading_days      = n,
    total_return      = total_ret,
    cagr              = cagr,
    bench_return      = bench_tot,
    excess_return     = total_ret - bench_tot,
    ann_vol           = ann_vol,
    sharpe            = sharpe,
    sortino           = sortino,
    calmar            = calmar,
    max_drawdown      = max_dd,
    max_dd_days       = max_dd_days,
    tracking_error    = te,
    info_ratio        = ir,
    alpha_ann         = alpha_ann,
    alpha_t           = alpha_t,
    beta              = beta,
    up_capture        = up_cap,
    down_capture      = dn_cap,
    daily_win_rate    = win_rate,
    excess_win_rate   = ex_win_rate,
    pl_ratio          = pl_ratio,
    var_95            = var_95,
    cvar_95           = cvar_95,
    skewness          = skew,
    excess_kurtosis   = kurt,
    total_cost        = if ("cost" %in% names(daily_dt)) sum(daily_dt$cost) else 0,
    mean_turnover     = if ("turnover" %in% names(daily_dt)) mean(daily_dt$turnover) else 0,
    ending_equity     = if ("equity" %in% names(daily_dt)) tail(daily_dt$equity, 1L) else tail(nav, 1L) * 1e6
  )
}

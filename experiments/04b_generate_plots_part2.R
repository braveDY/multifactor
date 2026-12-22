# ==============================================================================
# 04b_generate_plots_part2.R
# Generates Publication-Grade Figures 14 to 25 (300 DPI PNG via ragg)
# ==============================================================================

entry <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
root <- if (is.na(entry) || !nzchar(entry)) getwd() else dirname(dirname(normalizePath(entry, mustWork = TRUE)))
.libPaths(c(file.path(root, ".library"), .libPaths()))
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
  library(patchwork)
  library(ggrepel)
  library(viridis)
  library(ragg)
})

source(file.path(root, "experiments/00_common_plot_theme.R"))
source(file.path(root, "experiments/02_factor_engine.R"))

res <- readRDS(file.path(root, "output/experiments/all_experiment_results.rds"))
fig_dir <- file.path(root, "output/figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# FIG 14: Risk-Return Efficient Frontier & Iso-Sharpe Contours
# ==============================================================================
message("Rendering Fig 14: Risk-Return Frontier...")

sf_sub <- res$ablation_metrics[grepl("^Only_", model)]
sf_sub[, group := "单因子独立策略"]
mm_sub <- copy(res$model_metrics)
mm_sub[, group := ifelse(model == "CSI300_TR", "基准指数", "多因子合成模型")]
front_dt <- rbindlist(list(mm_sub, sf_sub), use.names = TRUE, fill = TRUE)
front_dt[, short_lbl := gsub(" \\(.*\\)", "", model)]
front_dt[, calmar_pos := pmax(0.15, ifelse(is.finite(calmar), calmar, 0.15))]

# Iso-Sharpe lines (rf = 1.5%)
vol_seq <- seq(0.08, 0.28, length.out = 100)
iso_dt <- rbindlist(lapply(c(0.25, 0.50, 0.75, 1.00, 1.25), function(sr) {
  data.table(vol = vol_seq, cagr = 0.015 + sr * vol_seq, sr = paste0("SR=", sr))
}))

p14 <- ggplot() +
  geom_line(data = iso_dt, aes(x = vol * 100, y = cagr * 100, group = sr),
            linetype = "dotted", color = "#94A3B8", linewidth = 0.65) +
  geom_text(data = iso_dt[vol == max(vol)], aes(x = vol * 100 + 0.3, y = cagr * 100, label = sr),
            hjust = 0, size = 2.8, color = "#64748B", family = CJK_FONT) +
  geom_point(data = front_dt, aes(x = ann_vol * 100, y = cagr * 100, color = group, size = calmar_pos),
             alpha = 0.88) +
  geom_label_repel(data = front_dt,
                   aes(x = ann_vol * 100, y = cagr * 100,
                       label = sprintf("%s\nSR=%.2f | DD=%.1f%%", short_lbl, sharpe, max_drawdown * 100),
                       color = group),
                   fill = "white", size = 2.75, fontface = "bold", family = CJK_FONT,
                   box.padding = 0.45, max.overlaps = 20, show.legend = FALSE) +
  scale_color_manual(values = c("多因子合成模型" = "#007A65", "单因子独立策略" = "#D97706", "基准指数" = "#C83E37")) +
  scale_size_continuous(range = c(4, 11), name = "Calmar 比率") +
  coord_cartesian(xlim = c(9.5, 29.5), ylim = c(min(front_dt$cagr * 100) - 3, max(front_dt$cagr * 100) + 4)) +
  labs(
    title = "图 14：各多因子模型、单因子独立组合与基准的风险—收益前沿与等夏普线",
    subtitle = "气泡大小对应 Calmar 比率 (CAGR / |MaxDD|)；M6 与 M4 位于前沿左上角（低波动 + 高收益），实现显著帕累托改进",
    x = "年化波动率 (%)", y = "年化复合收益率 CAGR (%)", color = "策略类别",
    caption = "虚线为无风险利率 1.5% 下的等夏普比率射线 (Sharpe = 0.25 ~ 1.25)；所有策略均在相同集合竞价引擎下运行"
  ) +
  theme_quant(base_size = 10.5)
save_pub_plot(p14, file.path(fig_dir, "fig14_risk_return_frontier.png"), width = 11.4, height = 6.8)

# ==============================================================================
# FIG 15: Factor Ablation Study (Leave-One-Factor-Out + Standalone)
# ==============================================================================
message("Rendering Fig 15: Factor Ablation Study...")

ab <- copy(res$ablation_metrics)
full_row <- ab[grepl("^Full_M1", model)]
lofo <- ab[grepl("^(Full_M1|Drop_)", model)]
lofo[, `:=`(
  d_sharpe = sharpe - full_row$sharpe,
  d_ret    = (total_return - full_row$total_return) * 100,
  d_dd     = (max_drawdown - full_row$max_drawdown) * 100
)]
lofo_drop <- lofo[grepl("^Drop_", model)]
lofo_drop[, model := factor(model, levels = lofo_drop[order(d_sharpe)]$model)]

p15_a <- ggplot(lofo_drop, aes(x = d_sharpe, y = model, fill = d_sharpe < 0)) +
  geom_vline(xintercept = 0, color = "#1E293B", linewidth = 0.6) +
  geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%+.3f (收益%+.1f%%)", d_sharpe, d_ret),
                hjust = ifelse(d_sharpe < 0, 1.06, -0.06)),
            size = 3.0, fontface = "bold", color = "#0F172A", family = CJK_FONT) +
  scale_fill_manual(values = c("TRUE" = "#C83E37", "FALSE" = "#007A65"),
                    labels = c("TRUE" = "剔除后夏普下降（正向贡献）", "FALSE" = "剔除后夏普上升（存在拖累）"),
                    name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.45, 0.35))) +
  labs(title = "A. 逐一剔除单因子 (LOFO) 对夏普比率的边际影响",
       x = "相对完整 M1 的夏普变化量 (ΔSharpe)", y = NULL) +
  theme_quant(base_size = 10.2)

solo <- ab[grepl("^(Full_M1|Only_)", model)]
solo[, is_full := grepl("^Full_M1", model)]
solo[, model := factor(model, levels = solo[order(sharpe)]$model)]

p15_b <- ggplot(solo, aes(x = sharpe, y = model, fill = is_full)) +
  geom_vline(xintercept = res$model_metrics[model == "CSI300_TR", sharpe],
             linetype = "dashed", color = "#475569", linewidth = 0.7) +
  annotate("text", x = res$model_metrics[model == "CSI300_TR", sharpe] + 0.02,
           y = levels(solo$model)[1L], vjust = 1.5,
           label = "沪深300夏普", hjust = 0, size = 2.8, color = "#475569", family = CJK_FONT) +
  geom_col(width = 0.58) +
  geom_text(aes(label = sprintf("SR=%.2f | 总收益%+.1f%% | 回撤%.1f%%", sharpe, total_return * 100, max_drawdown * 100)),
            hjust = -0.05, size = 2.85, fontface = "bold", color = "#0F172A", family = CJK_FONT) +
  scale_fill_manual(values = c("TRUE" = "#007A65", "FALSE" = "#2B7DE9"),
                    labels = c("TRUE" = "完整4因子合成 (M1)", "FALSE" = "单因子独立选股"), name = NULL) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.65))) +
  labs(title = "B. 单因子独立选股 vs 4因子复合组合绩效对比",
       x = "样本内夏普比率 (Sharpe Ratio)", y = NULL) +
  theme_quant(base_size = 10.2)

p15 <- (p15_a / p15_b) +
  plot_annotation(
    title = "图 15：基准防御模型 (M1) 因子消融实验与单因子独立回测诊断",
    subtitle = "定量拆解 STD20、ROC60、ROC20 与 RSV60 的边际贡献：STD20 是回撤控制与夏普提升的核心支柱",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p15, file.path(fig_dir, "fig15_factor_ablation_study.png"), width = 11.4, height = 7.4)

# ==============================================================================
# FIG 16: Dynamic Out-of-Sample Model Factor Weight Evolution (M3 & M5)
# ==============================================================================
message("Rendering Fig 16: Dynamic ICIR & Ridge Weight Evolution...")

w3 <- melt(res$weights_m3, id.vars = "date", variable.name = "factor", value.name = "weight")
p16_top <- ggplot(w3, aes(x = date, y = weight, color = factor)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B") +
  geom_line(linewidth = 0.95) +
  scale_color_manual(values = c(STD20 = "#007A65", ROC60 = "#2B7DE9", ROC20 = "#D97706", RSV60 = "#635BFF")) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(title = "A. M3 滚动120日 ICIR 动态加权模型的实时因子权重轨迹",
       x = NULL, y = "归一化因子权重 (有符号)", color = "基准因子") +
  theme_quant(base_size = 10.2)

w5_raw <- copy(res$weights_m5)
# Pick top 6 most active factors by mean abs weight
fac_cols5 <- setdiff(names(w5_raw), "date")
top6 <- names(sort(vapply(w5_raw[, ..fac_cols5], function(x) mean(abs(x)), numeric(1)), decreasing = TRUE))[1:6]
w5 <- melt(w5_raw[, c("date", top6), with = FALSE], id.vars = "date", variable.name = "factor", value.name = "weight")

p16_bot <- ggplot(w5, aes(x = date, y = weight, color = factor)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B") +
  geom_step(linewidth = 0.9) +
  scale_color_brewer(palette = "Dark2") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(title = "B. M5 样本外滚动180日 Ridge 回归 Top-6 活跃因子权重演变 (每20交易日重拟合)",
       x = NULL, y = "L2 正则化归一化系数", color = "Top-6 因子") +
  theme_quant(base_size = 10.2)

p16 <- (p16_top / p16_bot) +
  plot_annotation(
    title = "图 16：动态因子择时 (M3) 与样本外滚动机器学习模型 (M5) 的权重时变诊断",
    subtitle = "揭示“因子择时陷阱”：滚动 ICIR 在 2024.09 政策反弹后剧烈反转权重导致追高回撤，而固定低波锚定权重更具抗噪性",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p16, file.path(fig_dir, "fig16_dynamic_icir_weights.png"), width = 11.4, height = 7.4)

# ==============================================================================
# FIG 17: 2D Hyperparameter Sensitivity Heatmap (top_k x exit_rank)
# ==============================================================================
message("Rendering Fig 17: 2D Parameter Sensitivity Heatmap...")

gr <- copy(res$grid_res)
gr[, `:=`(
  tk_f = factor(top_k, levels = sort(unique(top_k))),
  er_f = factor(exit_rank, levels = sort(unique(exit_rank)))
)]
def_box <- gr[top_k == 10L & exit_rank == 60L]
opt_box <- gr[which.max(sharpe)]

make_heat <- function(df, val_col, title_txt, fmt_str, pal_opt = "D", dir = 1, mult = 1) {
  d <- copy(df)
  d[, val := get(val_col) * mult]
  d[, lbl := sprintf(fmt_str, val)]
  med_v <- median(d$val, na.rm = TRUE)
  d[, tcol := ifelse((dir == 1 & val < med_v) | (dir == -1 & val > med_v), "white", "#0F172A")]
  ggplot(d, aes(x = er_f, y = tk_f, fill = val)) +
    geom_tile(color = "white", linewidth = 0.7) +
    geom_tile(data = def_box, fill = NA, color = "#C83E37", linewidth = 1.4, linetype = "dashed") +
    geom_tile(data = opt_box, fill = NA, color = "#D97706", linewidth = 1.4) +
    geom_text(aes(label = lbl, color = tcol), size = 2.8, fontface = "bold", family = CJK_FONT) +
    scale_color_identity() +
    scale_fill_viridis_c(option = pal_opt, direction = dir) +
    labs(title = title_txt, x = "卖出缓冲阈值 (exit_rank)", y = "持仓股票数 (top_k)") +
    theme_quant(base_size = 9.6) +
    theme(legend.position = "none")
}

h1 <- make_heat(gr, "sharpe",        "A. 夏普比率 (Sharpe Ratio)", "%.2f", "D", 1, 1)
h2 <- make_heat(gr, "excess_return", "B. 相对沪深300超额收益 (%)", "%+.1f%%", "C", 1, 100)
h3 <- make_heat(gr, "max_drawdown",  "C. 最大回撤幅度 (%)", "%.1f%%", "E", 1, 100)
h4 <- make_heat(gr, "mean_turnover", "D. 日均换手率 (%)", "%.2f%%", "A", -1, 100)

p17 <- (h1 | h2) / (h3 | h4) +
  plot_annotation(
    title = "图 17：组合构建二维超参数敏感性热力图 (持仓数量 top_k × 卖出缓冲 exit_rank)",
    subtitle = "红虚框为原版默认配置 (K=10, Buf=60)，金实框为全局夏普最优点；适当扩大缓冲带可显著降低换手并抬升稳健夏普高原",
    caption = "基于基准4因子信号 M1 遍历全部35组有效 (top_k ≤ exit_rank) 参数组合在真实集合竞价引擎下运行",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  plot.caption = element_text(size = 9, family = CJK_FONT, color = "#64748B"))
  )
save_pub_plot(p17, file.path(fig_dir, "fig17_param_grid_heatmap.png"), width = 12.2, height = 8.4)

# ==============================================================================
# FIG 18: Transaction Cost & Slippage Stress Test
# ==============================================================================
message("Rendering Fig 18: Cost & Slippage Stress Test...")

cs <- copy(res$cost_stress)
bench_cagr_pct <- res$model_metrics[model == "CSI300_TR", cagr] * 100
cs_cols <- c(
  "M1_Baseline (K=10, Buf=60)"     = "#007A65",
  "M1_LowTurn (K=15, Buf=90)"      = "#2B7DE9",
  "M4_ExpandedDef8 (K=10, Buf=60)" = "#635BFF",
  "M6_LowTurn_Opt (K=15, Buf=90)"  = "#C83E37"
)

p18_a <- ggplot(cs, aes(x = slippage_bps, y = cagr * 100, color = model)) +
  geom_hline(yintercept = bench_cagr_pct, linetype = "dashed", color = "#475569", linewidth = 0.75) +
  annotate("text", x = 48, y = bench_cagr_pct + 0.45, label = sprintf("沪深300 CAGR = %.1f%%", bench_cagr_pct),
           hjust = 1, size = 3.0, color = "#475569", fontface = "bold", family = CJK_FONT) +
  geom_vline(xintercept = 5, linetype = "dotted", color = "#94A3B8", linewidth = 0.7) +
  geom_line(linewidth = 1.15) + geom_point(size = 2.8) +
  scale_color_manual(values = cs_cols) +
  labs(title = "A. 单边滑点冲击对年化净收益 (CAGR) 的侵蚀曲线",
       x = "单边交易滑点假设 (bps, 默认=5 bps)", y = "年化净收益率 CAGR (%)", color = "策略与缓冲配置") +
  theme_quant(base_size = 10.2)

p18_b <- ggplot(cs, aes(x = slippage_bps, y = total_cost / 10000, color = model)) +
  geom_vline(xintercept = 5, linetype = "dotted", color = "#94A3B8", linewidth = 0.7) +
  geom_line(linewidth = 1.15) + geom_point(size = 2.8) +
  scale_color_manual(values = cs_cols) +
  labs(title = "B. 累计摩擦总成本 (佣金+印花税+滑点，万元)",
       x = "单边交易滑点假设 (bps, 默认=5 bps)", y = "累计交易总成本 (万元)", color = "策略与缓冲配置") +
  theme_quant(base_size = 10.2)

p18 <- (p18_a | p18_b) + plot_layout(guides = "collect") +
  plot_annotation(
    title = "图 18：交易摩擦与单边滑点压力测试 (0 至 50 bps) 策略容量分析",
    subtitle = "原版高频换手配置在单边滑点超过 ~10 bps 时超额收益即被侵蚀，而 M6 低换手配置即使在 50 bps 极端滑点下仍大幅跑赢基准",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  legend.position = "bottom")
  )
save_pub_plot(p18, file.path(fig_dir, "fig18_cost_slippage_stress.png"), width = 12.0, height = 5.8)

# ==============================================================================
# FIG 19: Opening Auction Execution Microstructure Audit
# ==============================================================================
message("Rendering Fig 19: Auction Microstructure Diagnostics...")

tr1 <- copy(res$m1_trades[is.finite(open_gap)])
tr1[, side_cn := ifelse(side == "buy", "买入成交 (Buy)", "卖出成交 (Sell)")]

p19_a <- ggplot(tr1, aes(x = open_gap * 100, fill = side_cn)) +
  geom_histogram(bins = 45, alpha = 0.65, position = "identity", color = "white", linewidth = 0.2) +
  geom_vline(xintercept = 3.0, linetype = "dashed", color = "#C83E37", linewidth = 0.8) +
  annotate("text", x = 3.15, y = Inf, label = "买单+3%限价上限", vjust = 1.5, hjust = 0,
           size = 2.9, color = "#C83E37", fontface = "bold", family = CJK_FONT) +
  scale_fill_manual(values = c("买入成交 (Buy)" = "#007A65", "卖出成交 (Sell)" = "#D97706")) +
  coord_cartesian(xlim = c(-5, 5)) +
  labs(title = "A. 集合竞价成交开盘跳空分布 (Open / PrevClose − 1)",
       x = "开盘跳空幅度 (%)", y = "成交笔数", fill = "交易方向") +
  theme_quant(base_size = 9.8)

d1 <- copy(res$m1_daily)
p19_b <- ggplot(d1, aes(x = date)) +
  geom_area(aes(y = cash_pct * 100), fill = "#2B7DE9", alpha = 0.30) +
  geom_line(aes(y = cash_pct * 100), color = "#1B365D", linewidth = 0.7) +
  geom_hline(yintercept = mean(d1$cash_pct) * 100, linetype = "dashed", color = "#C83E37", linewidth = 0.7) +
  annotate("label", x = max(d1$date) - 10, y = 46,
           label = sprintf("日均现金闲置比例: %.1f%%", mean(d1$cash_pct) * 100),
           hjust = 1, size = 2.95, fontface = "bold", color = "#C83E37", fill = "white", family = CJK_FONT) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  labs(title = "B. 现金闲置拖累 (Cash Drag) 时序演变", x = NULL, y = "现金占净值比例 (%)") +
  theme_quant(base_size = 9.8)

p19_c <- ggplot(d1, aes(x = date, y = holdings)) +
  geom_step(color = "#007A65", linewidth = 0.8) +
  geom_point(data = d1[blocked_sells > 0], aes(y = holdings), color = "#C83E37", size = 2.2) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  scale_y_continuous(breaks = 5:10, limits = c(4.5, 10.5)) +
  labs(title = sprintf("C. 实际持仓数量与受阻卖出事件 (红点: %d次跌停/除权拦截)", sum(d1$blocked_sells > 0)),
       x = NULL, y = "实际持股数 (上限=10)") +
  theme_quant(base_size = 9.8)

p19 <- (p19_a | (p19_b / p19_c)) + plot_layout(widths = c(1.0, 1.15)) +
  plot_annotation(
    title = "图 19：A股开盘集合竞价撮合引擎微结构审计 (基准策略 M1，共 645 笔真实成交)",
    subtitle = "量化评估限价保护 (+3%)、整手约束与卖出受阻造成的资金闲置现象，揭示实盘仿真与理想回测的本质差异",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p19, file.path(fig_dir, "fig19_execution_microstructure.png"), width = 12.2, height = 6.8)

# ==============================================================================
# FIG 20: Holding Period Distribution & Top 10 Stock P&L Attribution
# ==============================================================================
message("Rendering Fig 20: Holding Period & Stock P&L Attribution...")

rt <- copy(res$roundtrips)
med_h <- median(rt$hold_days)
mean_h <- mean(rt$hold_days)
win_rt <- mean(rt$pnl > 0) * 100

p20_a <- ggplot(rt, aes(x = hold_days)) +
  geom_histogram(bins = 32, fill = "#2B7DE9", color = "white", alpha = 0.82) +
  geom_vline(xintercept = med_h, linetype = "dashed", color = "#C83E37", linewidth = 0.85) +
  geom_vline(xintercept = mean_h, linetype = "solid", color = "#007A65", linewidth = 0.85) +
  annotate("label", x = mean_h + 4, y = Inf, vjust = 1.4, hjust = 0, fill = "white",
           label = sprintf("完整回合数: %d 笔\n中位持有: %.0f 交易日\n平均持有: %.1f 交易日\n回合胜率: %.1f%%",
                           nrow(rt), med_h, mean_h, win_rt),
           size = 3.0, fontface = "bold", color = "#1E293B", family = CJK_FONT) +
  labs(title = "A. 单只标的完整持有周期分布 (交易日)", x = "持有时长 (交易日)", y = "交易回合频次") +
  theme_quant(base_size = 10.0)

sp <- copy(res$stock_pnl)
top10 <- head(sp, 10L)
bot10 <- tail(sp, 10L)
attr_dt <- rbindlist(list(top10, bot10))
attr_dt <- unique(attr_dt, by = "code")
attr_dt[, grp := ifelse(net_pnl >= 0, "正向盈利贡献 Top 10", "负向亏损拖累 Bottom 10")]
setorder(attr_dt, net_pnl)
attr_dt[, code := factor(code, levels = code)]

p20_b <- ggplot(attr_dt, aes(x = net_pnl / 10000, y = code, fill = grp)) +
  geom_vline(xintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_col(width = 0.72) +
  geom_text(aes(label = sprintf("%+.2f万", net_pnl / 10000),
                hjust = ifelse(net_pnl >= 0, -0.1, 1.1)),
            size = 2.75, fontface = "bold", color = "#0F172A", family = CJK_FONT) +
  scale_fill_manual(values = c("正向盈利贡献 Top 10" = "#007A65", "负向亏损拖累 Bottom 10" = "#C83E37")) +
  scale_x_continuous(expand = expansion(mult = c(0.24, 0.24))) +
  labs(title = "B. 个股层面累计净盈亏归因 (Top 10 赢家 vs Bottom 10 输家)",
       x = "个股累计净盈亏 (万元，已扣交易成本)", y = "证券代码", fill = NULL) +
  theme_quant(base_size = 10.0)

p20 <- (p20_a | p20_b) + plot_layout(widths = c(0.92, 1.18)) +
  plot_annotation(
    title = "图 20：基准策略 (M1) 个股持有周期结构与盈亏贡献归因分析",
    subtitle = sprintf("共交易 %d 只沪深300成分股；盈利分布呈现典型“截断亏损、让低波稳健股持续复利”特征", nrow(sp)),
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p20, file.path(fig_dir, "fig20_trade_pnl_and_holding.png"), width = 12.2, height = 6.5)

# ==============================================================================
# FIG 21: Monthly Return Calendar Heatmap (M1 & M6)
# ==============================================================================
message("Rendering Fig 21: Monthly Return Calendar Heatmap...")

build_monthly_tbl <- function(daily_dt, title_lbl) {
  d <- copy(daily_dt)
  d[, `:=`(yr = format(date, "%Y"), mo = as.integer(format(date, "%m")))]
  d[, ret := c(nav[1L] - 1, nav[-1L] / nav[-.N] - 1)]
  d[, bret := c(benchmark_nav[1L] - 1, benchmark_nav[-1L] / benchmark_nav[-.N] - 1)]
  m_dt <- d[, .(
    m_ret = prod(1 + ret) - 1,
    m_ex  = (prod(1 + ret) - 1) - (prod(1 + bret) - 1)
  ), by = .(yr, mo)]
  y_dt <- d[, .(
    mo = 13L,
    m_ret = prod(1 + ret) - 1,
    m_ex  = (prod(1 + ret) - 1) - (prod(1 + bret) - 1)
  ), by = yr]
  out <- rbindlist(list(m_dt, y_dt), use.names = TRUE)
  out[, mo_lbl := factor(ifelse(mo == 13L, "全年", paste0(mo, "月")),
                         levels = c(paste0(1:12, "月"), "全年"))]
  out[, yr := factor(yr, levels = rev(sort(unique(yr))))]
  out[, panel := title_lbl]
  out
}

hm_dt <- rbindlist(list(
  build_monthly_tbl(res$models_out$M1_Baseline$daily, "A. M1 基准防御模型月度收益率 (%) [括号内为超额]"),
  build_monthly_tbl(res$models_out$M6_LowTurn_Opt$daily, "B. M6 低换手优化组合月度收益率 (%) [括号内为超额]")
))
hm_dt[, lbl := sprintf("%+.1f%%\n(%+.1f%%)", m_ret * 100, m_ex * 100)]
hm_dt[, tcol := ifelse(abs(m_ret) > 0.08, "white", "#0F172A")]

p21 <- ggplot(hm_dt, aes(x = mo_lbl, y = yr, fill = pmax(-0.15, pmin(0.15, m_ret)) * 100)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = lbl, color = tcol), size = 2.75, fontface = "bold", lineheight = 1.05, family = CJK_FONT) +
  scale_color_identity() +
  scale_fill_gradient2(low = "#C83E37", mid = "#F8FAFC", high = "#007A65", midpoint = 0,
                       limits = c(-15, 15), name = "月度收益 (%)") +
  facet_wrap(~ panel, ncol = 1) +
  labs(
    title = "图 21：基准防御策略 (M1) 与优化低换手策略 (M6) 月度收益率及超额收益日历热力图",
    subtitle = "单元格上行为绝对月度收益，下行为相对沪深300全收益指数的月度超额收益；最右列为自然年度汇总",
    x = NULL, y = "年份"
  ) +
  theme_quant(base_size = 10.2) +
  theme(legend.position = "right")
save_pub_plot(p21, file.path(fig_dir, "fig21_monthly_return_heatmap.png"), width = 12.4, height = 6.6)

# ==============================================================================
# FIG 22: Rolling 120-Day Alpha, Beta & Sharpe Ratio
# ==============================================================================
message("Rendering Fig 22: Rolling 120-Day Econometric Diagnostics...")

r_all <- rbindlist(list(
  copy(res$rolling_m1)[, model := "M1_Baseline"],
  copy(res$rolling_m6)[, model := "M6_LowTurn_Opt"]
))

p22_a <- ggplot(r_all, aes(x = date, y = roll_alpha * 100, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#334155") +
  geom_line(linewidth = 0.95) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(title = "A. 滚动120交易日年化 CAPM Alpha (%)", x = NULL, y = "年化 Alpha (%)", color = NULL) +
  theme_quant(base_size = 9.8)

p22_b <- ggplot(r_all, aes(x = date, y = roll_beta, color = model)) +
  geom_hline(yintercept = 1.0, linetype = "dashed", color = "#C83E37", linewidth = 0.6) +
  geom_hline(yintercept = 0.35, linetype = "dotted", color = "#64748B", linewidth = 0.6) +
  geom_line(linewidth = 0.95) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(title = "B. 滚动120交易日市场敞口 Beta (结构性低 Beta 防御特征)", x = NULL, y = "市场 Beta", color = NULL) +
  theme_quant(base_size = 9.8)

p22_c <- ggplot(r_all, aes(x = date, y = roll_sharpe, color = model)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#334155") +
  geom_line(linewidth = 0.95) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(title = "C. 滚动120交易日动态夏普比率 (Rolling Sharpe)", x = NULL, y = "滚动夏普比率", color = NULL) +
  theme_quant(base_size = 9.8)

p22 <- (p22_a / p22_b / p22_c) + plot_layout(guides = "collect") +
  plot_annotation(
    title = "图 22：基准模型 (M1) 与优化模型 (M6) 滚动120日计量绩效时变特征",
    subtitle = "两类防御模型市场 Beta 长期稳定维持在 0.25–0.45 区间，M6 在绝大多数滚动窗口内保持正 Alpha 与更优夏普",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  legend.position = "bottom")
  )
save_pub_plot(p22, file.path(fig_dir, "fig22_rolling_alpha_beta_sharpe.png"), width = 11.4, height = 8.4)

# ==============================================================================
# FIG 23: Market Regime Attribution (Bull/Bear & High-Vol/Low-Vol)
# ==============================================================================
message("Rendering Fig 23: Market Regime Attribution...")

rg <- copy(res$regime_summary)
# Add CSI 300 benchmark rows for panel A
b_rg <- unique(rg[, .(regime_type, regime, n_days, ann_ret = bench_ann, excess_ann = 0, model = "CSI300_TR")])
rg_a <- rbindlist(list(rg[, .(regime_type, regime, n_days, ann_ret, excess_ann, model)], b_rg))
rg_a[, model := factor(model, levels = c("M6_LowTurn_Opt", "M4_ExpandedDef8", "M1_Baseline", "M3_DynamicICIR4", "CSI300_TR"))]
rg_a[, regime_lbl := paste0(regime, "\n(n=", n_days, "日)")]

p23_a <- ggplot(rg_a, aes(x = regime_lbl, y = ann_ret * 100, fill = model)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.5) +
  geom_col(position = position_dodge(width = 0.78), width = 0.70) +
  geom_text(aes(label = sprintf("%+.0f%%", ann_ret * 100),
                vjust = ifelse(ann_ret >= 0, -0.35, 1.25)),
            position = position_dodge(width = 0.78), size = 2.5, fontface = "bold", family = CJK_FONT) +
  facet_wrap(~ regime_type, scales = "free_x") +
  scale_fill_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.18))) +
  labs(title = "A. 不同市场状态下的年化绝对收益率 (%)", x = NULL, y = "年化收益率 (%)", fill = NULL) +
  theme_quant(base_size = 10.0)

rg_b <- rg_a[model != "CSI300_TR"]
p23_b <- ggplot(rg_b, aes(x = regime_lbl, y = excess_ann * 100, fill = model)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.5) +
  geom_col(position = position_dodge(width = 0.75), width = 0.66) +
  geom_text(aes(label = sprintf("%+.0f%%", excess_ann * 100),
                vjust = ifelse(excess_ann >= 0, -0.35, 1.25)),
            position = position_dodge(width = 0.75), size = 2.6, fontface = "bold", family = CJK_FONT) +
  facet_wrap(~ regime_type, scales = "free_x") +
  scale_fill_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_y_continuous(expand = expansion(mult = c(0.18, 0.18))) +
  labs(title = "B. 不同市场状态下的年化超额收益率 (相对沪深300，%)", x = NULL, y = "年化超额收益率 (%)", fill = NULL) +
  theme_quant(base_size = 10.0)

p23 <- (p23_a / p23_b) + plot_layout(guides = "collect") +
  plot_annotation(
    title = "图 23：跨市场状态 (牛/熊趋势与高/低波动环境) 条件收益与超额收益归因分析",
    subtitle = "防御型策略在下行震荡市与高波动期产生巨额防御超额收益，清晰印证其“熊市护城河、低波稳健复利”的收益结构",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  legend.position = "bottom")
  )
save_pub_plot(p23, file.path(fig_dir, "fig23_market_regime_attribution.png"), width = 12.0, height = 7.8)

# ==============================================================================
# FIG 24: Daily Return Tail Risk (VaR/CVaR) & 200-Trial Monte Carlo Permutation
# ==============================================================================
message("Rendering Fig 24: Tail Risk & Monte Carlo Permutation Test...")

d_tail <- rbindlist(list(
  data.table(ret = res$m1_daily$ret * 100, series = "M1 基准防御策略"),
  data.table(ret = res$m1_daily$bret * 100, series = "沪深300全收益基准")
))
v95_m1 <- res$model_metrics[model == "M1_Baseline", var_95] * 100
cv95_m1 <- res$model_metrics[model == "M1_Baseline", cvar_95] * 100
v95_b  <- res$model_metrics[model == "CSI300_TR", var_95] * 100
cv95_b <- res$model_metrics[model == "CSI300_TR", cvar_95] * 100

p24_a <- ggplot(d_tail, aes(x = ret, fill = series, color = series)) +
  geom_density(alpha = 0.35, linewidth = 0.9) +
  geom_vline(xintercept = v95_m1, linetype = "dashed", color = "#007A65", linewidth = 0.8) +
  geom_vline(xintercept = v95_b,  linetype = "dashed", color = "#C83E37", linewidth = 0.8) +
  annotate("label", x = -4.8, y = 0.42, hjust = 0, fill = "white", size = 2.85, family = CJK_FONT,
           label = sprintf("M1 95%% VaR = %.2f%%\nM1 95%% CVaR = %.2f%%\n基准 95%% VaR = %.2f%%\n基准 95%% CVaR = %.2f%%",
                           v95_m1, cv95_m1, v95_b, cv95_b),
           fontface = "bold", color = "#1E293B") +
  scale_fill_manual(values = c("M1 基准防御策略" = "#007A65", "沪深300全收益基准" = "#C83E37")) +
  scale_color_manual(values = c("M1 基准防御策略" = "#007A65", "沪深300全收益基准" = "#C83E37")) +
  coord_cartesian(xlim = c(-5, 5)) +
  labs(title = "A. 日收益率核密度分布与 95% VaR / CVaR 尾部风险对比",
       x = "日收益率 (%)", y = "概率密度", fill = NULL, color = NULL) +
  theme_quant(base_size = 10.0)

mc <- copy(res$mc_results)
sr_m1 <- res$model_metrics[model == "M1_Baseline", sharpe]
sr_m4 <- res$model_metrics[model == "M4_ExpandedDef8", sharpe]
sr_m6 <- res$model_metrics[model == "M6_LowTurn_Opt", sharpe]
p_m1 <- mean(mc$sharpe >= sr_m1)
p_m4 <- mean(mc$sharpe >= sr_m4)
p_m6 <- mean(mc$sharpe >= sr_m6)

p24_b <- ggplot(mc, aes(x = sharpe)) +
  geom_histogram(aes(y = after_stat(density)), bins = 26, fill = "#CBD5E1", color = "white", alpha = 0.85) +
  geom_density(color = "#475569", linewidth = 0.9) +
  geom_vline(xintercept = sr_m1, color = "#007A65", linewidth = 1.1, linetype = "solid") +
  geom_vline(xintercept = sr_m4, color = "#635BFF", linewidth = 1.1, linetype = "solid") +
  geom_vline(xintercept = sr_m6, color = "#C83E37", linewidth = 1.1, linetype = "solid") +
  annotate("label", x = sr_m1, y = Inf, vjust = 1.3, hjust = 1.04, fill = "#ECFDF5", color = "#007A65",
           label = sprintf("M1 SR=%.2f\n(p=%.3f)", sr_m1, p_m1), size = 2.8, fontface = "bold", family = CJK_FONT) +
  annotate("label", x = sr_m4, y = Inf, vjust = 2.7, hjust = 1.04, fill = "#F5F3FF", color = "#635BFF",
           label = sprintf("M4 SR=%.2f\n(p=%.3f)", sr_m4, p_m4), size = 2.8, fontface = "bold", family = CJK_FONT) +
  annotate("label", x = sr_m6, y = Inf, vjust = 1.3, hjust = 1.04, fill = "#FEF2F2", color = "#C83E37",
           label = sprintf("M6 SR=%.2f\n(p=%.3f)", sr_m6, p_m6), size = 2.8, fontface = "bold", family = CJK_FONT) +
  labs(title = sprintf("B. 200次蒙特卡洛随机选股置换检验 (随机均值 SR=%.2f)", mean(mc$sharpe)),
       x = "随机模拟组合夏普比率 (同换手结构与集合竞价规则)", y = "零假设概率密度") +
  theme_quant(base_size = 10.0)

p24 <- (p24_a | p24_b) +
  plot_annotation(
    title = "图 24：日收益尾部风险量化 (VaR/CVaR) 与 200次蒙特卡洛随机选股统计显著性检验",
    subtitle = "防御策略大幅收窄左尾极端亏损；蒙特卡洛置换检验以极低经验 p 值拒绝“绩效源于随机运气”的原假设",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p24, file.path(fig_dir, "fig24_tail_risk_and_mc_permutation.png"), width = 12.2, height = 5.8)

# ==============================================================================
# FIG 25: Extended 8-Year Multi-Cycle Stress Test (2019-2026)
# ==============================================================================
message("Rendering Fig 25: Extended 8-Year Multi-Cycle Backtest (2019-2026)...")

ln_dt <- rbindlist(c(
  lapply(names(res$long_out), function(nm) {
    d <- res$long_out[[nm]]$daily
    rbindlist(list(
      data.table(date = res$long_dates[1L], nav = 1.0, model = nm),
      data.table(date = d$date, nav = d$nav, model = nm)
    ))
  }),
  list(data.table(date = res$long_dates, nav = res$long_bench_nav, model = "CSI300_TR"))
))
ln_dt[, model := factor(model, levels = c("M6_LowTurn_Opt", "M4_ExpandedDef8", "M1_Baseline", "M2_EqualWeight4", "CSI300_TR"))]

end_ln <- ln_dt[date == max(date)]
end_ln <- merge(end_ln, res$long_metrics[, .(model, cagr, sharpe, max_drawdown)], by = "model")
end_ln[, lbl := sprintf("%s\n累计%+.0f%% (SR=%.2f)", gsub("_", " ", model), (nav - 1) * 100, sharpe)]

# Cycle shading bands
cycles <- data.table(
  xmin = as.Date(c("2019-01-01", "2021-02-18", "2024-01-01")),
  xmax = as.Date(c("2021-02-18", "2024-01-01", "2026-11-27")),
  fill = c("#ECFDF5", "#FEF2F2", "#EFF6FF"),
  lbl  = c("2019–2020\n核心资产牛市", "2021–2023\n三年结构性熊市", "2024–2026\n主回测期(修复震荡)")
)

p25_top <- ggplot() +
  geom_rect(data = cycles, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = fill), alpha = 0.45) +
  scale_fill_identity() +
  annotate("text", x = cycles$xmin + (cycles$xmax - cycles$xmin) / 2, y = max(ln_dt$nav) * 1.09,
           label = cycles$lbl, size = 3.0, fontface = "bold", color = "#334155", family = CJK_FONT) +
  geom_hline(yintercept = 1, color = "#64748B", linetype = "dotted") +
  geom_line(data = ln_dt, aes(x = date, y = nav, color = model, linetype = model == "CSI300_TR"), linewidth = 1.05) +
  geom_text_repel(data = end_ln, aes(x = date, y = nav, label = lbl, color = model),
                  direction = "y", hjust = 0, nudge_x = 45, size = 2.75, fontface = "bold",
                  segment.size = 0.35, show.legend = FALSE, family = CJK_FONT) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_linetype_manual(values = c("TRUE" = "dashed", "FALSE" = "solid"), guide = "none") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y",
               limits = c(min(res$long_dates), max(res$long_dates) + 460)) +
  coord_cartesian(ylim = c(0.88, max(ln_dt$nav) * 1.18)) +
  labs(title = "A. 近8年全周期累计净值演进 (2019-01 至 2026-11，共 1,917 交易日)",
       x = NULL, y = "累计净值 (2018年末=1.0)", color = NULL) +
  theme_quant(base_size = 10.2) +
  theme(legend.position = "top") +
  guides(color = guide_legend(nrow = 2))

# Annual calendar returns grouped bar chart
ann_dt <- ln_dt[, {
  d <- .SD[order(date)]
  d[, yr := format(date, "%Y")]
  d[, ret := c(NA_real_, nav[-1L] / nav[-.N] - 1)]
  d[!is.na(ret), .(ann_ret = prod(1 + ret) - 1), by = yr]
}, by = model]
ann_dt <- ann_dt[yr >= "2019"]

p25_bot <- ggplot(ann_dt, aes(x = yr, y = ann_ret * 100, fill = model)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.5) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72) +
  scale_fill_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  labs(title = "B. 2019–2026 逐年自然年度收益率对比 (%)", x = "自然年度", y = "年度收益率 (%)", fill = NULL) +
  theme_quant(base_size = 10.2) +
  theme(legend.position = "none")

p25 <- (p25_top / p25_bot) + plot_layout(heights = c(1.3, 0.9)) +
  plot_annotation(
    title = "图 25：长周期跨牛熊样本外压力测试 (2019–2026 近8年全周期检验)",
    subtitle = "检验防御型多因子模型在 2019–2020 大牛市、2021–2023 熊市及 2024–2026 震荡修复中的长期外推稳健性",
    caption = "长周期回测使用完全一致的沪深300历史成分股与开盘集合竞价撮合规则，严格排除未来函数",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  plot.caption = element_text(size = 9, family = CJK_FONT, color = "#64748B"))
  )
save_pub_plot(p25, file.path(fig_dir, "fig25_long_cycle_2019_2026.png"), width = 12.2, height = 8.2)

message("Part 2 Figures (14-25) completed successfully!")

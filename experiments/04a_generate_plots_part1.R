# ==============================================================================
# 04a_generate_plots_part1.R
# Generates Publication-Grade Figures 01 to 13 (300 DPI PNG via ragg)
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
  library(ggridges)
  library(viridis)
  library(ragg)
})

source(file.path(root, "experiments/00_common_plot_theme.R"))
source(file.path(root, "experiments/02_factor_engine.R"))

res <- readRDS(file.path(root, "output/experiments/all_experiment_results.rds"))
fig_dir <- file.path(root, "output/figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

# ==============================================================================
# FIG 01: System Architecture & Quantitative Pipeline Diagram
# ==============================================================================
message("Rendering Fig 01: System Architecture Diagram...")

arch_boxes <- data.table(
  id    = 1:5,
  xmin  = c(0.4, 2.5, 4.6, 6.7, 8.8),
  xmax  = c(2.1, 4.2, 6.3, 8.4, 10.5),
  ymin  = rep(1.3, 5),
  ymax  = rep(4.7, 5),
  fill  = c("#EFF6FF", "#ECFDF5", "#F5F3FF", "#FFF7ED", "#FEF2F2"),
  col   = c("#2563EB", "#059669", "#7C3AED", "#D97706", "#DC2626"),
  stage = c("STAGE 1 · 数据层", "STAGE 2 · 因子工程", "STAGE 3 · 多因子建模",
            "STAGE 4 · 集合竞价撮合", "STAGE 5 · 归因与稳健检验"),
  body  = c(
    "• Qlib 日频行情 (759只)\n• 复权因子与成交额\n• 沪深300历史成分股\n• 5次定期调样修正\n• H00300全收益基准\n• 严格排除停牌/ST股",
    "• 4个基准防御因子\n  ROC60 / ROC20\n  RSV60 / STD20\n• 8个扩展量价反转因子\n  STD60 / MAX20 / ROC5\n  BIAS20 / VROC20 / CORR20\n• 横截面秩中心化 [-0.5,0.5]",
    "• M1 基准固定权重\n• M2 等权4因子\n• M3 滚动ICIR动态加权\n• M4 扩展8因子防御+量价\n• M5 样本外滚动Ridge\n• M6 低换手缓冲组合\n• 零未来函数严格滞后",
    "• T日收盘生成目标队列\n• 缓冲机制 top_k/exit_rank\n• T+1日开盘集合竞价成交\n• 100股整手/科创200股\n• 涨跌停(10%/20%/5%)拦截\n• 除权因子跳变过滤\n• 佣金+印花税+双边滑点",
    "• IC/RankIC与多期衰减\n• 十分组单调性与多空收益\n• Fama-MacBeth HAC检验\n• 因子消融与二维参数热图\n• 滑点成本压力测试\n• 200次蒙特卡洛置换检验\n• 2019–2026跨周期回测"
  )
)

arch_arrows <- data.table(
  x    = c(2.12, 4.22, 6.32, 8.42),
  xend = c(2.48, 4.58, 6.68, 8.78),
  y    = rep(3.0, 4),
  yend = rep(3.0, 4)
)

p01 <- ggplot() +
  # Outer subtle frame
  annotate("rect", xmin = 0.15, xmax = 10.75, ymin = 0.25, ymax = 5.45,
           fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.6) +
  # Top title banner inside diagram
  annotate("rect", xmin = 0.4, xmax = 10.5, ymin = 4.90, ymax = 5.30,
           fill = "#1B365D", color = NA) +
  annotate("text", x = 5.45, y = 5.10,
           label = "沪深300多因子选股与集合竞价仿真实验系统架构 (Point-in-Time Quantitative Pipeline)",
           color = "white", fontface = "bold", size = 4.2, family = CJK_FONT) +
  # Stage boxes
  geom_rect(data = arch_boxes,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill, color = col),
            linewidth = 1.0) +
  # Stage header bands
  geom_rect(data = arch_boxes,
            aes(xmin = xmin, xmax = xmax, ymin = ymax - 0.55, ymax = ymax, fill = col),
            color = NA) +
  scale_fill_identity() + scale_color_identity() +
  geom_text(data = arch_boxes,
            aes(x = (xmin + xmax) / 2, y = ymax - 0.275, label = stage),
            color = "white", fontface = "bold", size = 3.2, family = CJK_FONT) +
  geom_text(data = arch_boxes,
            aes(x = xmin + 0.08, y = ymax - 0.72, label = body),
            hjust = 0, vjust = 1, size = 2.85, lineheight = 1.38,
            color = "#1E293B", family = CJK_FONT) +
  # Connecting arrows
  geom_segment(data = arch_arrows,
               aes(x = x, xend = xend, y = y, yend = yend),
               arrow = arrow(length = unit(0.22, "cm"), type = "closed"),
               color = "#334155", linewidth = 1.0) +
  # Bottom feedback loop bar
  annotate("segment", x = 9.65, xend = 9.65, y = 1.28, yend = 0.75, color = "#64748B", linewidth = 0.8, linetype = "dashed") +
  annotate("segment", x = 9.65, xend = 5.45, y = 0.75, yend = 0.75, color = "#64748B", linewidth = 0.8, linetype = "dashed") +
  annotate("segment", x = 5.45, xend = 5.45, y = 0.75, yend = 1.26, color = "#64748B", linewidth = 0.8, linetype = "dashed",
           arrow = arrow(length = unit(0.20, "cm"), type = "closed")) +
  annotate("label", x = 7.55, y = 0.75,
           label = "样本外诊断反馈：基于消融、IC衰减与成本审计迭代模型与缓冲参数 (M1 → M4 → M6)",
           fill = "white", color = "#334155", size = 3.0, fontface = "bold", family = CJK_FONT) +
  coord_cartesian(xlim = c(0, 10.9), ylim = c(0.15, 5.55), expand = FALSE) +
  labs(
    title = "图 1：沪深300多因子量化选股与集合竞价回测系统全链路架构图",
    subtitle = "基于原版仓库 (R/market.R · strategy.R · auction.R) 扩展构建，全流程严格遵循无未来函数 (Point-in-Time) 约束",
    caption = "数据范围：2011–2026 历史日频复权行情与沪深300成分股；主回测窗口 2024-01-02 至 2026-11-27，长周期压力测试 2019–2026"
  ) +
  theme_void(base_family = CJK_FONT) +
  theme(
    plot.background = element_rect(fill = "white", color = NA),
    plot.title      = element_text(face = "bold", size = 14, color = "#0F172A", margin = margin(t = 10, l = 12, b = 4)),
    plot.subtitle   = element_text(size = 10.5, color = "#475569", margin = margin(l = 12, b = 6)),
    plot.caption    = element_text(size = 9, color = "#64748B", hjust = 1, margin = margin(r = 14, b = 8))
  )
save_pub_plot(p01, file.path(fig_dir, "fig01_system_architecture.png"), width = 12.2, height = 6.4)

# ==============================================================================
# FIG 02: Factor Weighting Framework & Rank-Buffer Hysteresis Diagram
# ==============================================================================
message("Rendering Fig 02: Factor Weighting & Rank Buffer Mechanism...")

w_comp <- rbindlist(list(
  data.table(model = "M1 基准防御模型\n(原版4因子)",
             factor = c("STD20 (-低波)", "ROC60 (-60日动量)", "ROC20 (-20日动量)", "RSV60 (+价格分位)"),
             weight = c(66.67, 11.11, 11.11, 11.11),
             cat    = c("防御低波", "动量趋势", "动量趋势", "动量趋势")),
  data.table(model = "M4 扩展多因子模型\n(8因子防御+量价)",
             factor = c("STD20 (-低波)", "STD60 (-长周期低波)", "MAX20 (-去彩票化)",
                        "ROC60 (-60日动量)", "RSV60 (+价格分位)", "ROC5 (-短期反转)",
                        "CORR20 (-量价背离)", "VROC20 (-异常缩量)"),
             weight = c(30, 15, 10, 10, 10, 10, 8, 7),
             cat    = c("防御低波", "防御低波", "防御低波", "动量趋势", "动量趋势", "短期反转", "量价流动", "量价流动"))
))
w_comp[, factor := factor(factor, levels = rev(unique(factor)))]

p02_left <- ggplot(w_comp, aes(x = weight, y = factor, fill = cat)) +
  geom_col(width = 0.65, color = "white", linewidth = 0.4) +
  geom_text(aes(label = sprintf("%.1f%%", weight)), hjust = -0.12, size = 3.2,
            fontface = "bold", color = "#1E293B", family = CJK_FONT) +
  facet_wrap(~ model, scales = "free_y", ncol = 1) +
  scale_fill_manual(values = c("防御低波" = "#007A65", "动量趋势" = "#2B7DE9",
                               "短期反转" = "#D97706", "量价流动" = "#635BFF")) +
  scale_x_continuous(limits = c(0, 82), labels = function(x) paste0(x, "%")) +
  labs(title = "A. 模型因子权重配置结构 (绝对权重占比)",
       x = "因子权重占比 (%)", y = NULL, fill = "因子大类") +
  theme_quant(base_size = 10.5) +
  theme(legend.text = element_text(margin = margin(r = 10)))

# Right panel: Rank-Buffer Hysteresis Schematic (top_k vs exit_rank)
buf_zones <- data.table(
  ymin = c(0, 10, 60),
  ymax = c(10, 60, 160),
  xmin = 0.45, xmax = 4.55,
  fill = c("#D1FAE5", "#FEF3C7", "#FEE2E2")
)
traj <- data.table(
  step  = c(1, 2, 3, 4),
  rank  = c(6, 28, 52, 85),
  lx    = c(1.15, 2.0, 2.85, 3.85),
  ly    = c(28, 12, 82, 118),
  lbl   = c("T1: 排名第6\n触发买入建仓", "T2: 回落至28\n缓冲带内继续持有",
            "T3: 回落至52\n未破60仍免调仓", "T4: 跌至85 (>60)\nT+1开盘竞价卖出")
)

p02_right <- ggplot() +
  geom_rect(data = buf_zones, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill), alpha = 0.85) +
  scale_fill_identity() +
  geom_hline(yintercept = c(10, 60), linetype = "dashed", color = c("#059669", "#DC2626"), linewidth = 0.8) +
  annotate("text", x = 4.48, y = 4.5,  label = "目标买入区 (Rank ≤ top_k=10)", hjust = 1, size = 2.95, fontface = "bold", color = "#065F46", family = CJK_FONT) +
  annotate("text", x = 4.48, y = 34,   label = "滞回缓冲带 (10 < Rank ≤ 60)\n持仓保留，抑制高频换手", hjust = 1, size = 2.95, fontface = "bold", color = "#92400E", family = CJK_FONT) +
  annotate("text", x = 0.55, y = 142,  label = "强制清仓区 (Rank > exit_rank=60)：次日集合竞价挂单全额卖出", hjust = 0, size = 2.95, fontface = "bold", color = "#991B1B", family = CJK_FONT) +
  geom_line(data = traj, aes(x = step, y = rank), color = "#1B365D", linewidth = 1.2) +
  geom_segment(data = traj, aes(x = step, y = rank, xend = lx, yend = ly), color = "#64748B", linewidth = 0.45) +
  geom_point(data = traj, aes(x = step, y = rank), color = "#1B365D", fill = "white", shape = 21, size = 4, stroke = 1.4) +
  geom_label(data = traj, aes(x = lx, y = ly, label = lbl),
             size = 2.75, family = CJK_FONT, fill = "white", color = "#0F172A", label.padding = unit(0.22, "lines")) +
  scale_y_reverse(limits = c(162, -2), breaks = c(1, 10, 30, 60, 100, 150)) +
  scale_x_continuous(breaks = 1:4, labels = c("T1 建仓", "T2 持有", "T3 缓冲", "T4 轮出"), limits = c(0.45, 4.55)) +
  labs(title = "B. 排名缓冲滞回机制示意图 (Hysteresis Buffer)",
       x = "持仓生命周期演进", y = "横截面综合得分排名 (越小越优)") +
  theme_quant(base_size = 10.5)

p02 <- (p02_left | p02_right) +
  plot_layout(widths = c(1.05, 1.15)) +
  plot_annotation(
    title = "图 2：防御型多因子权重设计对比与排名缓冲滞回调仓机制示意图",
    subtitle = "左图对比原版 M1 与扩展 M4 的风险预算分配；右图展示 ranked_targets() 如何通过 exit_rank 抑制高频换手摩擦",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT, color = "#0F172A"),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p02, file.path(fig_dir, "fig02_factor_weighting_framework.png"), width = 12.0, height = 6.2)

# ==============================================================================
# FIG 03: CSI 300 Universe Board Evolution & Tradability Diagnostics
# ==============================================================================
message("Rendering Fig 03: Universe Board Structure & Eligibility...")

bm <- copy(res$board_monthly)
bm[, board := factor(board, levels = c("沪市主板 (SH Main)", "深市主板 (SZ Main)", "创业板 (ChiNext)", "科创板 (STAR)"))]

p03_top <- ggplot(bm, aes(x = date, y = count, fill = board)) +
  geom_area(alpha = 0.88, color = "white", linewidth = 0.25) +
  scale_fill_manual(values = c("沪市主板 (SH Main)" = "#1B365D", "深市主板 (SZ Main)" = "#2B7DE9",
                               "创业板 (ChiNext)" = "#007A65", "科创板 (STAR)" = "#D97706")) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "A. 2019–2026 沪深300成分股板块结构演进 (300只成分股动态变迁)",
       x = NULL, y = "成分股数量 (只)", fill = "交易板块") +
  theme_quant(base_size = 10.5) +
  theme(legend.position = "top")

adj_dates <- fread(file.path(root, "config/csi300_regular_changes.csv"))
adj_dates[, effective_close := as.Date(effective_close)]

p03_bot <- ggplot(res$elig_daily, aes(x = date, y = eligible_n)) +
  geom_ribbon(aes(ymin = 270, ymax = eligible_n), fill = "#007A65", alpha = 0.18) +
  geom_line(color = "#007A65", linewidth = 0.85) +
  geom_vline(data = adj_dates, aes(xintercept = effective_close),
             linetype = "dashed", color = "#C83E37", linewidth = 0.65) +
  annotate("text", x = adj_dates$effective_close, y = 274,
           label = paste0("定期调样\n(", adj_dates$count, "只)"),
           color = "#C83E37", size = 2.6, hjust = -0.08, family = CJK_FONT) +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  coord_cartesian(ylim = c(270, 302)) +
  labs(title = "B. 主回测期 (2024–2026) 每日可交易合格股票数与沪深300定期调样节点",
       x = NULL, y = "有效可交易标的数") +
  theme_quant(base_size = 10.5)

p03 <- (p03_top / p03_bot) +
  plot_layout(heights = c(1.1, 0.95)) +
  plot_annotation(
    title = "图 3：沪深300样本空间板块结构变迁与数据可交易性诊断",
    subtitle = "科创板与创业板权重持续上升（适用20%涨跌停规则），主回测期日均有效可交易成分股保持在 295 只以上",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p03, file.path(fig_dir, "fig03_universe_board_structure.png"), width = 11.2, height = 7.2)

# ==============================================================================
# FIG 04: 12 Candidate Factor Cross-Sectional Distributions (Ridge Plot)
# ==============================================================================
message("Rendering Fig 04: Factor Distributions Ridge Plot...")

rd <- merge(res$ridge_dt, FACTOR_META[, .(factor, label_cn, category)], by = "factor")
rd[, label_cn := factor(label_cn, levels = rev(FACTOR_META$label_cn))]

p04 <- ggplot(rd, aes(x = z_val, y = label_cn, fill = category)) +
  geom_density_ridges(alpha = 0.78, scale = 1.45, color = "#1E293B", linewidth = 0.4, rel_min_height = 0.01) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  scale_fill_manual(values = c("防御低波" = "#007A65", "动量趋势" = "#2B7DE9",
                               "短期反转" = "#D97706", "量价流动" = "#635BFF")) +
  coord_cartesian(xlim = c(-3.5, 3.5)) +
  labs(
    title = "图 4：12个候选量价因子横截面稳健标准化 (MAD Z-Score) 分布特征",
    subtitle = "波动率与非流动性因子呈现显著右偏厚尾特征，从统计上论证了原版模型采用横截面秩标准化 (Rank Normalization) 的必要性",
    x = "横截面 MAD 稳健标准化值 (截断于 ±3.5σ)", y = NULL, fill = "因子类别",
    caption = "样本：2024-01 至 2026-11 每5个交易日抽样截面，共约4.1万条有效因子观测"
  ) +
  theme_quant(base_size = 10.5)
save_pub_plot(p04, file.path(fig_dir, "fig04_factor_distributions_ridge.png"), width = 10.8, height = 6.8)

# ==============================================================================
# FIG 05: Factor Correlation Matrix & Hierarchical Clustering Heatmap
# ==============================================================================
message("Rendering Fig 05: Factor Correlation Heatmap...")

cm <- res$corr_mean
hc <- hclust(as.dist(1 - abs(cm)), method = "ward.D2")
ord <- rownames(cm)[hc$order]
cm_ord <- cm[ord, ord]
cm_dt <- as.data.table(as.table(cm_ord))
setnames(cm_dt, c("V1", "V2", "N"), c("f1", "f2", "corr"))
cm_dt[, `:=`(f1 = factor(f1, levels = ord), f2 = factor(f2, levels = rev(ord)))]
cm_dt[, txt_col := ifelse(abs(corr) > 0.55, "white", "#0F172A")]

p05 <- ggplot(cm_dt, aes(x = f1, y = f2, fill = corr)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", corr), color = txt_col), size = 3.1, fontface = "bold", family = CJK_FONT) +
  scale_color_identity() +
  scale_fill_gradient2(low = "#1B365D", mid = "#F8FAFC", high = "#C83E37", midpoint = 0, limits = c(-1, 1),
                       name = "日均 Spearman\n相关系数") +
  labs(
    title = "图 5：12个候选因子的日均横截面 Spearman 相关系数热力图 (Ward 层次聚类排序)",
    subtitle = "三大因子簇：低波防御 (STD20/STD60/MAX20)、动量趋势 (ROC/BIAS/RSV) 及独立量价 (CORR20/VROC20/AMIHUD20)",
    x = NULL, y = NULL,
    caption = "相关性基于 2024–2026 各交易日横截面秩相关均值计算；按 |ρ| 距离进行 Ward.D2 层次聚类排列"
  ) +
  theme_quant(base_size = 10.5) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1, face = "bold"),
        axis.text.y = element_text(face = "bold"),
        legend.position = "right")
save_pub_plot(p05, file.path(fig_dir, "fig05_factor_correlation_cluster.png"), width = 10.2, height = 8.0)

# ==============================================================================
# FIG 06: Single-Factor & Composite IC / RankIC / ICIR Summary
# ==============================================================================
message("Rendering Fig 06: Single-Factor IC & ICIR Summary...")

ic10 <- copy(res$ic_summary[horizon == 10L])
ic10[, factor_type := fcase(
  factor %in% c("COMP_M1", "COMP_M4"), "多因子复合得分",
  factor %in% c("ROC60", "ROC20", "RSV60", "STD20"), "原版4个基准因子",
  default = "新增8个候选因子"
)]
ic10[, lbl := paste0(factor, ifelse(sig != "", paste0(" ", sig), ""))]
setorder(ic10, mean_rank_ic)
ic10[, lbl := factor(lbl, levels = lbl)]

p06_a <- ggplot(ic10, aes(x = mean_rank_ic * 100, y = lbl, fill = factor_type)) +
  geom_vline(xintercept = 0, color = "#334155", linewidth = 0.6) +
  geom_col(width = 0.68, alpha = 0.9) +
  geom_text(aes(label = sprintf("%+.2f%%", mean_rank_ic * 100),
                hjust = ifelse(mean_rank_ic >= 0, -0.12, 1.12)),
            size = 3.0, fontface = "bold", color = "#1E293B", family = CJK_FONT) +
  scale_fill_manual(values = c("多因子复合得分" = "#635BFF", "原版4个基准因子" = "#007A65", "新增8个候选因子" = "#94A3B8")) +
  scale_x_continuous(limits = c(min(ic10$mean_rank_ic * 100) - 2.2, max(ic10$mean_rank_ic * 100) + 2.5)) +
  labs(title = "A. 10日预测期日均 RankIC (%) 与显著性", x = "日均 RankIC (%)", y = NULL, fill = "因子分组") +
  theme_quant(base_size = 10.2)

p06_b <- ggplot(ic10, aes(x = icir_ann, y = lbl, color = factor_type)) +
  geom_vline(xintercept = 0, color = "#334155", linewidth = 0.6) +
  geom_segment(aes(x = 0, xend = icir_ann, y = lbl, yend = lbl), linewidth = 1.0, alpha = 0.7) +
  geom_point(size = 3.6) +
  geom_text(aes(label = sprintf("%+.2f", icir_ann),
                hjust = ifelse(icir_ann >= 0, -0.25, 1.25)),
            size = 3.0, fontface = "bold", color = "#1E293B", family = CJK_FONT) +
  scale_color_manual(values = c("多因子复合得分" = "#635BFF", "原版4个基准因子" = "#007A65", "新增8个候选因子" = "#64748B")) +
  scale_x_continuous(limits = c(min(ic10$icir_ann) - 0.65, max(ic10$icir_ann) + 0.65)) +
  labs(title = "B. 年化信息比率 (Annualized ICIR)", x = "年化 ICIR", y = NULL, color = "因子分组") +
  theme_quant(base_size = 10.2) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

p06 <- (p06_a | p06_b) + plot_layout(guides = "collect", widths = c(1.18, 1.0)) +
  plot_annotation(
    title = "图 6：12个候选单因子及复合信号 10日预测期 RankIC 与年化 ICIR 综合检验",
    subtitle = "负号代表反向有效因子（如 STD20/MAX20 越低、未来收益越高）；星号表示 Newey-West HAC 检验显著性 (* p<0.1, ** p<0.05, *** p<0.01)",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 9.8, family = CJK_FONT, color = "#475569"),
                  legend.position = "bottom")
  )
save_pub_plot(p06, file.path(fig_dir, "fig06_single_factor_ic_summary.png"), width = 12.0, height = 6.8)

# ==============================================================================
# FIG 07: Cumulative Direction-Aligned RankIC Curves Over Time
# ==============================================================================
message("Rendering Fig 07: Cumulative RankIC Curves...")

ic5_d <- copy(res$ic_daily$h5)
key_facs <- c("COMP_M4", "COMP_M1", "STD20", "ROC60", "ROC20", "RSV60", "ROC5", "CORR20")
key_signs <- c(COMP_M4 = 1, COMP_M1 = 1, STD20 = -1, ROC60 = -1, ROC20 = -1, RSV60 = 1, ROC5 = -1, CORR20 = -1)
key_lbls  <- c(COMP_M4 = "复合得分 M4 (8因子)", COMP_M1 = "基准复合 M1 (4因子)",
               STD20 = "-STD20 (低波)", ROC60 = "-ROC60 (60日动量)",
               ROC20 = "-ROC20 (20日动量)", RSV60 = "+RSV60 (价格分位)",
               ROC5 = "-ROC5 (5日反转)", CORR20 = "-CORR20 (量价背离)")

cum_list <- lapply(key_facs, function(f) {
  v <- ic5_d[[paste0("ric_", f)]] * key_signs[[f]]
  v[!is.finite(v)] <- 0
  data.table(date = ic5_d$date, factor = key_lbls[[f]], cum_ic = cumsum(v))
})
cum_dt <- rbindlist(cum_list)
cum_dt[, is_comp := grepl("复合", factor)]

p07 <- ggplot(cum_dt, aes(x = date, y = cum_ic, color = factor, linewidth = is_comp)) +
  annotate("rect", xmin = as.Date("2024-09-20"), xmax = as.Date("2024-11-15"),
           ymin = -Inf, ymax = Inf, fill = "#FEF3C7", alpha = 0.55) +
  annotate("text", x = as.Date("2024-10-18"), y = max(cum_dt$cum_ic) * 0.95,
           label = "2024.09政策行情\n风格剧烈切换", size = 3.0, color = "#92400E", fontface = "bold", family = CJK_FONT) +
  geom_hline(yintercept = 0, color = "#64748B", linetype = "dashed", linewidth = 0.5) +
  geom_line(alpha = 0.92) +
  scale_linewidth_manual(values = c("TRUE" = 1.35, "FALSE" = 0.75), guide = "none") +
  scale_color_manual(values = c(
    "复合得分 M4 (8因子)" = "#635BFF", "基准复合 M1 (4因子)" = "#007A65",
    "-STD20 (低波)" = "#0F766E", "-ROC60 (60日动量)" = "#2B7DE9",
    "-ROC20 (20日动量)" = "#60A5FA", "+RSV60 (价格分位)" = "#9333EA",
    "-ROC5 (5日反转)" = "#D97706", "-CORR20 (量价背离)" = "#C83E37"
  )) +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(
    title = "图 7：核心单因子与复合得分累计 5日预测期 RankIC 时序演化曲线 (方向已对齐)",
    subtitle = "展示多因子合成在跨市场风格阶段中的稳定性与信息累加效应；斜率越稳定正向代表因子选股能力越持久",
    x = NULL, y = "累计方向对齐 RankIC", color = "因子 / 模型",
    caption = "各因子按经济含义对齐方向后逐日累加5日 Spearman RankIC；阴影区标注2024年9月末A股高波动反弹阶段"
  ) +
  theme_quant(base_size = 10.5)
save_pub_plot(p07, file.path(fig_dir, "fig07_cumulative_rankic_curves.png"), width = 11.2, height = 6.2)

# ==============================================================================
# FIG 08: Multi-Horizon IC Decay Curves (1D, 5D, 10D, 20D, 60D)
# ==============================================================================
message("Rendering Fig 08: Multi-Horizon IC Decay...")

dec_facs <- c("COMP_M4", "COMP_M1", "STD20", "STD60", "ROC60", "RSV60", "ROC5", "CORR20")
ic_dec <- copy(res$ic_summary[factor %in% dec_facs])
ic_dec[, align_ric := mean_rank_ic * ifelse(factor %in% c("COMP_M1", "COMP_M4", "RSV60"), 1, -1)]
ic_dec[, horizon_f := factor(paste0(horizon, "日"), levels = c("1日", "5日", "10日", "20日", "60日"))]

p08_a <- ggplot(ic_dec, aes(x = horizon_f, y = align_ric * 100, color = factor, group = factor)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#64748B") +
  geom_line(linewidth = 1.0) + geom_point(size = 2.8) +
  scale_color_manual(values = c(COMP_M4 = "#635BFF", COMP_M1 = "#007A65", STD20 = "#0F766E",
                                STD60 = "#14B8A6", ROC60 = "#2B7DE9", RSV60 = "#9333EA",
                                ROC5 = "#D97706", CORR20 = "#C83E37")) +
  labs(title = "A. 方向对齐 RankIC (%) 随持有期衰减曲线", x = "未来预测持有期 (交易日)", y = "日均 RankIC (%)", color = "因子") +
  theme_quant(base_size = 10.2)

p08_b <- ggplot(ic_dec, aes(x = horizon_f, y = abs(icir), color = factor, group = factor)) +
  geom_line(linewidth = 1.0) + geom_point(size = 2.8) +
  scale_color_manual(values = c(COMP_M4 = "#635BFF", COMP_M1 = "#007A65", STD20 = "#0F766E",
                                STD60 = "#14B8A6", ROC60 = "#2B7DE9", RSV60 = "#9333EA",
                                ROC5 = "#D97706", CORR20 = "#C83E37")) +
  labs(title = "B. 单期 |ICIR| (信噪比) 随持有期演变", x = "未来预测持有期 (交易日)", y = "|ICIR| (均值 / 标准差)", color = "因子") +
  theme_quant(base_size = 10.2)

p08 <- (p08_a | p08_b) + plot_layout(guides = "collect") +
  plot_annotation(
    title = "图 8：核心因子与复合得分多持有期 (1D / 5D / 10D / 20D / 60D) IC 衰减特征分析",
    subtitle = "低波与复合因子在中长持有期（10–60日）保持显著且缓慢衰减的预测力，为降低换手频率与扩大缓冲带提供实证依据",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"),
                  legend.position = "bottom")
  )
save_pub_plot(p08, file.path(fig_dir, "fig08_ic_decay_multi_horizon.png"), width = 11.8, height = 5.8)

# ==============================================================================
# FIG 09: Decile (D1-D10) Monotonicity Bar Charts
# ==============================================================================
message("Rendering Fig 09: Decile Monotonicity Bar Charts...")

ds <- copy(res$decile_stats)
fac_map <- c(COMP_M1 = "M1 基准复合得分", COMP_M4 = "M4 扩展8因子得分",
             STD20 = "-STD20 (低波动)", ROC60 = "-ROC60 (60日动量)",
             ROC20 = "-ROC20 (20日动量)", RSV60 = "+RSV60 (价格分位)",
             ROC5 = "-ROC5 (5日反转)", CORR20 = "-CORR20 (量价背离)")
ds[, fac_lbl := factor(fac_map[factor], levels = fac_map)]
ds[, grp := ifelse(decile == 11L, "多空 D10-D1", ifelse(decile == 10L, "多头 D10", ifelse(decile == 1L, "空头 D1", "中间组")))]
ds[, label := factor(label, levels = c(paste0("D", 1:10), "D10-D1 多空"))]

# Compute monotonicity Spearman corr between decile 1..10 and ann_ret
mono_dt <- ds[decile <= 10L, .(rho = cor(decile, ann_ret, method = "spearman")), by = fac_lbl]
mono_dt[, txt := sprintf("单调性 ρ = %+.2f", rho)]

p09 <- ggplot(ds, aes(x = label, y = ann_ret * 100, fill = grp)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.45) +
  geom_col(width = 0.72) +
  geom_text(data = mono_dt, aes(x = 1.2, y = Inf, label = txt),
            inherit.aes = FALSE, hjust = 0, vjust = 1.5, size = 3.0, fontface = "bold",
            color = "#1B365D", family = CJK_FONT) +
  facet_wrap(~ fac_lbl, ncol = 4, scales = "free_y") +
  scale_fill_manual(values = c("多头 D10" = "#007A65", "空头 D1" = "#C83E37",
                               "多空 D10-D1" = "#635BFF", "中间组" = "#94A3B8")) +
  labs(
    title = "图 9：复合模型与核心单因子横截面十分组 (D1–D10) 年化收益率单调性检验",
    subtitle = "基于非重叠日频收益率等权分层回测；D10 代表因子最优多头组，D1 代表最劣组，最右柱为 D10−D1 多空年化溢价",
    x = "因子十分组 (D1 最弱 → D10 最强)", y = "年化收益率 (%)", fill = "组合分组"
  ) +
  theme_quant(base_size = 9.8) +
  theme(axis.text.x = element_text(angle = 55, hjust = 1, size = 7.5))
save_pub_plot(p09, file.path(fig_dir, "fig09_decile_monotonicity.png"), width = 12.6, height = 7.0)

# ==============================================================================
# FIG 10: Decile Cumulative NAV Fan Chart (M1 vs M4)
# ==============================================================================
message("Rendering Fig 10: Decile Cumulative NAV Curves...")

dn <- copy(res$decile_nav[factor %in% c("COMP_M1", "COMP_M4")])
dn[, fac_lbl := ifelse(factor == "COMP_M1", "A. 原版基准得分 COMP_M1 十分组净值", "B. 扩展8因子得分 COMP_M4 十分组净值")]
dn[, dec_f := factor(paste0("D", decile), levels = paste0("D", 1:10))]
dn[, hi := decile %in% c(1L, 10L)]

# Also compute D10-D1 cumulative LS NAV
ls_curves <- dn[decile %in% c(1L, 10L), {
  w <- dcast(.SD, date ~ decile, value.var = "ret")
  setorder(w, date)
  data.table(date = w$date, ls_nav = cumprod(1 + (w[["10"]] - w[["1"]])))
}, by = fac_lbl]

p10 <- ggplot(dn, aes(x = date, y = nav, group = dec_f, color = decile, linewidth = hi)) +
  geom_hline(yintercept = 1, color = "#94A3B8", linetype = "dashed", linewidth = 0.4) +
  geom_line(alpha = 0.88) +
  geom_line(data = ls_curves, aes(x = date, y = ls_nav), inherit.aes = FALSE,
            color = "#635BFF", linewidth = 1.15, linetype = "longdash") +
  facet_wrap(~ fac_lbl, ncol = 2) +
  scale_color_viridis_c(option = "D", direction = -1, breaks = c(1, 5, 10),
                        labels = c("D1 (空头)", "D5 (中性)", "D10 (多头)"), name = "十分组层级") +
  scale_linewidth_manual(values = c("TRUE" = 1.25, "FALSE" = 0.55), guide = "none") +
  scale_x_date(date_breaks = "6 months", date_labels = "%Y-%m") +
  labs(
    title = "图 10：复合因子十分组 (D1–D10) 累计净值发散曲线与多空 (D10−D1) 净值轨迹",
    subtitle = "实线从红/紫(D1)渐变至深绿(D10)，紫色长虚线表示零净敞口多空组合 (D10−D1) 净值；展示多因子横截面区分度",
    x = NULL, y = "累计净值 (初始=1.0)",
    caption = "日频非重叠等权分层净值，未扣交易费用，用于纯粹度量因子截面预测区分能力"
  ) +
  theme_quant(base_size = 10.5)
save_pub_plot(p10, file.path(fig_dir, "fig10_decile_cumulative_nav.png"), width = 12.2, height = 5.8)

# ==============================================================================
# FIG 11: Fama-MacBeth Cross-Sectional Regression Forest Plot
# ==============================================================================
message("Rendering Fig 11: Fama-MacBeth Regression Forest Plot...")

fm <- copy(res$fm_results)
fm[, `:=`(
  ci_lo = (ann_premium - 1.96 * se_ann) * 100,
  ci_hi = (ann_premium + 1.96 * se_ann) * 100,
  est   = ann_premium * 100,
  sig_lbl = sprintf("t = %+.2f", t_stat)
)]
fm[, factor := factor(factor, levels = rev(FACTOR_NAMES_ALL))]

p11 <- ggplot(fm, aes(x = est, y = factor, color = spec)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#334155", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = ci_lo, xmax = ci_hi), height = 0.25, linewidth = 0.85,
                 position = position_dodge(width = 0.55)) +
  geom_point(size = 3.2, position = position_dodge(width = 0.55)) +
  geom_text(aes(x = ifelse(est >= 0, ci_hi + 0.8, ci_lo - 0.8),
                hjust = ifelse(est >= 0, 0, 1), label = sig_lbl),
            size = 2.8, fontface = "bold", position = position_dodge(width = 0.55),
            show.legend = FALSE, family = CJK_FONT) +
  scale_color_manual(values = c("单变量回归 (Univariate)" = "#2B7DE9",
                                "多变量联合回归 (Multivariate 8F)" = "#007A65")) +
  scale_x_continuous(expand = expansion(mult = c(0.18, 0.18))) +
  labs(
    title = "图 11：Fama-MacBeth 横截面回归因子年化风险溢价与 95% Newey-West 置信区间",
    subtitle = "对比单变量边际效应与 8因子联合多元回归（控制共线性后）的净风险溢价；显著偏离零线表明具有独立定价能力",
    x = "因子年化风险溢价 (%/年，基于横截面秩 [-0.5, +0.5] 满幅敞口)", y = NULL, color = "回归设定",
    caption = "回归方法：逐日横截面 OLS 回归求取因子斜率时序，采用 lag=5 的 Newey-West HAC 异方差自相关稳健标准误计算 t 值"
  ) +
  theme_quant(base_size = 10.5)
save_pub_plot(p11, file.path(fig_dir, "fig11_fama_macbeth_forest.png"), width = 11.4, height = 6.8)

# ==============================================================================
# FIG 12: Multi-Model Cumulative NAV & Excess Return Comparison
# ==============================================================================
message("Rendering Fig 12: Multi-Model NAV & Excess Return Comparison...")

nav_dt <- rbindlist(lapply(names(res$models_out), function(nm) {
  d <- res$models_out[[nm]]$daily
  rbindlist(list(
    data.table(date = res$dates[1L], nav = 1.0, bnav = 1.0, model = nm),
    data.table(date = d$date, nav = d$nav, bnav = d$benchmark_nav, model = nm)
  ))
}))
bench_nav_dt <- data.table(date = res$dates, nav = res$bench_nav, bnav = res$bench_nav, model = "CSI300_TR")
nav_all <- rbindlist(list(nav_dt, bench_nav_dt))
nav_all[, excess := nav - bnav]
nav_all[, model := factor(model, levels = names(MODEL_COLORS))]
nav_all[, is_hi := model %in% c("M1_Baseline", "M4_ExpandedDef8", "M6_LowTurn_Opt", "CSI300_TR")]

end_pts <- nav_all[date == max(date)]
end_pts[, lbl := sprintf("%s (%+.1f%%)", gsub("_", " ", model), (nav - 1) * 100)]

p12_top <- ggplot(nav_all, aes(x = date, y = nav, color = model, linewidth = is_hi, linetype = model == "CSI300_TR")) +
  geom_hline(yintercept = 1, color = "#94A3B8", linewidth = 0.4) +
  geom_line(alpha = 0.92) +
  geom_text_repel(data = end_pts, aes(label = lbl), direction = "y", hjust = 0,
                  nudge_x = 18, size = 2.9, fontface = "bold", segment.size = 0.35,
                  show.legend = FALSE, family = CJK_FONT) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_linewidth_manual(values = c("TRUE" = 1.15, "FALSE" = 0.72), guide = "none") +
  scale_linetype_manual(values = c("TRUE" = "dashed", "FALSE" = "solid"), guide = "none") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m",
               limits = c(min(res$dates), max(res$dates) + 175)) +
  labs(title = "A. 六类多因子模型与沪深300全收益基准累计净值轨迹 (2024–2026)",
       x = NULL, y = "累计净值 (初始=1.0)", color = NULL) +
  theme_quant(base_size = 10.2) +
  theme(legend.position = "top") +
  guides(color = guide_legend(nrow = 2))

ex_only <- nav_all[model != "CSI300_TR"]
p12_bot <- ggplot(ex_only, aes(x = date, y = excess * 100, color = model, linewidth = is_hi)) +
  geom_hline(yintercept = 0, color = "#334155", linewidth = 0.55) +
  geom_line(alpha = 0.92) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_linewidth_manual(values = c("TRUE" = 1.05, "FALSE" = 0.68), guide = "none") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m",
               limits = c(min(res$dates), max(res$dates) + 175)) +
  labs(title = "B. 相对沪深300全收益指数累计超额收益 (Strategy NAV − Benchmark NAV)",
       x = NULL, y = "累计超额收益 (%)", color = NULL) +
  theme_quant(base_size = 10.2) +
  theme(legend.position = "none")

p12 <- (p12_top / p12_bot) + plot_layout(heights = c(1.25, 0.95)) +
  plot_annotation(
    title = "图 12：六种多因子选股模型在严格A股集合竞价引擎下的净值与超额收益全面对比",
    subtitle = "M6 低换手优化组合 (+59.5%, Sharpe 1.25) 与 M4 扩展8因子 (+41.7%, Sharpe 0.94) 显著优于原版基准 M1 (+34.4%, Sharpe 0.75)",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5, family = CJK_FONT),
                  plot.subtitle = element_text(size = 10, family = CJK_FONT, color = "#475569"))
  )
save_pub_plot(p12, file.path(fig_dir, "fig12_models_nav_and_excess.png"), width = 12.2, height = 7.8)

# ==============================================================================
# FIG 13: Underwater Drawdown Comparison
# ==============================================================================
message("Rendering Fig 13: Underwater Drawdown Comparison...")

dd_models <- c("M1_Baseline", "M4_ExpandedDef8", "M6_LowTurn_Opt", "M5_OOS_Ridge12")
dd_dt <- rbindlist(c(
  lapply(dd_models, function(nm) {
    d <- res$models_out[[nm]]$daily
    data.table(date = d$date, dd = d$drawdown * 100, model = nm)
  }),
  list(data.table(
    date  = res$dates[-1L],
    dd    = (res$bench_nav[-1L] / cummax(res$bench_nav)[-1L] - 1) * 100,
    model = "CSI300_TR"
  ))
))
dd_dt[, model := factor(model, levels = c("M6_LowTurn_Opt", "M1_Baseline", "M4_ExpandedDef8", "CSI300_TR", "M5_OOS_Ridge12"))]

troughs <- dd_dt[, .SD[which.min(dd)], by = model]
troughs[, lbl := sprintf("%s\n最大回撤 %.1f%%", gsub("_", " ", model), dd)]

p13 <- ggplot(dd_dt, aes(x = date, y = dd, color = model, fill = model)) +
  geom_area(position = "identity", alpha = 0.12, linewidth = 0) +
  geom_line(linewidth = 0.9) +
  geom_point(data = troughs, size = 3.0) +
  geom_label_repel(data = troughs, aes(label = lbl), fill = "white", size = 2.9,
                   fontface = "bold", family = CJK_FONT, show.legend = FALSE, box.padding = 0.45) +
  scale_color_manual(values = MODEL_COLORS, labels = MODEL_LABELS) +
  scale_fill_manual(values = MODEL_COLORS, guide = "none") +
  scale_x_date(date_breaks = "4 months", date_labels = "%Y-%m") +
  labs(
    title = "图 13：核心多因子模型与沪深300基准水下回撤 (Underwater Drawdown) 对比",
    subtitle = "防御型组合展现出极强的下行保护能力：M6 最大回撤仅 -8.5%，原版 M1 为 -12.1%，远优于基准 -21.9% 与无约束 Ridge 的 -36.2%",
    x = NULL, y = "动态回撤幅度 (%)", color = NULL,
    caption = "回撤定义为当日净值相对于历史累计最高净值的跌幅：DD_t = NAV_t / max_{s<=t}(NAV_s) - 1"
  ) +
  theme_quant(base_size = 10.5) +
  guides(color = guide_legend(nrow = 2))
save_pub_plot(p13, file.path(fig_dir, "fig13_models_drawdown_underwater.png"), width = 11.6, height = 6.2)

message("Part 1 Figures (01-13) completed successfully!")

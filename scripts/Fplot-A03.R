# =============================================================================
# Fplot-A03: 堆积柱形图 v0.4
#
# 基于 Fplot-A03-堆积柱形图_v0.3
# 参考 run_all_r-Fv1.4 【196】带误差线的柱状堆积图
#
# v0.4 变更 (vs v0.3):
#   1. 修复误差棒位置 — err_hi = seg_ymax + y_err, err_lo = seg_ymax - y_err
#      v0.3 的 err_lo/err_hi = cum_mean ± y_err, 中心在累积均值而非段顶, 导致 P2/P3 位置偏移
#      v0.4 改为: 误差棒以 seg_ymax (段顶部) 为中心, 向上/下各延伸 y_err
#   2. 增加散点 — 参考 A01 标准, 灰色空心圆 (shape=1), 水平抖动
#      散点 y 位置 = 该点所属堆积层的原始值 + 其下方各层的均值 (即堆积位置)
#
# 规格参数:
#   柱体: 堆积 (手动 geom_rect), 统一蓝色系深浅渐变, 1/2pt黑色边框
#   误差棒: 每层段顶部位置显示, 1/4pt, 宽度=柱体宽度一半
#   散点: 灰色空心圆 (shape=1), 水平抖动, 叠加在柱体上
#   辅助线: 相同堆积层跨组灰色1/2虚线
#   图例: 无边框 (theme_F v1.1: legend.key color=NA), 显示"X组·堆积层"
#   Y轴: 从0开始 (expand=0底部), 上限不小于数据最大值的120%
#   X轴: 对齐纵坐标0 (scale_y_continuous expand底部=0 + coord_cartesian)
#   对照组优先排序: con/control/CK/WT/wildtype 等自动排最左
#
# 数据格式 (宽格式):
#   支持直接输入宽格式 CSV (行=重复, 列=分组×堆积分量)
#   第1行为外分组名 (合并单元格, 需前向填充)
#   第2行为堆积分量名 (如 P1, P2, P3)
#   也支持长格式 data.frame, 需指定 x_col, y_col, stack_col
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/stat_utils.R")
#   source("scripts/Fplot-A03.R")
#
#   # 长格式:
#   plot_stacked_barplot(data = df_long, x_col = "group",
#                        y_col = "value", stack_col = "component")
#
#   # 宽格式CSV:
#   plot_stacked_barplot(csv_file = "datasample-stacking.csv")
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(ggsignif)
  library(car)
  library(rstatix)
  if (requireNamespace("multcompView", quietly = TRUE)) library(multcompView)
  if (requireNamespace("FSA", quietly = TRUE)) library(FSA)
})

# ---- 常量: 默认图尺寸 7.8×6.6 cm ----
DEFAULT_WIDTH_CM  <- 7.8
DEFAULT_HEIGHT_CM <- 6.6
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54   # ≈ 3.07 inch
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54   # ≈ 2.60 inch

# ---- 常量: Y轴上限保底比例 ----
Y_UPPER_FLOOR_RATIO <- 1.2

# ---- 常量: 对照组关键词 ----
CONTROL_KEYWORDS <- c("con", "control", "ck", "wt", "wildtype", "wild type", "wild-type")

# ---- 辅助函数: 对照组优先排序 ----
sort_control_first <- function(levels_vec) {
  if (length(levels_vec) <= 1) return(levels_vec)
  is_control <- tolower(levels_vec) %in% CONTROL_KEYWORDS
  controls   <- levels_vec[is_control]
  others     <- levels_vec[!is_control]
  c(controls, others)
}

# ---- 辅助函数: 为X轴分组×堆积分量生成统一蓝色系配色 ----
# 所有X组均使用蓝色系 (CR_COLORS), 堆积分量→浅→深渐变
generate_stack_colors <- function(x_groups, stack_items) {
  n_x     <- length(x_groups)
  n_stack <- length(stack_items)

  # 在 CR_COLORS 内等间距取 n_stack 个深浅 (浅→深)
  idx <- round(seq(1, length(CR_COLORS), length.out = n_stack))
  shade_vec <- CR_COLORS[idx]

  # 所有X组使用相同的蓝色系深浅
  color_vec <- character(0)
  for (i in seq_along(x_groups)) {
    for (j in seq_along(stack_items)) {
      key <- paste(x_groups[i], stack_items[j], sep = "_")
      color_vec[key] <- shade_vec[j]
    }
  }
  return(color_vec)
}

# ---- 辅助函数: 读取宽格式CSV并转为长格式 ----
read_wide_csv <- function(csv_path) {
  raw <- read.csv(csv_path, header = FALSE, stringsAsFactors = FALSE, check.names = FALSE)

  # 第1行 = 外分组名 (合并单元格, 有空值)
  # 第2行 = 堆积分量名
  group_row  <- raw[1, ]
  comp_row   <- raw[2, ]

  # 前向填充第1行的空值
  for (j in seq_along(group_row)) {
    if (is.na(group_row[j]) || group_row[j] == "") {
      if (j > 1) group_row[j] <- group_row[j - 1]
    }
  }

  # 数据行 (从第3行开始)
  data_rows <- raw[3:nrow(raw), , drop = FALSE]

  # 构建长格式
  long_list <- list()
  for (j in seq_len(ncol(data_rows))) {
    x_grp  <- trimws(as.character(group_row[j]))
    stk    <- trimws(as.character(comp_row[j]))
    vals   <- as.numeric(data_rows[[j]])
    long_list[[j]] <- data.frame(
      group     = rep(x_grp, length(vals)),
      component = rep(stk,  length(vals)),
      value     = vals,
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, long_list)
}


plot_stacked_barplot <- function(
    data              = NULL,
    csv_file          = NULL,
    x_col             = NULL,
    y_col             = NULL,
    stack_col         = NULL,
    # ---- 柱体样式 ----
    bar_width         = 0.6,        # 柱体宽度
    bar_color         = "black",    # 柱体边框色
    bar_linewidth     = 0.5,        # 柱体边框粗细 (1/2pt)
    # ---- 堆积分层颜色 ----
    stack_colors      = NULL,       # 手动指定颜色向量 (命名), 默认自动按蓝色系分配
    # ---- 误差棒样式 ----
    add_errorbar      = TRUE,       # 是否添加误差棒
    errorbar_type     = "se",       # "se" | "sd" | "ci95"
    errorbar_linewidth = 0.25,      # 误差棒线粗 1/4pt
    errorbar_cap_width = 0.3,       # 误差帽宽度 (相对于柱体)
    # ---- 散点样式 (参考A01) ----
    add_points        = TRUE,       # 是否叠加散点
    point_shape       = 1,          # 空心圆
    point_size        = 1,
    point_color       = "#999999",  # 统一灰色
    point_linewidth   = 0.25,       # 散点边框 1/4pt
    point_jitter      = 0.1,        # 散点水平抖动宽度
    # ---- 辅助线样式 ----
    add_connector     = TRUE,       # 是否添加跨组同层灰色虚线辅助线
    connector_linetype = "dashed",  # 辅助线线型
    connector_color   = "grey50",   # 辅助线颜色
    connector_linewidth = 0.5,      # 辅助线线粗 (1/2pt)
    # ---- 坐标轴 ----
    x_label           = NULL,
    y_label           = NULL,
    ylim              = NULL,
    y_upper_floor     = Y_UPPER_FLOOR_RATIO,
    x_group_order     = NULL,       # 外分组 (X轴) 顺序
    stack_order       = NULL,       # 堆积分层顺序 (从下到上)
    # ---- 数值标注 ----
    show_value        = FALSE,      # 在堆积段内显示均值
    value_digits      = 2,
    value_size        = 5,
    # ---- 输出 ----
    width             = DEFAULT_WIDTH_IN,
    height            = DEFAULT_HEIGHT_IN,
    dpi               = OUTPUT_DPI,
    output_name       = "stacked_barplot",
    output_dir        = NULL,
    output_stat_table = TRUE,
    # ---- 其他 ----
    title             = NULL,
    show_n            = FALSE,
    legend_title      = NULL,
    ...
) {

  # ===========================================================================
  # 0. 路径与输出目录
  # ===========================================================================
  root_dir <- tryCatch({
    if (exists("FPLOT_ROOT", envir = .GlobalEnv)) {
      get("FPLOT_ROOT", envir = .GlobalEnv)
    } else {
      src <- sys.frame(1)$ofile
      if (!is.null(src)) dirname(dirname(src))
      else {
        cwd <- normalizePath(".")
        if (file.exists(file.path(cwd, "config", "global_settings.R"))) cwd
        else getwd()
      }
    }
  }, error = function(e) getwd())

  if (is.null(output_dir)) {
    timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    output_dir <- file.path(root_dir, "output", paste0("stacked_barplot_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # ===========================================================================
  # 1. 数据准备
  # ===========================================================================
  if (!is.null(csv_file)) {
    df_long <- read_wide_csv(csv_file)
    x_col      <- "group"
    y_col      <- "value"
    stack_col  <- "component"
    data <- df_long
  }

  if (is.null(data)) stop("必须提供 data 或 csv_file")
  if (is.null(x_col)) stop("必须指定 x_col (外分组列)")
  if (is.null(y_col)) stop("必须指定 y_col (数值列)")
  if (is.null(stack_col)) stop("必须指定 stack_col (堆积分层列)")

  # 数据校验
  if (!is.data.frame(data)) stop("data 必须为数据框")
  if (!x_col %in% names(data)) stop(paste("列", x_col, "不存在"))
  if (!y_col %in% names(data)) stop(paste("列", y_col, "不存在"))
  if (!stack_col %in% names(data)) stop(paste("列", stack_col, "不存在"))

  data[[x_col]]     <- as.factor(data[[x_col]])
  data[[y_col]]     <- as.numeric(data[[y_col]])
  data[[stack_col]] <- as.factor(data[[stack_col]])

  # 去除 NA
  data <- data[!is.na(data[[y_col]]) & !is.na(data[[x_col]]) & !is.na(data[[stack_col]]), ]

  # 外分组 (X轴) 顺序: 对照组优先
  if (!is.null(x_group_order)) {
    data[[x_col]] <- factor(data[[x_col]], levels = x_group_order)
  } else {
    auto_x_order <- sort(unique(as.character(data[[x_col]])))
    data[[x_col]] <- factor(data[[x_col]], levels = sort_control_first(auto_x_order))
  }

  # 堆积分层顺序 (从下到上)
  stack_levels <- if (!is.null(stack_order)) {
    stack_order
  } else {
    sort(unique(as.character(data[[stack_col]])))
  }
  data[[stack_col]] <- factor(data[[stack_col]], levels = stack_levels)

  x_groups    <- levels(data[[x_col]])
  stack_items <- levels(data[[stack_col]])
  n_x         <- length(x_groups)
  n_stack     <- length(stack_items)

  # 轴标签
  if (is.null(x_label))      x_label <- x_col
  if (is.null(y_label))      y_label <- y_col
  if (is.null(legend_title)) legend_title <- stack_col

  # ===========================================================================
  # 2. 堆积分层颜色: 统一蓝色系, 堆积分量→深浅渐变
  # ===========================================================================
  if (is.null(stack_colors)) {
    stack_colors <- generate_stack_colors(x_groups, stack_items)
  }

  # 创建组合列: x_group + stack_component (用于 fill 映射)
  data$x_stack <- paste(data[[x_col]], data[[stack_col]], sep = "_")
  data$x_stack <- factor(data$x_stack,
                          levels = as.vector(outer(x_groups, stack_items, paste, sep = "_")))

  # ===========================================================================
  # 3. 汇总统计 (按 x_col × stack_col 计算均值+误差)
  # ===========================================================================
  summary_df <- data %>%
    group_by(!!sym(x_col), !!sym(stack_col)) %>%
    summarise(
      y_mean  = mean(!!sym(y_col), na.rm = TRUE),
      y_sd    = sd(!!sym(y_col), na.rm = TRUE),
      y_se    = sd(!!sym(y_col), na.rm = TRUE) / sqrt(n()),
      y_n     = n(),
      .groups = "drop"
    )

  # 95% CI
  summary_df$y_ci95 <- qt(0.975, df = summary_df$y_n - 1) * summary_df$y_se

  # 选择误差棒
  summary_df$y_err <- switch(errorbar_type,
    "se"   = summary_df$y_se,
    "sd"   = summary_df$y_sd,
    "ci95" = summary_df$y_ci95,
    summary_df$y_se
  )

  # 确保 factor 水平完整
  summary_df[[x_col]]     <- factor(summary_df[[x_col]], levels = x_groups)
  summary_df[[stack_col]] <- factor(summary_df[[stack_col]], levels = stack_items)

  # ===========================================================================
  # 4. 计算堆积累积位置 (每层从下往上累加)
  #    v0.4 修正: 误差棒以 seg_ymax (段顶) 为中心, 而非 cum_mean
  # ===========================================================================
  cum_df <- summary_df %>%
    group_by(!!sym(x_col)) %>%
    arrange(!!sym(stack_col)) %>%     # 按 stack_col 顺序从下到上
    mutate(
      seg_ymin  = cumsum(y_mean) - y_mean,   # 每段底部
      seg_ymax  = cumsum(y_mean),             # 每段顶部
      cum_mean  = cumsum(y_mean),             # 累积顶端 (= seg_ymax)
      y_center  = seg_ymin + y_mean / 2,     # 段中心
      # v0.4 修正: 误差棒以段顶为中心
      err_hi    = seg_ymax + y_err,           # 误差棒上端 = 段顶 + 误差
      err_lo    = seg_ymax - y_err            # 误差棒下端 = 段顶 - 误差
    ) %>%
    ungroup()

  # 总累积均值 (每个 x 组的最大值)
  total_max_df <- cum_df %>%
    group_by(!!sym(x_col)) %>% 
    summarise(total_mean = max(cum_mean), .groups = "drop")

  # 为累积数据添加 x_stack 组合键
  cum_df$x_stack <- paste(cum_df[[x_col]], cum_df[[stack_col]], sep = "_")
  cum_df$x_stack <- factor(cum_df$x_stack,
                            levels = as.vector(outer(x_groups, stack_items, paste, sep = "_")))

  # 汇总数据也添加 x_stack 和段位置
  summary_df$x_stack <- paste(summary_df[[x_col]], summary_df[[stack_col]], sep = "_")
  summary_df$x_stack <- factor(summary_df$x_stack,
                                levels = as.vector(outer(x_groups, stack_items, paste, sep = "_")))
  summary_df$seg_ymin <- cum_df$seg_ymin
  summary_df$seg_ymax <- cum_df$seg_ymax

  # ===========================================================================
  # 5. 计算散点堆积位置
  #    每个原始数据点的 y 位置 = 该点原始值 + 其下方各层的均值
  # ===========================================================================
  if (add_points) {
    # 构建每层下方的累积基线 (即该层 seg_ymin)
    baseline_df <- cum_df %>%
      select(!!sym(x_col), !!sym(stack_col), seg_ymin) %>%
      rename(stack_baseline = seg_ymin)

    # 合并基线到原始数据
    data_with_baseline <- data %>%
      left_join(baseline_df, by = setNames(c(x_col, stack_col), c(x_col, stack_col)))

    # 散点 y 位置 = 基线 + 原始值
    data_with_baseline$point_y <- data_with_baseline$stack_baseline + data_with_baseline[[y_col]]
    data_with_baseline$x_num   <- as.numeric(data_with_baseline[[x_col]])
  }

  # ===========================================================================
  # 6. 绘制堆积柱形图 (手动堆积, position="identity")
  # ===========================================================================
  p <- ggplot()

  # 堆积柱体: geom_rect 完全手动控制位置
  rect_df <- cum_df
  rect_df$x_num <- as.numeric(rect_df[[x_col]])

  p <- p + geom_rect(
    data    = rect_df,
    aes(xmin = x_num - bar_width / 2,
        xmax = x_num + bar_width / 2,
        ymin = seg_ymin,
        ymax = seg_ymax,
        fill = x_stack),
    color    = bar_color,
    linewidth = bar_linewidth,
    show.legend = TRUE
  )

  # scale_fill_manual
  all_x_stack_keys <- as.vector(outer(x_groups, stack_items, paste, sep = "_"))
  legend_labels <- as.vector(outer(x_groups, stack_items, paste, sep = "\u00b7"))  # 中点·分隔
  p <- p + scale_fill_manual(
    values = stack_colors,
    breaks = all_x_stack_keys,
    labels = setNames(legend_labels, all_x_stack_keys)
  )

  # ===========================================================================
  # 7. 误差棒 (每层段顶部位置, 手动对齐)
  #    v0.4: err_hi = seg_ymax + y_err, err_lo = seg_ymax - y_err
  # ===========================================================================
  if (add_errorbar) {
    err_df <- cum_df
    err_df$x_num <- as.numeric(err_df[[x_col]])

    p <- p + geom_errorbar(
      data     = err_df,
      aes(x = x_num, ymin = err_lo, ymax = err_hi),
      width    = bar_width * errorbar_cap_width,
      linewidth = errorbar_linewidth,
      color    = "black",
      show.legend = FALSE,
      inherit.aes = FALSE
    )
  }

  # ===========================================================================
  # 8. 散点 (参考A01标准: 灰色空心圆, 水平抖动)
  # ===========================================================================
  if (add_points) {
    p <- p + geom_jitter(
      data        = data_with_baseline,
      aes(x = x_num, y = point_y),
      shape       = point_shape,
      color       = point_color,
      size        = point_size,
      stroke      = point_linewidth,
      width       = point_jitter,
      height      = 0,
      alpha       = 0.7,
      show.legend = FALSE,
      inherit.aes = FALSE
    )
  }

  # ===========================================================================
  # 9. 灰色虚线辅助线 (相同堆积层, 跨X组连接)
  # ===========================================================================
  if (add_connector && n_x >= 2) {
    connector_data <- cum_df
    connector_data$x_num <- as.numeric(connector_data[[x_col]])

    for (stk in stack_items) {
      sub_df <- connector_data[connector_data[[stack_col]] == stk, ]
      if (nrow(sub_df) >= 2) {
        p <- p + geom_line(
          data    = sub_df,
          aes(x = x_num, y = cum_mean),
          linetype = connector_linetype,
          color    = connector_color,
          linewidth = connector_linewidth,
          show.legend = FALSE,
          inherit.aes = FALSE
        )
      }
    }
  }

  # ===========================================================================
  # 10. X轴: 连续轴 + 离散标签
  # ===========================================================================
  if (show_n) {
    n_labels <- summary_df %>%
      group_by(!!sym(x_col)) %>%
      summarise(n = sum(y_n), .groups = "drop")
    x_labels <- paste0(x_groups, "\nn=", n_labels$n[match(x_groups, n_labels[[x_col]])])
  } else {
    x_labels <- x_groups
  }
  p <- p + scale_x_continuous(
    breaks = seq_along(x_groups),
    labels = x_labels,
    expand = expansion(mult = c(0.15, 0.15))
  )

  # ===========================================================================
  # 11. Y轴范围: 强制从0开始
  # ===========================================================================
  data_y_max <- max(data[[y_col]], na.rm = TRUE)
  stack_max <- max(total_max_df$total_mean, na.rm = TRUE)
  y_upper_floor_val <- max(data_y_max, stack_max) * y_upper_floor

  if (!is.null(ylim)) {
    if (ylim[2] < y_upper_floor_val) {
      warning(sprintf(
        "ylim[2]=%.2f 小于数据最大值×%.0f%%=%.2f, 已自动调整上限",
        ylim[2], y_upper_floor * 100, y_upper_floor_val
      ))
      ylim[2] <- y_upper_floor_val
    }
    if (ylim[1] > 0) ylim[1] <- 0
    p <- p + scale_y_continuous(expand = expansion(mult = c(0, 0.05)),
                                oob = scales::oob_keep) +
            coord_cartesian(ylim = ylim)
  } else {
    p <- p + scale_y_continuous(expand = expansion(mult = c(0, 0.05)),
                                oob = scales::oob_keep) +
            coord_cartesian(ylim = c(0, y_upper_floor_val))
  }

  # ===========================================================================
  # 12. 数值标注 (各层段内显示均值)
  # ===========================================================================
  if (show_value) {
    label_df <- cum_df
    label_df$x_num <- as.numeric(label_df[[x_col]])
    label_df$val_label <- sprintf(paste0("%.", value_digits, "f"), label_df$y_mean)

    p <- p + geom_text(
      data     = label_df,
      aes(x = x_num, y = y_center, label = val_label),
      size     = value_size / .pt,
      color    = "black",
      family   = "Arial",
      show.legend = FALSE,
      inherit.aes = FALSE
    )
  }

  # ===========================================================================
  # 13. 主题与标签
  # ===========================================================================
  p <- p + theme_F() +
    labs(x = x_label, y = y_label, title = title, fill = legend_title)

  # ===========================================================================
  # 14. 输出
  # ===========================================================================
  save_plot_F(p, output_name, output_dir, width = width, height = height, dpi = dpi)

  # 汇总表 (均值±误差)
  summary_out <- cum_df %>%
    select(!!sym(x_col), !!sym(stack_col), y_mean, y_se, y_sd, y_n, cum_mean, seg_ymin, seg_ymax) %>%
    mutate(
      mean_str = sprintf(paste0("%.", 3, "f"), y_mean),
      se_str   = sprintf(paste0("%.", 4, "f"), y_se)
    )
  write.table(summary_out, file.path(output_dir, paste0(output_name, "_summary.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_summary.tsv"), "\n")

  # 总计表 (每组堆积总和)
  write.table(total_max_df, file.path(output_dir, paste0(output_name, "_total.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_total.tsv"), "\n")

  # 原始数据
  write.table(data, file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  # 诊断信息
  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[X轴分组] %s (%d 组): %s\n", x_col, n_x, paste(x_groups, collapse=", ")))
  cat(sprintf("[堆积分层] %s (%d 层): %s\n", stack_col, n_stack, paste(stack_items, collapse=", ")))
  cat(sprintf("[误差棒] %s (每层段顶部位置, v0.4修正)\n", toupper(errorbar_type)))
  cat(sprintf("[散点] %s (shape=%d, color=%s, jitter=%.2f)\n",
              if(add_points) "ON" else "OFF", point_shape, point_color, point_jitter))
  cat(sprintf("[柱体边框] %.2f pt (1/2pt)\n", bar_linewidth))
  cat(sprintf("[辅助线] %s, %s, %.1fpt\n",
              if(add_connector) "ON" else "OFF", connector_color, connector_linewidth))
  cat(sprintf("[Y轴上限] stack_max=%.2f, 保底=%.2f (×%.1f)\n",
              stack_max, y_upper_floor_val, y_upper_floor))
  cat("[配色方案] 统一蓝色系 (CR_COLORS), 堆积分量→深浅渐变:\n")
  for (grp in x_groups) {
    cat(sprintf("  %s: %s\n", grp,
                paste(stack_colors[paste(grp, stack_items, sep = "_")], collapse = ", ")))
  }
  cat("Fplot-A03 堆积柱形图 v0.4 完成 ✓\n")

  invisible(p)
}

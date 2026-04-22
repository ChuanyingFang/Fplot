# =============================================================================
# Fplot-C01: 简单折线图 v0.3
#
# 基于 Fplot-B01-简单箱线图_v0.5 架构
#
# 规格参数:
#   折线: 均值连线 + 误差棒 (SE/SD/CI), 1/2pt 线宽
#   数据点: 均值点 (圆形, 按分组着色或黑色)
#   散点: 统一灰色 (#999999), 空心圆 (shape=1)
#   显著性标注: 智能选择模式 (2-3组→bracket, ≥4组→CLD)
#   默认图宽: 7.8cm (3.07 inch)
#   默认图高: 6.6cm (2.60 inch)
#   Y轴上限: 不小于数据最大值的120%
#
# v0.3 变更 (vs v0.2):
#   1. 折线线宽 1pt → 1/2pt (0.5pt)
#
# v0.2 变更 (vs v0.1):
#   1. 默认图宽统一为 7.8cm (之前用 OUTPUT_WIDTH = 8 inch = 20.32cm)
#
# 适用场景:
#   - 时间序列 (X轴为有序因子, 如天/周/处理梯度)
#   - 多组趋势比较
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/stat_utils.R")
#   source("scripts/Fplot-C01.R")
#   plot_simple_lineplot(data = df, x_col = "time", y_col = "value", ...)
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
Y_UPPER_FLOOR_RATIO <- 1.2  # ylim_max >= data_max × 120%

plot_simple_lineplot <- function(
    data,
    x_col,
    y_col,
    # ---- 折线样式 ----
    line_color      = "black",    # 折线颜色
    line_linewidth  = 0.5,         # 折线粗细 (1/2pt)
    line_linetype   = "solid",    # 折线类型
    # ---- 均值点样式 ----
    point_shape     = 16,         # 实心圆 (均值点)
    point_size      = 2,          # 均值点大小
    point_color     = "black",    # 均值点颜色
    point_fill      = "black",    # 均值点填充
    # ---- 误差棒样式 ----
    errorbar_type   = "se",       # "se" | "sd" | "ci95"
    errorbar_linewidth = 0.25,    # 误差棒线粗 1/4pt
    errorbar_cap_width = 0.05,    # 误差帽宽度 (数值, 非比例)
    # ---- 原始散点 ----
    add_raw_points  = TRUE,       # 是否叠加原始数据散点
    raw_point_shape = 1,          # 空心圆
    raw_point_size  = 1,
    raw_point_color = "#999999",  # 统一灰色
    raw_point_linewidth = 0.25,
    raw_point_jitter = 0.05,      # 散点水平抖动宽度
    # ---- 分组折线 (当有第二分组时) ----
    group_col       = NULL,       # 第二分组列名 (如品种/处理)
    group_colors    = NULL,       # 手动指定颜色向量 (命名)
    group_linetypes = NULL,       # 手动指定线型向量 (命名)
    # ---- 统计 ----
    add_stats       = TRUE,
    stat_method     = "auto",
    comparisons     = "auto",
    ref_group       = NULL,
    paired          = FALSE,
    p_adjust        = P_ADJUST_METHOD,
    stat_label      = "asterisk",
    stat_style      = "auto",     # "auto" | "bracket" | "cld" | "none"
    stat_textsize   = 8,
    stat_linewidth  = 0.25,
    stat_tip_len    = 0.01,
    stat_step_increase = 0.06,
    # ---- CLD 标注样式 ----
    cld_vjust       = -0.5,
    cld_fontface    = "italic",
    # ---- 总体检验 p 值标注 ----
    show_overall_p  = TRUE,
    # ---- 坐标轴 ----
    x_label         = NULL,
    y_label         = NULL,
    ylim            = NULL,
    y_upper_floor   = Y_UPPER_FLOOR_RATIO,
    group_order     = NULL,       # X轴分组顺序
    # ---- 数值标注 ----
    show_value      = FALSE,
    value_digits    = 2,
    value_size      = 6,
    # ---- 输出 ----
    width           = DEFAULT_WIDTH_IN,
    height          = DEFAULT_HEIGHT_IN,
    dpi             = OUTPUT_DPI,
    output_name     = "simple_lineplot",
    output_dir      = NULL,
    output_stat_table = TRUE,
    output_assumption_log = TRUE,
    # ---- 其他 ----
    title           = NULL,
    show_n          = FALSE,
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
    output_dir <- file.path(root_dir, "output", paste0("lineplot_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # ===========================================================================
  # 1. 数据校验
  # ===========================================================================
  if (!is.data.frame(data)) stop("data 必须为数据框")
  if (!x_col %in% names(data)) stop(paste("列", x_col, "不存在"))
  if (!y_col %in% names(data)) stop(paste("列", y_col, "不存在"))

  data[[x_col]] <- as.factor(data[[x_col]])
  data[[y_col]] <- as.numeric(data[[y_col]])
  data <- data[!is.na(data[[y_col]]) & !is.na(data[[x_col]]), ]

  if (!is.null(group_order)) {
    data[[x_col]] <- factor(data[[x_col]], levels = group_order)
  } else {
    data[[x_col]] <- factor(data[[x_col]], levels = sort(unique(data[[x_col]])))
  }

  x_groups <- levels(data[[x_col]])
  n_x_groups <- length(x_groups)
  if (n_x_groups < 2) warning("X分组数 < 2，折线图可能无意义")
  if (is.null(x_label)) x_label <- x_col
  if (is.null(y_label)) y_label <- y_col

  # 是否有多分组折线
  has_group_col <- !is.null(group_col) && group_col %in% names(data)
  if (has_group_col) {
    data[[group_col]] <- as.factor(data[[group_col]])
    line_groups <- levels(data[[group_col]])
    n_line_groups <- length(line_groups)
  } else {
    line_groups <- NULL
    n_line_groups <- 1
  }

  # ===========================================================================
  # 2. 分组颜色
  # ===========================================================================
  if (has_group_col) {
    if (is.null(group_colors)) group_colors <- assign_group_colors(line_groups)
    if (is.null(names(group_colors))) names(group_colors) <- line_groups
    if (is.null(group_linetypes)) {
      group_linetypes <- setNames(rep("solid", n_line_groups), line_groups)
      if (n_line_groups >= 2) group_linetypes[2] <- "dashed"
      if (n_line_groups >= 3) group_linetypes[3] <- "dotted"
    }
  }

  # ===========================================================================
  # 3. 汇总统计 (均值 + 误差棒)
  # ===========================================================================
  if (has_group_col) {
    summary_df <- data %>%
      group_by(!!sym(x_col), !!sym(group_col)) %>%
      summarise(
        y_mean = mean(!!sym(y_col), na.rm = TRUE),
        y_sd   = sd(!!sym(y_col), na.rm = TRUE),
        y_se   = sd(!!sym(y_col), na.rm = TRUE) / sqrt(n()),
        y_n    = n(),
        .groups = "drop"
      )
    summary_df$y_ci95 <- qt(0.975, df = summary_df$y_n - 1) * summary_df$y_se
    summary_df$y_err <- switch(errorbar_type,
      "se" = summary_df$y_se, "sd" = summary_df$y_sd,
      "ci95" = summary_df$y_ci95, summary_df$y_se)
    summary_df[[x_col]] <- factor(summary_df[[x_col]], levels = x_groups)
  } else {
    summary_df <- data %>%
      group_by(!!sym(x_col)) %>%
      summarise(
        y_mean = mean(!!sym(y_col), na.rm = TRUE),
        y_sd   = sd(!!sym(y_col), na.rm = TRUE),
        y_se   = sd(!!sym(y_col), na.rm = TRUE) / sqrt(n()),
        y_n    = n(),
        .groups = "drop"
      )
    summary_df$y_ci95 <- qt(0.975, df = summary_df$y_n - 1) * summary_df$y_se
    summary_df$y_err <- switch(errorbar_type,
      "se" = summary_df$y_se, "sd" = summary_df$y_sd,
      "ci95" = summary_df$y_ci95, summary_df$y_se)
    summary_df[[x_col]] <- factor(summary_df[[x_col]], levels = x_groups)
  }

  # ===========================================================================
  # 4. 绘制折线图
  # ===========================================================================
  if (has_group_col) {
    # 多分组折线
    p <- ggplot(summary_df, aes(x = !!sym(x_col), y = y_mean,
                                 group = !!sym(group_col),
                                 color = !!sym(group_col),
                                 linetype = !!sym(group_col)))

    p <- p + geom_line(linewidth = line_linewidth) +
      scale_color_manual(values = group_colors) +
      scale_linetype_manual(values = group_linetypes)

    p <- p + geom_point(
      aes(fill = !!sym(group_col)),
      shape  = point_shape,
      size   = point_size,
      color  = NA,
      stroke = 0
    ) + scale_fill_manual(values = group_colors, guide = "none")

    p <- p + geom_errorbar(
      aes(ymin = y_mean - y_err, ymax = y_mean + y_err),
      width     = errorbar_cap_width,
      linewidth = errorbar_linewidth
    )

  } else {
    # 单线
    p <- ggplot(summary_df, aes(x = !!sym(x_col), y = y_mean, group = 1))

    p <- p + geom_line(
      color     = line_color,
      linewidth = line_linewidth,
      linetype  = line_linetype
    )

    p <- p + geom_point(
      shape  = point_shape,
      size   = point_size,
      color  = point_color,
      fill   = point_fill
    )

    p <- p + geom_errorbar(
      aes(ymin = y_mean - y_err, ymax = y_mean + y_err),
      width     = errorbar_cap_width,
      linewidth = errorbar_linewidth,
      color     = line_color
    )
  }

  # X轴标签
  p <- p + scale_x_discrete(labels = if (show_n) {
    paste0(x_groups, "\nn=", summary_df$y_n[match(x_groups, summary_df[[x_col]])])
  } else { x_groups })

  # ===========================================================================
  # 5. 叠加原始数据散点
  # ===========================================================================
  if (add_raw_points) {
    p <- p + geom_jitter(
      data        = data,
      aes(x = !!sym(x_col), y = !!sym(y_col)),
      shape       = raw_point_shape,
      color       = raw_point_color,
      size        = raw_point_size,
      stroke      = raw_point_linewidth,
      width       = raw_point_jitter,
      height      = 0,
      alpha       = 0.5,
      show.legend = FALSE,
      inherit.aes = FALSE
    )
  }

  # ===========================================================================
  # 6. 数值标注
  # ===========================================================================
  if (show_value) {
    summary_df$value_label <- sprintf(paste0("%.", value_digits, "f"), summary_df$y_mean)
    p <- p + geom_text(
      data  = summary_df,
      aes(x = !!sym(x_col), y = y_mean + y_err, label = value_label),
      vjust = -0.8,
      size  = value_size / .pt,
      color = "black",
      family = "Arial",
      inherit.aes = FALSE
    )
  }

  # ===========================================================================
  # 7. 统计标注 (单线模式下)
  # ===========================================================================
  stat_result_full <- NULL
  chosen_style <- "none"

  if (add_stats && n_x_groups >= 2 && !has_group_col) {
    stat_result_full <- auto_stat_test(
      data, y_col, x_col,
      paired = paired,
      comparisons = comparisons,
      ref_group = ref_group,
      p_adjust = p_adjust
    )

    if (stat_style == "auto") {
      chosen_style <- if (n_x_groups <= 3) "bracket" else "cld"
    } else {
      chosen_style <- stat_style
    }

    if (chosen_style == "bracket") {
      comp_list <- build_comparisons(stat_result_full, x_groups, comparisons, ref_group)
      if (length(comp_list$pair_list) > 0) {
        p <- p + ggsignif::geom_signif(
          comparisons   = comp_list$pair_list,
          annotations   = comp_list$labels,
          tip_length    = stat_tip_len,
          step_increase = stat_step_increase,
          textsize      = stat_textsize,
          size          = stat_linewidth,
          color         = "black",
          vjust         = 0.3
        )
      }
    }

    if (chosen_style == "cld") {
      cld_result <- generate_cld(stat_result_full, x_groups, p_adjust)
      if (!is.null(cld_result)) {
        cld_df <- data.frame(
          group  = x_groups,
          letter = cld_result[x_groups],
          stringsAsFactors = FALSE
        )
        names(cld_df)[1] <- x_col
        cld_df[[x_col]] <- factor(cld_df[[x_col]], levels = x_groups)
        cld_df$y_pos <- summary_df$y_mean[match(x_groups, summary_df[[x_col]])] +
                        summary_df$y_err[match(x_groups, summary_df[[x_col]])]

        p <- p + geom_text(
          data     = cld_df,
          aes(x = !!sym(x_col), y = y_pos, label = letter),
          vjust    = cld_vjust,
          size     = stat_textsize / .pt,
          fontface = cld_fontface,
          color    = "black",
          show.legend = FALSE,
          inherit.aes = FALSE
        )
      }
    }

    if (show_overall_p && chosen_style == "cld" && !is.null(stat_result_full)) {
      overall_row <- stat_result_full$stat_results[
        stat_result_full$stat_results$group1 == "All", ]
      if (nrow(overall_row) > 0) {
        overall_p <- overall_row$p_value[1]
        p_text <- format_p_label(overall_p, style = "numeric")
        p_label <- paste0(stat_result_full$stat_results$test[1], ", P ", p_text)
        p <- p + annotate(
          "text", x = n_x_groups, y = Inf,
          label = p_label, hjust = 1, vjust = 2,
          size = stat_textsize / .pt, fontface = "plain", color = "black"
        )
      }
    }
  }

  # ===========================================================================
  # 8. 主题与标签
  # ===========================================================================
  p <- p + theme_F() +
    labs(x = x_label, y = y_label, title = title,
         color = if (has_group_col) group_col else NULL,
         linetype = if (has_group_col) group_col else NULL)

  if (!has_group_col) p <- p + guides(color = "none", linetype = "none")

  # Y 轴范围
  data_y_max <- max(data[[y_col]], na.rm = TRUE)
  y_upper_floor_val <- data_y_max * y_upper_floor

  if (!is.null(ylim)) {
    if (ylim[2] < y_upper_floor_val) {
      warning(sprintf(
        "ylim[2]=%.2f 小于数据最大值×%.0f%%=%.2f, 已自动调整上限",
        ylim[2], y_upper_floor * 100, y_upper_floor_val
      ))
      ylim[2] <- y_upper_floor_val
    }
    p <- p + coord_cartesian(ylim = ylim)
  } else {
    p <- p + scale_y_continuous(
      limits = c(NA, y_upper_floor_val),
      oob = scales::oob_keep
    )
  }

  # ===========================================================================
  # 9. 输出
  # ===========================================================================
  # 折线图使用高 DPI
  save_plot_F(p, output_name, output_dir, width = width, height = height,
              dpi = dpi, is_line_plot = TRUE)

  if (output_stat_table && !is.null(stat_result_full)) {
    stat_df <- stat_result_full$stat_results
    if (chosen_style == "cld") {
      cld_result <- generate_cld(stat_result_full, x_groups, p_adjust)
      if (!is.null(cld_result)) {
        cld_col <- sapply(x_groups, function(g) cld_result[g])
        cld_df_out <- data.frame(group = x_groups, CLD = cld_col, stringsAsFactors = FALSE)
        write.table(cld_df_out, file.path(output_dir, paste0(output_name, "_cld.tsv")),
                    sep = "\t", row.names = FALSE, quote = FALSE)
        cat("  Saved:", paste0(output_name, "_cld.tsv"), "\n")
      }
    }
    write.table(stat_df, file.path(output_dir, paste0(output_name, "_statistics.tsv")),
                sep = "\t", row.names = FALSE, quote = FALSE)
    cat("  Saved:", paste0(output_name, "_statistics.tsv"), "\n")
  }

  # 汇总表
  summary_out <- summary_df[, c(names(summary_df)[1], if (has_group_col) group_col else NULL,
                                 "y_mean", "y_n", "y_se", "y_sd")]
  write.table(summary_out, file.path(output_dir, paste0(output_name, "_summary.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_summary.tsv"), "\n")

  if (output_assumption_log && !is.null(stat_result_full)) {
    log_text <- format_assumptions_log(stat_result_full$assumptions, y_col, x_col)
    log_text <- paste0(log_text, "\n\n[统计方法] ", stat_result_full$method_used,
                       "\n[分组数] ", stat_result_full$n_groups,
                       "\n[标注模式] ", chosen_style,
                       "\n[误差棒] ", toupper(errorbar_type),
                       "\n[图宽] ", DEFAULT_WIDTH_CM, "cm (", sprintf("%.2f", width), " inch)",
                       "\n[图高] ", DEFAULT_HEIGHT_CM, "cm (", sprintf("%.2f", height), " inch)",
                       "\n[折线线宽] ", line_linewidth, "pt",
                       "\n[Y轴上限保底] data_max × ", y_upper_floor,
                       " = ", sprintf("%.2f", y_upper_floor_val))
    writeLines(log_text, file.path(output_dir, paste0(output_name, "_assumptions.txt")))
    cat("  Saved:", paste0(output_name, "_assumptions.txt"), "\n")
  }

  write.table(data, file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  if (!is.null(stat_result_full)) {
    cat("\n--- 统计摘要 ---\n")
    cat("方法:", stat_result_full$method_used, "\n")
    cat("标注模式:", chosen_style, "\n")
    print(stat_result_full$stat_results[, c("test", "group1", "group2", "p_adjusted", "significance")])
    if (chosen_style == "cld") {
      cld_result <- generate_cld(stat_result_full, x_groups, p_adjust)
      if (!is.null(cld_result)) {
        cat("\n--- CLD 字母分组 ---\n")
        for (g in x_groups) cat(sprintf("  %s: %s\n", g, cld_result[g]))
      }
    }
  }

  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, width, height))
  cat(sprintf("[Y轴上限] data_max=%.2f, 保底=%.2f (×%.1f)\n",
              data_y_max, y_upper_floor_val, y_upper_floor))
  cat("[折线线宽] ", line_linewidth, "pt\n")
  cat("Fplot-C01 简单折线图 v0.3 完成 ✓\n")

  invisible(p)
}


# =============================================================================
# 辅助函数
# =============================================================================
build_comparisons <- function(stat_result, groups, comparisons, ref_group) {
  stat_df <- stat_result$stat_results
  pair_df <- stat_df[stat_df$group1 != "All" & stat_df$group2 != "All", , drop = FALSE]

  if (comparisons == "auto" || comparisons == "all_pairs") {
    pair_list <- lapply(1:nrow(pair_df), function(i) {
      c(as.character(pair_df$group1[i]), as.character(pair_df$group2[i]))
    })
    labels <- pair_df$significance
  } else if (comparisons == "vs_ref") {
    ref <- if (is.null(ref_group)) groups[1] else ref_group
    others <- setdiff(groups, ref)
    pair_list <- lapply(others, function(g) c(ref, g))
    labels <- sapply(pair_list, function(pair) {
      idx <- which(pair_df$group1 == pair[1] & pair_df$group2 == pair[2])
      if (length(idx) == 0) idx <- which(pair_df$group1 == pair[2] & pair_df$group2 == pair[1])
      if (length(idx) > 0) pair_df$significance[idx[1]] else "ns"
    })
  } else if (is.list(comparisons)) {
    pair_list <- comparisons
    labels <- sapply(pair_list, function(pair) {
      idx <- which(
        (pair_df$group1 == pair[1] & pair_df$group2 == pair[2]) |
        (pair_df$group1 == pair[2] & pair_df$group2 == pair[1])
      )
      if (length(idx) > 0) pair_df$significance[idx[1]] else "ns"
    })
  } else {
    pair_list <- list()
    labels = character(0)
  }

  list(pair_list = pair_list, labels = labels)
}


generate_cld <- function(stat_result, groups, p_adjust_method) {
  if (!requireNamespace("multcompView", quietly = TRUE)) {
    warning("multcompView 包未安装, 无法生成 CLD 字母标注")
    return(NULL)
  }
  stat_df <- stat_result$stat_results
  pair_df <- stat_df[stat_df$group1 != "All" & stat_df$group2 != "All", , drop = FALSE]
  if (nrow(pair_df) == 0) return(NULL)

  n <- length(groups)
  p_mat <- matrix(1, nrow = n, ncol = n, dimnames = list(groups, groups))
  for (i in 1:nrow(pair_df)) {
    g1 <- as.character(pair_df$group1[i])
    g2 <- as.character(pair_df$group2[i])
    p_val <- pair_df$p_adjusted[i]
    if (is.na(p_val)) p_val <- pair_df$p_value[i]
    if (!is.na(p_val)) { p_mat[g1, g2] <- p_val; p_mat[g2, g1] <- p_val }
  }
  diag(p_mat) <- 1

  cld_letters <- multcompView::multcompLetters(p_mat, compare = "<",
                                                threshold = ALPHA_LEVEL,
                                                Letters = c(letters, LETTERS),
                                                reversed = FALSE)
  return(cld_letters$Letters)
}

# =============================================================================
# Fplot-B01: 简单箱线图 v0.6
#
# 规格参数:
#   Whisker: 95% 分位数 (percentile 模式)
#   Whisker端帽: 箱体宽度的一半 (box_width/4 偏移量)
#   箱体边框: 0.3pt 黑色, 填充白色, 宽度 0.35
#   散点: 统一灰色 (#999999), 空心圆 (shape=1)
#   显著性标注: 智能选择模式 (2-3组→bracket, ≥4组→CLD)
#   默认图宽: 7.8cm (3.07 inch)
#   默认图高: 6.6cm (2.60 inch)
#   Y轴上限: 不小于数据最大值的120%
#
# v0.6 变更 (vs v0.5):
#   1. 移除 color_by_group / group_colors 参数
#   2. 箱体统一白色填充，不再按分组着色（分组着色由 C01 折线图承担）
#
# v0.5 变更 (vs v0.4):
#   1. 默认图宽统一为 7.8cm (之前用 OUTPUT_WIDTH = 8 inch = 20.32cm)
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/stat_utils.R")
#   source("scripts/Fplot-B01.R")
#   plot_simple_boxplot(data = df, x_col = "group", y_col = "value", ...)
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
  # FSA 可选 (Dunn test); 缺失时使用 rstatix::dunn_test
  if (requireNamespace("FSA", quietly = TRUE)) library(FSA)
})

# ---- 常量: 默认图尺寸 7.8×6.6 cm ----
DEFAULT_WIDTH_CM  <- 7.8
DEFAULT_HEIGHT_CM <- 6.6
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54   # ≈ 3.07 inch
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54   # ≈ 2.60 inch

# ---- 常量: Y轴上限保底比例 ----
Y_UPPER_FLOOR_RATIO <- 1.2  # ylim_max >= data_max × 120%

plot_simple_boxplot <- function(
    data,
    x_col,
    y_col,
    # ---- 箱线图样式 ----
    box_width       = 0.35,       # 箱体宽度
    box_fill        = "white",    # 箱体填充色
    box_color       = "black",    # 箱体边框色
    box_linewidth   = 0.3,        # 箱体边框粗细 (pt)
    whisker_type    = "percentile", # "percentile"(95%) | "iqr"(1.5×IQR)
    whisker_linewidth = 0.3,      # Whisker线粗细
    # ---- 散点样式 ----
    add_points      = TRUE,       # 是否叠加散点
    point_shape     = 1,          # 空心圆
    point_size      = 1,          # 散点大小
    point_color     = "#999999",  # 散点统一灰色
    point_linewidth = 0.25,       # 散点边框 1/4pt
    point_jitter    = 0.15,       # 散点水平抖动宽度
    # ---- 中位数线 ----
    median_linewidth = 1.0,       # 中位数线粗细
    # ---- 统计 ----
    add_stats       = TRUE,       # 添加统计标注
    stat_method     = "auto",     # "auto" | "parametric" | "nonparametric"
    comparisons     = "auto",     # "auto" | "all_pairs" | "vs_ref" | list(c("A","B"),...)
    ref_group       = NULL,       # vs_ref 时的参照组名
    paired          = FALSE,      # 配对设计
    p_adjust        = P_ADJUST_METHOD,
    stat_label      = "asterisk", # "asterisk" | "numeric"
    stat_style      = "auto",     # "auto" | "bracket" | "cld" | "none"
                                  #   auto: 2-3组→bracket, ≥4组→cld
                                  #   bracket: 括号+星号 (ggsignif)
                                  #   cld: Compact Letter Display (字母标注)
    stat_textsize   = 8,          # 显著性标注字号 8pt
    stat_linewidth  = 0.25,       # 显著性标注线 1/4pt
    stat_tip_len    = 0.01,       # 括号竖线长度
    stat_step_increase = 0.06,    # 多层标注间距
    # ---- CLD 标注样式 ----
    cld_vjust       = -0.5,       # CLD字母距箱体上方的偏移
    cld_fontface    = "italic",   # CLD字母字体 (italic为惯例)
    # ---- 总体检验 p 值标注 ----
    show_overall_p  = TRUE,       # 图右上角显示总体检验 p 值
    # ---- 坐标轴 ----
    x_label         = NULL,       # 自定义X轴标签
    y_label         = NULL,       # 自定义Y轴标签
    ylim            = NULL,       # c(min, max) 或 NULL 自动
    y_upper_floor   = Y_UPPER_FLOOR_RATIO,  # 自动Y轴上限保底比例 (默认1.2=120%)
    group_order     = NULL,       # 自定义分组顺序
    # ---- 输出 ----
    width           = DEFAULT_WIDTH_IN,   # 默认7.8cm
    height          = DEFAULT_HEIGHT_IN,  # 默认6.6cm
    dpi             = OUTPUT_DPI,
    output_name     = "simple_boxplot",
    output_dir      = NULL,
    output_stat_table = TRUE,
    output_assumption_log = TRUE,
    # ---- 其他 ----
    title           = NULL,
    show_n          = FALSE,      # X轴标注每组样本量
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
      if (!is.null(src)) {
        dirname(dirname(src))
      } else {
        cwd <- normalizePath(".")
        if (file.exists(file.path(cwd, "config", "global_settings.R"))) cwd
        else getwd()
      }
    }
  }, error = function(e) getwd())

  if (is.null(output_dir)) {
    timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
    output_dir <- file.path(root_dir, "output", paste0("boxplot_", timestamp))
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

  # 去除 NA
  data <- data[!is.na(data[[y_col]]) & !is.na(data[[x_col]]), ]

  # 分组顺序
  if (!is.null(group_order)) {
    data[[x_col]] <- factor(data[[x_col]], levels = group_order)
  } else {
    data[[x_col]] <- factor(data[[x_col]], levels = sort(unique(data[[x_col]])))
  }

  groups <- levels(data[[x_col]])
  n_groups <- length(groups)

  if (n_groups < 2) warning("分组数 < 2，统计检验可能无意义")

  # 轴标签
  if (is.null(x_label)) x_label <- x_col
  if (is.null(y_label)) y_label <- y_col

  # ===========================================================================
  # 2. Whisker 计算
  # ===========================================================================
  cap_half_width <- box_width / 4  # 端帽宽度=箱体宽度的一半

  if (whisker_type == "percentile") {
    whisker_df <- data %>%
      group_by(!!sym(x_col)) %>%
      summarise(
        y_median = median(!!sym(y_col), na.rm = TRUE),
        y_q1     = quantile(!!sym(y_col), 0.25, na.rm = TRUE),
        y_q3     = quantile(!!sym(y_col), 0.75, na.rm = TRUE),
        y_lower  = quantile(!!sym(y_col), 0.025, na.rm = TRUE),
        y_upper  = quantile(!!sym(y_col), 0.975, na.rm = TRUE),
        .groups = "drop"
      )

    p <- ggplot(data, aes(x = !!sym(x_col), y = !!sym(y_col)))

    p <- p +
      geom_segment(data = whisker_df,
                   aes(x = !!sym(x_col), xend = !!sym(x_col),
                       y = y_lower, yend = y_q1),
                   linewidth = whisker_linewidth, color = "black") +
      geom_segment(data = whisker_df,
                   aes(x = !!sym(x_col), xend = !!sym(x_col),
                       y = y_q3, yend = y_upper),
                   linewidth = whisker_linewidth, color = "black") +
      geom_segment(data = whisker_df,
                   aes(x = as.numeric(!!sym(x_col)) - cap_half_width,
                       xend = as.numeric(!!sym(x_col)) + cap_half_width,
                       y = y_lower, yend = y_lower),
                   linewidth = whisker_linewidth, color = "black") +
      geom_segment(data = whisker_df,
                   aes(x = as.numeric(!!sym(x_col)) - cap_half_width,
                       xend = as.numeric(!!sym(x_col)) + cap_half_width,
                       y = y_upper, yend = y_upper),
                   linewidth = whisker_linewidth, color = "black")

    # v0.6: 箱体统一白色填充
    p <- p + geom_boxplot(
      aes(fill = !!sym(x_col)),
      width = box_width,
      outlier.shape = NA,
      coef = 0,
      linewidth = box_linewidth,
      color = box_color,
      stat = "boxplot"
    ) + scale_fill_manual(values = setNames(rep(box_fill, n_groups), groups),
                           guide = "none")

    p <- p + scale_x_discrete(labels = if (show_n) {
      paste0(groups, "\nn=", sapply(groups, function(g) sum(data[[x_col]] == g)))
    } else { groups })

  } else {
    p <- ggplot(data, aes(x = !!sym(x_col), y = !!sym(y_col))) +
      geom_boxplot(
        aes(fill = !!sym(x_col)),
        width = box_width,
        linewidth = box_linewidth,
        color = box_color,
        outlier.shape = NA,
        coef = 1.5
      )
    # v0.6: 箱体统一白色填充
    p <- p + scale_fill_manual(values = setNames(rep(box_fill, n_groups), groups),
                                guide = "none")
  }

  # ===========================================================================
  # 3. 叠加散点 (统一灰色)
  # ===========================================================================
  if (add_points) {
    p <- p + geom_jitter(
      shape     = point_shape,
      color     = point_color,
      size      = point_size,
      stroke    = point_linewidth,
      width     = point_jitter,
      height    = 0,
      alpha     = 0.7,
      show.legend = FALSE
    )
  }

  # ===========================================================================
  # 4. 统计标注 (智能选择 bracket / CLD)
  # ===========================================================================
  stat_result_full <- NULL
  chosen_style <- "none"

  if (add_stats && n_groups >= 2) {
    stat_result_full <- auto_stat_test(
      data, y_col, x_col,
      paired = paired,
      comparisons = comparisons,
      ref_group = ref_group,
      p_adjust = p_adjust
    )

    if (stat_style == "auto") {
      if (n_groups <= 3) {
        chosen_style <- "bracket"
      } else {
        chosen_style <- "cld"
      }
    } else {
      chosen_style <- stat_style
    }

    # ----- Bracket 模式 (2-3组, 括号+星号) -----
    if (chosen_style == "bracket") {
      comp_list <- build_comparisons(
        stat_result_full, groups, comparisons, ref_group
      )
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

    # ----- CLD 模式 (≥4组, Compact Letter Display) -----
    if (chosen_style == "cld") {
      cld_result <- generate_cld(stat_result_full, groups, p_adjust)
      if (!is.null(cld_result)) {
        y_max_df <- data %>%
          group_by(!!sym(x_col)) %>%
          summarise(y_max = max(!!sym(y_col), na.rm = TRUE), .groups = "drop")

        cld_df <- data.frame(
          group = groups,
          letter = cld_result[groups],
          stringsAsFactors = FALSE
        )
        names(cld_df)[1] <- x_col
        cld_df[[x_col]] <- factor(cld_df[[x_col]], levels = groups)
        cld_df$y_pos <- y_max_df$y_max[match(groups, y_max_df[[x_col]])]

        p <- p + geom_text(
          data    = cld_df,
          aes(x = !!sym(x_col), y = y_pos, label = letter),
          vjust   = cld_vjust,
          size    = stat_textsize / .pt,
          fontface = cld_fontface,
          color   = "black",
          show.legend = FALSE
        )
      }
    }

    # ----- 总体检验 p 值标注 -----
    if (show_overall_p && chosen_style == "cld" && !is.null(stat_result_full)) {
      overall_row <- stat_result_full$stat_results[
        stat_result_full$stat_results$group1 == "All", ]
      if (nrow(overall_row) > 0) {
        overall_p <- overall_row$p_value[1]
        p_text <- format_p_label(overall_p, style = "numeric")
        p_label <- paste0(stat_result_full$stat_results$test[1], ", P ", p_text)
        p <- p + annotate(
          "text",
          x = n_groups, y = Inf,
          label = p_label,
          hjust = 1, vjust = 2,
          size = stat_textsize / .pt,
          fontface = "plain",
          color = "black"
        )
      }
    }
  }

  # ===========================================================================
  # 5. 主题与标签
  # ===========================================================================
  p <- p + theme_F() +
    labs(x = x_label, y = y_label, title = title) +
    guides(fill = "none")

  # ---- Y 轴范围 (上限保底 ≥ 数据最大值×120%) ----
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
  # 6. 输出
  # ===========================================================================
  save_plot_F(p, output_name, output_dir, width = width, height = height, dpi = dpi)

  if (output_stat_table && !is.null(stat_result_full)) {
    stat_df <- stat_result_full$stat_results
    if (chosen_style == "cld") {
      cld_result <- generate_cld(stat_result_full, groups, p_adjust)
      if (!is.null(cld_result)) {
        cld_col <- sapply(groups, function(g) cld_result[g])
        cld_df_out <- data.frame(group = groups, CLD = cld_col, stringsAsFactors = FALSE)
        write.table(cld_df_out, file.path(output_dir, paste0(output_name, "_cld.tsv")),
                    sep = "\t", row.names = FALSE, quote = FALSE)
        cat("  Saved:", paste0(output_name, "_cld.tsv"), "\n")
      }
    }
    write.table(stat_df, file.path(output_dir, paste0(output_name, "_statistics.tsv")),
                sep = "\t", row.names = FALSE, quote = FALSE)
    cat("  Saved:", paste0(output_name, "_statistics.tsv"), "\n")
  }

  if (output_assumption_log && !is.null(stat_result_full)) {
    log_text <- format_assumptions_log(stat_result_full$assumptions, y_col, x_col)
    log_text <- paste0(log_text, "\n\n[统计方法] ", stat_result_full$method_used,
                       "\n[分组数] ", stat_result_full$n_groups,
                       "\n[标注模式] ", chosen_style,
                       "\n[图尺寸] ", DEFAULT_WIDTH_CM, "×", DEFAULT_HEIGHT_CM, " cm",
                       "\n[箱体填充] ", box_fill,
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
      cld_result <- generate_cld(stat_result_full, groups, p_adjust)
      if (!is.null(cld_result)) {
        cat("\n--- CLD 字母分组 ---\n")
        for (g in groups) cat(sprintf("  %s: %s\n", g, cld_result[g]))
      }
    }
  }

  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[Y轴上限] data_max=%.2f, 保底=%.2f (×%.1f)\n",
              data_y_max, y_upper_floor_val, y_upper_floor))
  cat("Fplot-B01 简单箱线图 v0.6 完成 ✓\n")

  invisible(p)
}


# =============================================================================
# 辅助函数: 构建 ggsignif 比较列表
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


# =============================================================================
# 辅助函数: 生成 CLD 字母 (Compact Letter Display)
# =============================================================================
generate_cld <- function(stat_result, groups, p_adjust_method) {
  if (!requireNamespace("multcompView", quietly = TRUE)) {
    warning("multcompView 包未安装, 无法生成 CLD 字母标注。请安装: install.packages('multcompView')")
    return(NULL)
  }

  stat_df <- stat_result$stat_results
  pair_df <- stat_df[stat_df$group1 != "All" & stat_df$group2 != "All", , drop = FALSE]

  if (nrow(pair_df) == 0) return(NULL)

  n <- length(groups)
  p_mat <- matrix(1, nrow = n, ncol = n,
                  dimnames = list(groups, groups))

  for (i in 1:nrow(pair_df)) {
    g1 <- as.character(pair_df$group1[i])
    g2 <- as.character(pair_df$group2[i])
    p_val <- pair_df$p_adjusted[i]
    if (is.na(p_val)) p_val <- pair_df$p_value[i]
    if (!is.na(p_val)) {
      p_mat[g1, g2] <- p_val
      p_mat[g2, g1] <- p_val
    }
  }
  diag(p_mat) <- 1

  cld_letters <- multcompView::multcompLetters(p_mat, compare = "<",
                                                threshold = ALPHA_LEVEL,
                                                Letters = c(letters, LETTERS),
                                                reversed = FALSE)

  return(cld_letters$Letters)
}

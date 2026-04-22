# =============================================================================
# Fplot-D01: 拟合曲线散点图 v0.1
#
# 基于 run_all_r-Fv1.4 【45】拟合曲线散点图
# 适配 Fplot 模块化架构 + Fv1.4 配色规范
#
# 功能:
#   散点图 + 拟合曲线 (lm/loess/polynomial) + 可选置信区间
#   支持按分组着色 (颜色/形状/线型) + 自动 assign_group_colors()
#   可选参考线 (hline/vline) + 可选内嵌迷你统计摘要子图
#   可选标注 R² / P 值 / 方程式
#
# 规格参数:
#   散点: 默认 size=2, 按分组着色+形状
#   拟合曲线: 默认 method=lm, linewidth=1.5pt, 可选 se=TRUE
#   配色: assign_group_colors() 自动识别 OE/CR/中性
#   图例: 无边框 (theme_F v1.1: legend.key color=NA)
#   默认图宽: 7.8cm (3.07 inch)
#   默认图高: 6.6cm (2.60 inch)
#
# 数据格式:
#   标准 data.frame, 需指定 x_col (连续变量), y_col (连续变量)
#   可选 group_col (分组变量, 映射颜色+形状+线型)
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/Fplot-D01.R")
#
#   plot_fitted_scatter(data = df, x_col = "x", y_col = "y",
#                       group_col = "group", method = "lm")
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# ---- 常量: 默认图尺寸 7.8×6.6 cm ----
DEFAULT_WIDTH_CM  <- 7.8
DEFAULT_HEIGHT_CM <- 6.6
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54   # ≈ 3.07 inch
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54   # ≈ 2.60 inch


plot_fitted_scatter <- function(
    data,
    x_col,
    y_col,
    group_col         = NULL,       # 分组列 (可选, 映射颜色+形状+线型)
    # ---- 拟合方法 ----
    method            = "lm",       # "lm" | "loess" | "glm" | "rlm" | "polynomial"
    formula           = NULL,       # 自定义公式, 默认 y ~ x (仅 method="lm" 时)
    poly_degree       = 2,          # 多项式阶数 (method="polynomial" 时)
    se                = TRUE,       # 是否显示置信区间
    se_level          = 0.95,       # 置信区间水平
    se_alpha          = 0.2,        # 置信区间透明度
    # ---- 散点样式 ----
    point_size        = 2,          # 散点大小
    point_alpha       = 0.8,        # 散点透明度
    # ---- 拟合线样式 ----
    line_linewidth    = 1.0,        # 拟合线粗细
    # ---- 形状映射 ----
    shape_manual      = NULL,       # 手动指定形状向量, 默认自动分配
    # ---- 线型映射 ----
    linetype_manual   = NULL,       # 手动指定线型向量, 默认自动分配
    # ---- 配色 ----
    group_colors      = NULL,       # 手动指定颜色向量, 默认 assign_group_colors()
    # ---- 参考线 ----
    hline             = NULL,       # 水平参考线 y 值向量
    vline             = NULL,       # 垂直参考线 x 值向量
    refline_linetype  = "dashed",   # 参考线线型
    refline_color     = "grey50",   # 参考线颜色
    refline_linewidth = 0.5,        # 参考线线粗 (1/2pt)
    # ---- 统计标注 ----
    show_r2           = FALSE,      # 是否在图上标注 R²
    show_pvalue       = FALSE,      # 是否在图上标注 P 值
    show_equation     = FALSE,      # 是否在图上标注回归方程
    stat_digits       = 3,          # 统计值小数位数
    stat_x_pos        = NULL,       # 标注 x 位置 (0-1 比例), 默认左上
    stat_y_pos        = NULL,       # 标注 y 位置 (0-1 比例), 默认从上往下
    stat_size         = 3,          # 标注字号 (pt)
    # ---- 坐标轴 ----
    x_label           = NULL,
    y_label           = NULL,
    xlim              = NULL,
    ylim              = NULL,
    # ---- 图例 ----
    legend_title      = NULL,       # 图例标题, NULL 则无标题
    legend_position   = "right",    # "right" | "bottom" | "none"
    # ---- 输出 ----
    width             = DEFAULT_WIDTH_IN,
    height            = DEFAULT_HEIGHT_IN,
    dpi               = OUTPUT_DPI,
    output_name       = "fitted_scatter",
    output_dir        = NULL,
    # ---- 其他 ----
    title             = NULL,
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
    output_dir <- file.path(root_dir, "output", paste0("fitted_scatter_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # ===========================================================================
  # 1. 数据校验
  # ===========================================================================
  if (!is.data.frame(data)) stop("data 必须为数据框")
  if (!x_col %in% names(data)) stop(paste("列", x_col, "不存在"))
  if (!y_col %in% names(data)) stop(paste("列", y_col, "不存在"))

  data[[x_col]] <- as.numeric(data[[x_col]])
  data[[y_col]] <- as.numeric(data[[y_col]])
  data <- data[!is.na(data[[x_col]]) & !is.na(data[[y_col]]), ]

  has_group <- !is.null(group_col)
  if (has_group) {
    if (!group_col %in% names(data)) stop(paste("列", group_col, "不存在"))
    data[[group_col]] <- as.factor(data[[group_col]])
    groups <- levels(data[[group_col]])
    n_groups <- length(groups)
  } else {
    n_groups <- 1
  }

  # 轴标签
  if (is.null(x_label)) x_label <- x_col
  if (is.null(y_label)) y_label <- y_col
  if (is.null(legend_title)) legend_title <- if (has_group) group_col else NULL

  # ===========================================================================
  # 2. 配色: 自动分配或手动
  # ===========================================================================
  if (has_group) {
    if (is.null(group_colors)) {
      group_colors <- assign_group_colors(groups)
    }
    # 形状: 空心(0-5) + 实心(15-20), 循环分配
    if (is.null(shape_manual)) {
      hollow_shapes  <- c(0, 1, 2, 3, 4, 5)       # 空心方形/圆形/三角/十字/菱形/倒三角
      filled_shapes  <- c(16, 17, 15, 18, 19, 20)   # 实心圆形/三角/方形/菱形/圆形/小圆
      all_shapes <- c(hollow_shapes, filled_shapes)
      shape_manual <- setNames(rep_len(all_shapes, n_groups), groups)
    }
    # 线型: solid/dashed/dotted 循环
    if (is.null(linetype_manual)) {
      linetypes <- c("solid", "dashed", "dotted", "longdash", "dotdash", "twodash")
      linetype_manual <- setNames(rep_len(linetypes, n_groups), groups)
    }
  }

  # ===========================================================================
  # 3. 构建基础 aes
  # ===========================================================================
  if (has_group) {
    base_aes <- aes(x = !!sym(x_col), y = !!sym(y_col),
                    color = !!sym(group_col),
                    shape = !!sym(group_col),
                    linetype = !!sym(group_col))
  } else {
    base_aes <- aes(x = !!sym(x_col), y = !!sym(y_col))
  }

  p <- ggplot(data, base_aes)

  # ===========================================================================
  # 4. 散点层
  # ===========================================================================
  p <- p + geom_point(
    size     = point_size,
    alpha    = point_alpha,
    show.legend = TRUE
  )

  # ===========================================================================
  # 5. 拟合曲线层
  # ===========================================================================
  if (method == "polynomial") {
    # 多项式拟合: 用 ggplot2 内置公式
    fit_formula <- as.formula(paste0("y ~ poly(x, degree = ", poly_degree, ")"))
    p <- p + geom_smooth(
      method  = "lm",
      formula = fit_formula,
      se      = se,
      level   = se_level,
      alpha   = se_alpha,
      linewidth = line_linewidth
    )
  } else if (method == "rlm") {
    # 稳健回归
    if (!requireNamespace("MASS", quietly = TRUE)) {
      warning("MASS 包未安装, 回退到 lm; 请 install.packages('MASS')")
      fit_method <- "lm"
      fit_formula <- if (is.null(formula)) y ~ x else formula
    } else {
      fit_method <- MASS::rlm
      fit_formula <- if (is.null(formula)) y ~ x else formula
    }
    p <- p + geom_smooth(
      method   = fit_method,
      formula  = fit_formula,
      se       = se,
      level    = se_level,
      alpha    = se_alpha,
      linewidth = line_linewidth
    )
  } else {
    # lm / loess / glm
    fit_formula <- if (is.null(formula)) y ~ x else formula
    p <- p + geom_smooth(
      method   = method,
      formula  = fit_formula,
      se       = se,
      level    = se_level,
      alpha    = se_alpha,
      linewidth = line_linewidth
    )
  }

  # ===========================================================================
  # 6. 颜色/形状/线型映射
  # ===========================================================================
  if (has_group) {
    p <- p + scale_color_manual(values = group_colors, breaks = groups) +
             scale_shape_manual(values = shape_manual, breaks = groups) +
             scale_linetype_manual(values = linetype_manual, breaks = groups)
  }

  # ===========================================================================
  # 7. 参考线
  # ===========================================================================
  if (!is.null(hline)) {
    for (h in hline) {
      p <- p + geom_hline(yintercept = h, linetype = refline_linetype,
                          color = refline_color, linewidth = refline_linewidth)
    }
  }
  if (!is.null(vline)) {
    for (v in vline) {
      p <- p + geom_vline(xintercept = v, linetype = refline_linetype,
                          color = refline_color, linewidth = refline_linewidth)
    }
  }

  # ===========================================================================
  # 8. 统计标注 (R² / P / 方程式)
  # ===========================================================================
  if (show_r2 || show_pvalue || show_equation) {
    if (has_group) {
      # 按分组分别计算统计量
      stat_labels <- character(0)
      for (grp in groups) {
        sub_data <- data[data[[group_col]] == grp, ]
        fit <- lm(sub_data[[y_col]] ~ sub_data[[x_col]])
        sum_fit <- summary(fit)
        r2 <- sum_fit$r.squared
        pval <- sum_fit$coefficients[2, 4]  # x 系数的 p 值
        slope <- coef(fit)[2]
        intercept <- coef(fit)[1]

        parts <- character(0)
        if (show_equation) {
          sign_str <- if (intercept >= 0) " + " else " - "
          parts <- c(parts, sprintf("y = %.2fx%s%.2f", slope, sign_str, abs(intercept)))
        }
        if (show_r2) {
          parts <- c(parts, sprintf("R² = %.*f", stat_digits, r2))
        }
        if (show_pvalue) {
          parts <- c(parts, sprintf("P = %.*f", stat_digits, pval))
        }
        stat_labels[grp] <- paste(parts, collapse = ", ")
      }

      # 构建标注数据框
      stat_df <- data.frame(
        label = stat_labels,
        group = groups,
        stringsAsFactors = FALSE
      )
      names(stat_df)[2] <- group_col
      stat_df[[group_col]] <- factor(stat_df[[group_col]], levels = groups)

      # 定位: 默认右上角, 各组垂直错开
      x_range <- range(data[[x_col]], na.rm = TRUE)
      y_range <- range(data[[y_col]], na.rm = TRUE)
      x_pos <- if (is.null(stat_x_pos)) x_range[1] + 0.05 * diff(x_range) else x_range[1] + stat_x_pos * diff(x_range)
      y_start <- if (is.null(stat_y_pos)) y_range[2] - 0.05 * diff(y_range) else y_range[2] - stat_y_pos * diff(y_range)
      y_step <- 0.08 * diff(y_range)

      stat_df$x <- x_pos
      stat_df$y <- y_start - (seq_len(n_groups) - 1) * y_step

      p <- p + geom_text(
        data     = stat_df,
        aes(x = x, y = y, label = label, color = !!sym(group_col)),
        hjust    = 0,
        vjust    = 1,
        size     = stat_size / .pt,
        family   = "Arial",
        show.legend = FALSE,
        inherit.aes = FALSE
      )

    } else {
      # 无分组: 整体拟合
      fit <- lm(data[[y_col]] ~ data[[x_col]])
      sum_fit <- summary(fit)
      r2 <- sum_fit$r.squared
      pval <- sum_fit$coefficients[2, 4]
      slope <- coef(fit)[2]
      intercept <- coef(fit)[1]

      parts <- character(0)
      if (show_equation) {
        sign_str <- if (intercept >= 0) " + " else " - "
        parts <- c(parts, sprintf("y = %.2fx%s%.2f", slope, sign_str, abs(intercept)))
      }
      if (show_r2) {
        parts <- c(parts, sprintf("R² = %.*f", stat_digits, r2))
      }
      if (show_pvalue) {
        parts <- c(parts, sprintf("P = %.*f", stat_digits, pval))
      }
      label_text <- paste(parts, collapse = ", ")

      x_pos <- if (is.null(stat_x_pos)) 0.05 else stat_x_pos
      y_pos <- if (is.null(stat_y_pos)) 0.95 else stat_y_pos

      p <- p + annotate(
        "text", x = Inf, y = Inf,
        label = label_text, hjust = 1.1, vjust = 1.5,
        size = stat_size / .pt, family = "Arial", color = "black"
      )
    }
  }

  # ===========================================================================
  # 9. 坐标轴范围
  # ===========================================================================
  if (!is.null(xlim) || !is.null(ylim)) {
    p <- p + coord_cartesian(xlim = xlim, ylim = ylim)
  }

  # ===========================================================================
  # 10. 主题与标签
  # ===========================================================================
  p <- p + theme_F() +
    labs(x = x_label, y = y_label, title = title, color = legend_title,
         shape = legend_title, linetype = legend_title)

  # 图例位置
  if (legend_position == "none") {
    p <- p + theme(legend.position = "none")
  } else if (legend_position == "bottom") {
    p <- p + theme(legend.position = "bottom")
  }

  # ===========================================================================
  # 11. 输出
  # ===========================================================================
  save_plot_F(p, output_name, output_dir, width = width, height = height, dpi = dpi)

  # 导出拟合统计信息
  if (has_group) {
    stat_out <- data.frame()
    for (grp in groups) {
      sub_data <- data[data[[group_col]] == grp, ]
      fit <- lm(sub_data[[y_col]] ~ sub_data[[x_col]])
      sum_fit <- summary(fit)
      stat_out <- rbind(stat_out, data.frame(
        group    = grp,
        n        = nrow(sub_data),
        slope    = coef(fit)[2],
        intercept = coef(fit)[1],
        r2       = sum_fit$r.squared,
        adj_r2   = sum_fit$adj.r.squared,
        p_value  = sum_fit$coefficients[2, 4],
        stringsAsFactors = FALSE
      ))
    }
    names(stat_out)[1] <- group_col
  } else {
    fit <- lm(data[[y_col]] ~ data[[x_col]])
    sum_fit <- summary(fit)
    stat_out <- data.frame(
      n        = nrow(data),
      slope    = coef(fit)[2],
      intercept = coef(fit)[1],
      r2       = sum_fit$r.squared,
      adj_r2   = sum_fit$adj.r.squared,
      p_value  = sum_fit$coefficients[2, 4]
    )
  }
  write.table(stat_out, file.path(output_dir, paste0(output_name, "_fit_stats.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_fit_stats.tsv"), "\n")

  # 导出原始数据
  write.table(data, file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  # 诊断信息
  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[拟合方法] %s\n", method))
  if (method == "polynomial") cat(sprintf("[多项式阶数] %d\n", poly_degree))
  cat(sprintf("[置信区间] %s (level=%.0f%%, alpha=%.2f)\n",
              if(se) "ON" else "OFF", se_level * 100, se_alpha))
  if (has_group) {
    cat(sprintf("[分组] %s (%d 组): %s\n", group_col, n_groups, paste(groups, collapse = ", ")))
    cat("[配色] assign_group_colors():\n")
    for (g in groups) cat(sprintf("  %s: %s (shape=%d, lty=%s)\n",
                                   g, group_colors[g], shape_manual[g], linetype_manual[g]))
  }
  cat("Fplot-D01 拟合曲线散点图 v0.1 完成 ✓\n")

  invisible(p)
}

# =============================================================================
# Fplot-D02: 相关性散点图 v0.1
#
# 基于 run_all_r-Fv1.4 【73】相关性散点图
# 适配 Fplot 模块化架构 + Fv1.4 配色规范
#
# 功能:
#   两个连续变量的相关性散点图 + 拟合曲线 + 统计标注
#   支持 Pearson / Spearman / Kendall 相关性检验
#   支持多种拟合方法 (lm / loess / polynomial / rlm)
#   可选边际分布 (上 density / 右 density / 两者)
#   可选密度着色 (散点按局部密度着色)
#   支持按分组着色 (颜色/形状/线型)
#   可选参考线 (hline/vline)
#   可选标注 R² / r / P 值 / 方程式
#
# 规格参数:
#   散点: 默认 size=2, alpha=0.7
#   拟合曲线: 默认 method=lm, linewidth=1.0pt, 可选 se=TRUE
#   配色: assign_group_colors() 自动识别 OE/CR/中性
#   图例: 无边框 (theme_F v1.1: legend.key color=NA)
#   默认图宽: 7.8cm (3.07 inch)
#   默认图高: 7.8cm (3.07 inch, 正方形)
#
# 数据格式:
#   标准 data.frame, 需指定 x_col (连续变量), y_col (连续变量)
#   可选 group_col (分组变量)
#   支持特殊格式: datasample-cor.density.txt (见 read_cor_density_data)
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/Fplot-D02.R")
#
#   plot_cor_scatter(data = df, x_col = "MTMR14", y_col = "PRKCD",
#                    cor_method = "pearson")
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
})

# ---- 常量: 默认图尺寸 7.8×7.8 cm (正方形) ----
DEFAULT_WIDTH_CM  <- 7.8
DEFAULT_HEIGHT_CM <- 7.8
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54   # ≈ 3.07 inch
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54   # ≈ 3.07 inch


# =============================================================================
# 辅助函数: 读取 cor.density 格式数据
# =============================================================================
# 特殊格式说明:
#   文件由多个变量块拼接而成, 每个块:
#   - 第1行: 变量名 + 8个数值 (制表符分隔)
#   - 后续行: 每行8个数值, 连续排列
#   变量块之间紧密排列, 总数据量 = n_obs × n_vars
#
# 用法:
#   df <- read_cor_density_data("datasample-cor.density.txt",
#                               var_names = c("MTMR14", "PRKCD"))
#   # 返回长格式 data.frame: .obs (观测编号), .variable (变量名), .value (数值)

read_cor_density_data <- function(file_path, var_names = NULL) {
  lines <- readLines(file_path, warn = FALSE)
  lines <- lines[nchar(trimws(lines)) > 0]  # 去空行

  # 先收集所有数值: 逐行解析, 识别变量名行
  all_values <- list()
  detected_vars <- character(0)
  current_var <- NULL
  current_vals <- numeric(0)

  for (line in lines) {
    parts <- strsplit(line, "\t")[[1]]
    parts <- trimws(parts)

    # 检查第一部分是否为变量名 (非纯数值)
    first_val <- suppressWarnings(as.numeric(parts[1]))
    if (is.na(first_val) && length(parts) >= 2) {
      # 保存上一个变量的数据
      if (!is.null(current_var) && length(current_vals) > 0) {
        all_values[[current_var]] <- current_vals
      }
      # 新变量块开始
      current_var <- parts[1]
      detected_vars <- c(detected_vars, current_var)
      current_vals <- numeric(0)
      # 后续部分为数值
      rest <- parts[-1]
      rest[rest == "Na" | rest == "NA" | rest == ""] <- NA
      current_vals <- as.numeric(rest)
    } else {
      # 纯数值行
      parts[parts == "Na" | parts == "NA" | parts == ""] <- NA
      current_vals <- c(current_vals, as.numeric(parts))
    }
  }
  # 保存最后一个变量
  if (!is.null(current_var) && length(current_vals) > 0) {
    all_values[[current_var]] <- current_vals
  }

  # 使用检测到的变量名 (或用户提供的)
  use_vars <- if (!is.null(var_names)) var_names else detected_vars

  # 构建长格式 data.frame
  n_obs <- length(all_values[[use_vars[1]]])
  df <- data.frame(.obs = rep(seq_len(n_obs), length(use_vars)),
                   .variable = rep(use_vars, each = n_obs),
                   .value = unlist(all_values[use_vars]),
                   stringsAsFactors = FALSE)

  cat(sprintf("  读取 cor.density 数据: %d 变量 × %d 观测\n",
              length(use_vars), n_obs))

  return(df)
}


# =============================================================================
# 辅助函数: 将长格式 cor.density 数据转为宽格式
# =============================================================================
# df_long 来自 read_cor_density_data()
# x_var, y_var: 变量名
# 返回: data.frame(x, y) 配对数据 (去除NA)

pivot_cor_data <- function(df_long, x_var, y_var) {
  x_vals <- df_long$.value[df_long$.variable == x_var]
  y_vals <- df_long$.value[df_long$.variable == y_var]
  df <- data.frame(x = x_vals, y = y_vals)
  names(df) <- c(x_var, y_var)
  # 去除任一为NA的行
  df <- df[!is.na(df[[1]]) & !is.na(df[[2]]), ]
  cat(sprintf("  配对数据: %d 对 (去除 NA 后)\n", nrow(df)))
  return(df)
}


# =============================================================================
# 主函数: 相关性散点图
# =============================================================================
plot_cor_scatter <- function(
    data,
    x_col,
    y_col,
    group_col         = NULL,       # 分组列 (可选, 映射颜色+形状+线型)
    # ---- 相关性检验 ----
    cor_method        = "pearson",  # "pearson" | "spearman" | "kendall"
    # ---- 拟合方法 ----
    method            = "lm",       # "lm" | "loess" | "polynomial" | "rlm" | "none"
    formula           = NULL,       # 自定义公式, 默认 y ~ x
    poly_degree       = 2,          # 多项式阶数 (method="polynomial" 时)
    se                = TRUE,       # 是否显示置信区间
    se_level          = 0.95,       # 置信区间水平
    se_alpha          = 0.2,        # 置信区间透明度
    # ---- 散点样式 ----
    point_size        = 2,          # 散点大小
    point_alpha       = 0.7,        # 散点透明度
    point_shape       = 16,         # 默认散点形状 (无分组时)
    # ---- 密度着色 ----
    density_color     = FALSE,      # 是否按局部密度着色散点 (仅无分组时)
    density_palette   = "viridis",  # 密度着色色板
    # ---- 边际分布 ----
    marginal          = "none",     # "none" | "x" | "y" | "both"
    marginal_type     = "density",  # "density" | "histogram" | "boxplot"
    marginal_alpha    = 0.5,        # 边际图透明度
    marginal_height   = 0.15,       # 边际图高度占比
    # ---- 拟合线样式 ----
    line_linewidth    = 1.0,        # 拟合线粗细
    line_color        = NULL,       # 拟合线颜色 (NULL=跟随分组色 / 默认 OE红)
    # ---- 形状/线型映射 ----
    shape_manual      = NULL,       # 手动指定形状向量
    linetype_manual   = NULL,       # 手动指定线型向量
    # ---- 配色 ----
    group_colors      = NULL,       # 手动指定颜色向量
    # ---- 参考线 ----
    hline             = NULL,       # 水平参考线 y 值向量
    vline             = NULL,       # 垂直参考线 x 值向量
    refline_linetype  = "dashed",   # 参考线线型
    refline_color     = "grey50",   # 参考线颜色
    refline_linewidth = 0.5,        # 参考线线粗
    # ---- 统计标注 ----
    show_r2           = TRUE,       # 是否标注 R²
    show_r            = FALSE,      # 是否标注相关系数 r
    show_pvalue       = TRUE,       # 是否标注 P 值
    show_equation     = FALSE,      # 是否标注回归方程
    show_n            = FALSE,      # 是否标注样本量 n
    stat_digits       = 3,          # 统计值小数位数
    stat_x_pos        = NULL,       # 标注 x 位置 (0-1 npc), 默认左上
    stat_y_pos        = NULL,       # 标注 y 位置 (0-1 npc), 默认从上往下
    stat_size         = 3,          # 标注字号 (pt)
    # ---- 坐标轴 ----
    x_label           = NULL,
    y_label           = NULL,
    xlim              = NULL,
    ylim              = NULL,
    # ---- 图例 ----
    legend_title      = NULL,
    legend_position   = "right",    # "right" | "bottom" | "none"
    # ---- 输出 ----
    width             = DEFAULT_WIDTH_IN,
    height            = DEFAULT_HEIGHT_IN,
    dpi               = OUTPUT_DPI,
    output_name       = "cor_scatter",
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
    output_dir <- file.path(root_dir, "output", paste0("cor_scatter_", timestamp))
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
  # 2. 相关性检验
  # ===========================================================================
  if (has_group) {
    cor_results <- list()
    for (grp in groups) {
      sub_data <- data[data[[group_col]] == grp, ]
      ct <- cor.test(sub_data[[x_col]], sub_data[[y_col]], method = cor_method)
      cor_results[[grp]] <- list(
        r = ct$estimate, p = ct$p.value,
        method = cor_method, n = nrow(sub_data)
      )
    }
  } else {
    ct <- cor.test(data[[x_col]], data[[y_col]], method = cor_method)
    cor_results <- list(
      overall = list(
        r = ct$estimate, p = ct$p.value,
        method = cor_method, n = nrow(data)
      )
    )
  }

  # ===========================================================================
  # 3. 配色
  # ===========================================================================
  if (has_group) {
    if (is.null(group_colors)) {
      group_colors <- assign_group_colors(groups)
    }
    if (is.null(shape_manual)) {
      hollow_shapes  <- c(0, 1, 2, 3, 4, 5)
      filled_shapes  <- c(16, 17, 15, 18, 19, 20)
      all_shapes <- c(hollow_shapes, filled_shapes)
      shape_manual <- setNames(rep_len(all_shapes, n_groups), groups)
    }
    if (is.null(linetype_manual)) {
      linetypes <- c("solid", "dashed", "dotted", "longdash", "dotdash", "twodash")
      linetype_manual <- setNames(rep_len(linetypes, n_groups), groups)
    }
    # 拟合线颜色跟随分组
    if (is.null(line_color)) line_color <- group_colors
  } else {
    # 无分组: 默认 OE红 拟合线
    if (is.null(line_color)) {
      line_color <- if (exists("FV_COLORS")) FV_COLORS$red_up else "#E64B35"
    }
  }

  # ===========================================================================
  # 4. 构建主散点图
  # ===========================================================================
  if (has_group) {
    base_aes <- aes(x = !!sym(x_col), y = !!sym(y_col),
                    color = !!sym(group_col),
                    shape = !!sym(group_col))
  } else if (density_color) {
    # 无分组 + 密度着色
    base_aes <- aes(x = !!sym(x_col), y = !!sym(y_col))
  } else {
    base_aes <- aes(x = !!sym(x_col), y = !!sym(y_col))
  }

  p <- ggplot(data, base_aes)

  # ---- 散点层 ----
  if (density_color && !has_group) {
    # 按局部密度着色
    if (requireNamespace("ggpointdensity", quietly = TRUE)) {
      p <- p + ggpointdensity::geom_pointdensity(size = point_size, alpha = point_alpha) +
        scale_color_viridis_c(name = "Density")
    } else {
      # 回退: 手动计算密度
      kd <- MASS::kde2d(data[[x_col]], data[[y_col]], n = 100)
      # 为每个点估计密度
      dx <- diff(kd$x[1:2])
      dy <- diff(kd$y[1:2])
      idx_x <- findInterval(data[[x_col]], kd$x)
      idx_y <- findInterval(data[[y_col]], kd$y)
      idx_x <- pmin(pmax(idx_x, 1), nrow(kd$z))
      idx_y <- pmin(pmax(idx_y, 1), ncol(kd$z))
      data$.density <- kd$z[cbind(idx_x, idx_y)]
      p <- ggplot(data, aes(x = !!sym(x_col), y = !!sym(y_col), color = .data$.density)) +
        geom_point(size = point_size, alpha = point_alpha) +
        scale_color_viridis_c(name = "Density")
    }
  } else {
    p <- p + geom_point(
      size     = point_size,
      alpha    = point_alpha,
      shape    = if (!has_group) point_shape else NULL,
      show.legend = TRUE
    )
  }

  # ---- 拟合曲线层 ----
  if (method != "none") {
    if (method == "polynomial") {
      fit_formula <- as.formula(paste0("y ~ poly(x, degree = ", poly_degree, ")"))
      if (has_group) {
        p <- p + geom_smooth(
          method = "lm", formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth,
          mapping = aes(linetype = !!sym(group_col))
        )
      } else {
        p <- p + geom_smooth(
          method = "lm", formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth, color = line_color
        )
      }
    } else if (method == "rlm") {
      if (!requireNamespace("MASS", quietly = TRUE)) {
        warning("MASS 包未安装, 回退到 lm")
        fit_method <- "lm"
        fit_formula <- if (is.null(formula)) y ~ x else formula
      } else {
        fit_method <- MASS::rlm
        fit_formula <- if (is.null(formula)) y ~ x else formula
      }
      if (has_group) {
        p <- p + geom_smooth(
          method = fit_method, formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth,
          mapping = aes(linetype = !!sym(group_col))
        )
      } else {
        p <- p + geom_smooth(
          method = fit_method, formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth, color = line_color
        )
      }
    } else {
      # lm / loess / glm
      fit_formula <- if (is.null(formula)) y ~ x else formula
      if (has_group) {
        p <- p + geom_smooth(
          method = method, formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth,
          mapping = aes(linetype = !!sym(group_col))
        )
      } else {
        p <- p + geom_smooth(
          method = method, formula = fit_formula,
          se = se, level = se_level, alpha = se_alpha,
          linewidth = line_linewidth, color = line_color
        )
      }
    }
  }

  # ---- 颜色/形状/线型映射 ----
  if (has_group) {
    p <- p + scale_color_manual(values = group_colors, breaks = groups) +
             scale_shape_manual(values = shape_manual, breaks = groups)
    if (method != "none") {
      p <- p + scale_linetype_manual(values = linetype_manual, breaks = groups)
    }
  }

  # ---- 参考线 ----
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
  # 5. 统计标注 (r / R² / P / 方程式 / n)
  # ===========================================================================
  if (show_r2 || show_r || show_pvalue || show_equation || show_n) {
    if (has_group) {
      stat_labels <- character(0)
      for (grp in groups) {
        cr <- cor_results[[grp]]
        sub_data <- data[data[[group_col]] == grp, ]

        # 回归拟合 (R² / 方程式)
        fit <- lm(sub_data[[y_col]] ~ sub_data[[x_col]])
        sum_fit <- summary(fit)
        r2 <- sum_fit$r.squared
        slope <- coef(fit)[2]
        intercept <- coef(fit)[1]

        parts <- character(0)
        if (show_equation) {
          sign_str <- if (intercept >= 0) " + " else " - "
          parts <- c(parts, sprintf("y = %.2fx%s%.2f", slope, sign_str, abs(intercept)))
        }
        if (show_r) {
          r_name <- if (cor_method == "pearson") "r" else paste0("r[", cor_method, "]")
          parts <- c(parts, sprintf("%s = %.*f", r_name, stat_digits, cr$r))
        }
        if (show_r2) {
          parts <- c(parts, sprintf("R² = %.*f", stat_digits, r2))
        }
        if (show_pvalue) {
          parts <- c(parts, sprintf("P = %.*f", stat_digits, cr$p))
        }
        if (show_n) {
          parts <- c(parts, sprintf("n = %d", cr$n))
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

      # 定位: 默认左上角, 各组垂直错开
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
      # 无分组
      cr <- cor_results$overall
      fit <- lm(data[[y_col]] ~ data[[x_col]])
      sum_fit <- summary(fit)
      r2 <- sum_fit$r.squared
      slope <- coef(fit)[2]
      intercept <- coef(fit)[1]

      parts <- character(0)
      if (show_equation) {
        sign_str <- if (intercept >= 0) " + " else " - "
        parts <- c(parts, sprintf("y = %.2fx%s%.2f", slope, sign_str, abs(intercept)))
      }
      if (show_r) {
        r_name <- if (cor_method == "pearson") "r" else paste0("r[", cor_method, "]")
        parts <- c(parts, sprintf("%s = %.*f", r_name, stat_digits, cr$r))
      }
      if (show_r2) {
        parts <- c(parts, sprintf("R² = %.*f", stat_digits, r2))
      }
      if (show_pvalue) {
        parts <- c(parts, sprintf("P = %.*f", stat_digits, cr$p))
      }
      if (show_n) {
        parts <- c(parts, sprintf("n = %d", cr$n))
      }
      label_text <- paste(parts, collapse = ", ")

      p <- p + annotate(
        "text", x = Inf, y = Inf,
        label = label_text, hjust = 1.1, vjust = 1.5,
        size = stat_size / .pt, family = "Arial", color = "black"
      )
    }
  }

  # ===========================================================================
  # 6. 坐标轴范围
  # ===========================================================================
  if (!is.null(xlim) || !is.null(ylim)) {
    p <- p + coord_cartesian(xlim = xlim, ylim = ylim)
  }

  # ===========================================================================
  # 7. 主题与标签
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
  # 8. 边际分布
  # ===========================================================================
  if (marginal != "none" && requireNamespace("ggpubr", quietly = TRUE)) {
    # 使用 ggpubr::ggMarginal 添加边际图
    margin_type <- switch(marginal,
                          "x" = "x",
                          "y" = "y",
                          "both" = "both")

    marg_type <- switch(marginal_type,
                        "density" = "density",
                        "histogram" = "histogram",
                        "boxplot" = "boxplot",
                        "density")

    p <- ggpubr::ggMarginal(
      p,
      type = marg_type,
      margins = margin_type,
      size = marginal_height,
      colour = "grey30",
      fill = if (has_group) "grey60" else group_colors[1],
      alpha = marginal_alpha,
      groupColour = has_group,
      groupFill = has_group
    )
    cat("  边际分布: ", marginal, " (", marginal_type, ")\n", sep = "")
  } else if (marginal != "none") {
    cat("  [提示] 边际分布需要 ggpubr 包, 已跳过. 请 install.packages('ggpubr')\n")
  }

  # ===========================================================================
  # 9. 输出
  # ===========================================================================
  save_plot_F(p, output_name, output_dir, width = width, height = height, dpi = dpi)

  # 导出相关性统计信息
  if (has_group) {
    cor_out <- data.frame()
    for (grp in groups) {
      cr <- cor_results[[grp]]
      sub_data <- data[data[[group_col]] == grp, ]
      fit <- lm(sub_data[[y_col]] ~ sub_data[[x_col]])
      sum_fit <- summary(fit)
      cor_out <- rbind(cor_out, data.frame(
        group     = grp,
        n         = cr$n,
        cor_r     = as.numeric(cr$r),
        cor_p     = cr$p,
        cor_method = cor_method,
        slope     = coef(fit)[2],
        intercept = coef(fit)[1],
        r2        = sum_fit$r.squared,
        adj_r2    = sum_fit$adj.r.squared,
        lm_p      = sum_fit$coefficients[2, 4],
        stringsAsFactors = FALSE
      ))
    }
    names(cor_out)[1] <- group_col
  } else {
    cr <- cor_results$overall
    cor_out <- data.frame(
      n          = cr$n,
      cor_r      = as.numeric(cr$r),
      cor_p      = cr$p,
      cor_method = cor_method,
      slope      = coef(fit)[2],
      intercept  = coef(fit)[1],
      r2         = sum_fit$r.squared,
      adj_r2     = sum_fit$adj.r.squared,
      lm_p       = sum_fit$coefficients[2, 4]
    )
  }
  write.table(cor_out, file.path(output_dir, paste0(output_name, "_cor_stats.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_cor_stats.tsv"), "\n")

  # 导出原始数据
  write.table(data, file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  # 诊断信息
  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[相关性] %s\n", cor_method))
  cat(sprintf("[拟合方法] %s\n", method))
  cat(sprintf("[置信区间] %s (level=%.0f%%, alpha=%.2f)\n",
              if(se) "ON" else "OFF", se_level * 100, se_alpha))
  if (has_group) {
    cat(sprintf("[分组] %s (%d 组): %s\n", group_col, n_groups, paste(groups, collapse = ", ")))
    cat("[配色] assign_group_colors():\n")
    for (g in groups) cat(sprintf("  %s: %s (shape=%d, lty=%s)\n",
                                   g, group_colors[g], shape_manual[g], linetype_manual[g]))
  } else {
    if (density_color) cat("[密度着色] ON\n")
    r_val <- as.numeric(cor_results$overall$r)
    p_val <- cor_results$overall$p
    sig_str <- if (p_val < 0.001) "***" else if (p_val < 0.01) "**" else if (p_val < 0.05) "*" else "ns"
    cat(sprintf("[相关性] %s: r = %.4f, P = %.2e %s\n", cor_method, r_val, p_val, sig_str))
  }
  cat("Fplot-D02 相关性散点图 v0.1 完成 ✓\n")

  invisible(p)
}

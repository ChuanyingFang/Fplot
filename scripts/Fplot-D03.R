# =============================================================================
# Fplot-D03: PCA密度曲线图 v0.1
#
# 基于 run_all_r-Fv1.4 【40】PCA图叠加密度曲线
# 适配 Fplot 模块化架构 + Fv1.4 配色规范
#
# 功能:
#   PCA散点图 + 95%置信椭圆 + 上方/右侧密度曲线
#   支持按分组着色 (颜色) + 按亚组着形状
#   可选仅上方密度 / 仅右侧密度 / 两者皆有
#   使用 aplot::insert_top/right 组合布局
#   支持直接传入已完成的PCA结果 或 从原始矩阵计算PCA
#
# 规格参数:
#   散点: 默认 size=2, alpha=0.7
#   椭圆: stat_ellipse, level=0.95, 透明度 alpha=0.2
#   密度曲线: geom_density, alpha=0.3, 按分组着色
#   配色: assign_group_colors() 自动识别 OE/CR/中性
#   图例: 无边框 (theme_F v1.1: legend.key color=NA)
#   默认图宽: 7.8cm, 图高: 7.8cm (正方形)
#
# 数据格式:
#   方式1 (已完成PCA): data.frame 含 PC1, PC2, group 列 (必须), shape 列 (可选)
#   方式2 (原始矩阵): 传入 data 原始数据 + perform_pca=TRUE, 自动用 prcomp 计算
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/Fplot-D03.R")
#
#   plot_pca_density(data = df, pc1_col = "PC1", pc2_col = "PC2",
#                    group_col = "Disease", shape_col = "Cohort")
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(aplot)
})

# ---- 常量: 默认图尺寸 7.8×7.8 cm (正方形) ----
DEFAULT_WIDTH_CM  <- 7.8
DEFAULT_HEIGHT_CM <- 7.8
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54


# =============================================================================
# 辅助函数: 从原始矩阵执行PCA
# =============================================================================
# 输入: data.frame, 行=样本, 列=数值变量 (非数值列自动排除)
# 输出: data.frame, 含 PC1, PC2, ... + 原始非数值列 + 方差解释率

perform_pca <- function(data, scale = TRUE, center = TRUE) {
  # 分离数值列和非数值列
  num_cols <- sapply(data, is.numeric)
  if (sum(num_cols) < 2) stop("至少需要2个数值列执行PCA")

  num_data <- data[, num_cols, drop = FALSE]
  cat_data <- data[, !num_cols, drop = FALSE]

  # 去除含NA的行
  complete <- complete.cases(num_data)
  if (sum(!complete) > 0) {
    warning(sprintf("去除 %d 行含NA数据", sum(!complete)))
    num_data <- num_data[complete, , drop = FALSE]
    cat_data <- cat_data[complete, , drop = FALSE, ]
  }

  # PCA
  pca_result <- prcomp(num_data, scale. = scale, center = center)
  var_explained <- summary(pca_result)$importance[2, ]  # Proportion of Variance

  # 构建输出
  pcs <- as.data.frame(pca_result$x[, 1:min(ncol(pca_result$x), 10)])
  colnames(pcs) <- paste0("PC", 1:ncol(pcs))

  # 添加方差解释率属性
  attr(pcs, "var_explained") <- var_explained[1:ncol(pcs)]

  # 合并非数值列
  if (ncol(cat_data) > 0) {
    pcs <- cbind(pcs, cat_data)
  }

  cat(sprintf("  PCA完成: %d 样本 × %d 变量 → %d 主成分\n",
              nrow(num_data), ncol(num_data), ncol(pcs)))
  cat(sprintf("  PC1: %.1f%%, PC2: %.1f%%\n",
              var_explained[1] * 100, var_explained[2] * 100))

  return(pcs)
}


# =============================================================================
# 辅助函数: 格式化轴标签
# =============================================================================
# e.g., "PC1 (23.3%)"

format_pc_label <- function(pc_name, var_explained = NULL) {
  if (!is.null(var_explained) && pc_name %in% names(var_explained)) {
    pct <- var_explained[pc_name] * 100
    sprintf("%s (%.1f%%)", pc_name, pct)
  } else {
    pc_name
  }
}


# =============================================================================
# 主函数: PCA密度曲线图
# =============================================================================
plot_pca_density <- function(
    data,
    pc1_col           = "PC1",       # PC1列名
    pc2_col           = "PC2",       # PC2列名
    group_col         = NULL,        # 分组列 (映射颜色 + 椭圆 + 密度)
    shape_col         = NULL,        # 形状列 (可选, 映射形状, 如Cohort)
    # ---- PCA计算 ----
    perform_pca_flag  = FALSE,       # 是否从原始矩阵计算PCA
    pca_scale         = TRUE,        # PCA是否scale
    pca_center        = TRUE,        # PCA是否center
    # ---- 散点样式 ----
    point_size        = 2,           # 散点大小
    point_alpha       = 0.7,         # 散点透明度
    # ---- 椭圆 ----
    ellipse_level     = 0.95,        # 置信椭圆水平
    ellipse_alpha     = 0.15,        # 椭圆填充透明度
    ellipse_linewidth = 0.5,         # 椭圆边线粗细
    show_ellipse      = TRUE,        # 是否显示椭圆
    # ---- 密度曲线 ----
    density_position  = "both",      # "top" | "right" | "both" | "none"
    density_alpha     = 0.3,         # 密度曲线填充透明度
    density_linewidth = 0.5,         # 密度曲线线粗
    density_height    = 0.25,        # 上方密度图高度占比
    density_width     = 0.25,        # 右侧密度图宽度占比
    # ---- 形状映射 ----
    shape_manual      = NULL,        # 手动指定形状向量
    # ---- 配色 ----
    group_colors      = NULL,        # 手动指定颜色向量
    # ---- 方差解释率 ----
    var_explained     = NULL,        # 命名向量, e.g. c(PC1=0.233, PC2=0.091)
    # ---- 坐标轴 ----
    x_label           = NULL,
    y_label           = NULL,
    xlim              = NULL,
    ylim              = NULL,
    # ---- 图例 ----
    legend_title      = NULL,        # 颜色图例标题
    legend_position   = "right",     # "right" | "bottom" | "none"
    # ---- 输出 ----
    width             = DEFAULT_WIDTH_IN,
    height            = DEFAULT_HEIGHT_IN,
    dpi               = OUTPUT_DPI,
    output_name       = "pca_density",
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
    output_dir <- file.path(root_dir, "output", paste0("pca_density_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # ===========================================================================
  # 1. 数据准备
  # ===========================================================================
  if (perform_pca_flag) {
    # 保存分组列(如果存在于原始数据中)
    saved_group <- if (!is.null(group_col) && group_col %in% names(data)) data[[group_col]] else NULL
    saved_shape <- if (!is.null(shape_col) && shape_col %in% names(data)) data[[shape_col]] else NULL
    data <- perform_pca(data, scale = pca_scale, center = pca_center)
    var_explained <- attr(data, "var_explained")
    # 恢复分组列
    if (!is.null(saved_group)) data[[group_col]] <- saved_group
    if (!is.null(saved_shape)) data[[shape_col]] <- saved_shape
  }

  if (!is.data.frame(data)) stop("data 必须为数据框")
  if (!pc1_col %in% names(data)) stop(paste("列", pc1_col, "不存在"))
  if (!pc2_col %in% names(data)) stop(paste("列", pc2_col, "不存在"))

  data[[pc1_col]] <- as.numeric(data[[pc1_col]])
  data[[pc2_col]] <- as.numeric(data[[pc2_col]])
  data <- data[!is.na(data[[pc1_col]]) & !is.na(data[[pc2_col]]), ]

  has_group <- !is.null(group_col)
  has_shape <- !is.null(shape_col)

  if (has_group) {
    if (!group_col %in% names(data)) stop(paste("列", group_col, "不存在"))
    data[[group_col]] <- as.factor(data[[group_col]])
    groups <- levels(data[[group_col]])
    n_groups <- length(groups)
  } else {
    n_groups <- 1
  }

  if (has_shape) {
    if (!shape_col %in% names(data)) stop(paste("列", shape_col, "不存在"))
    data[[shape_col]] <- as.factor(data[[shape_col]])
    shapes <- levels(data[[shape_col]])
    n_shapes <- length(shapes)
  }

  # 轴标签
  if (is.null(x_label)) x_label <- format_pc_label(pc1_col, var_explained)
  if (is.null(y_label)) y_label <- format_pc_label(pc2_col, var_explained)
  if (is.null(legend_title) && has_group) legend_title <- group_col

  # ===========================================================================
  # 2. 配色
  # ===========================================================================
  if (has_group) {
    if (is.null(group_colors)) {
      group_colors <- assign_group_colors(groups)
    }
  } else {
    group_colors <- "grey30"
  }

  # 形状
  if (has_shape && is.null(shape_manual)) {
    # 默认: 实心形状 16, 15, 17, 18, 19
    default_shapes <- c(16, 15, 17, 18, 19, 20)
    shape_manual <- setNames(rep_len(default_shapes, n_shapes), shapes)
  }

  # ===========================================================================
  # 3. 主散点图
  # ===========================================================================
  if (has_group && has_shape) {
    main_aes <- aes(x = !!sym(pc1_col), y = !!sym(pc2_col),
                    color = !!sym(group_col), shape = !!sym(shape_col))
  } else if (has_group) {
    main_aes <- aes(x = !!sym(pc1_col), y = !!sym(pc2_col),
                    color = !!sym(group_col))
  } else {
    main_aes <- aes(x = !!sym(pc1_col), y = !!sym(pc2_col))
  }

  p_main <- ggplot(data, main_aes) +
    geom_point(size = point_size, alpha = point_alpha)

  # 置信椭圆
  if (show_ellipse && has_group) {
    p_main <- p_main + stat_ellipse(
      aes(fill = !!sym(group_col)),
      geom = "polygon", level = ellipse_level,
      alpha = ellipse_alpha, linewidth = ellipse_linewidth,
      show.legend = FALSE
    )
  } else if (show_ellipse && !has_group) {
    p_main <- p_main + stat_ellipse(
      geom = "polygon", level = ellipse_level,
      alpha = ellipse_alpha, linewidth = ellipse_linewidth,
      color = "grey30", fill = "grey80",
      show.legend = FALSE
    )
  }

  # 颜色映射
  if (has_group) {
    p_main <- p_main + scale_color_manual(values = group_colors, breaks = groups) +
             scale_fill_manual(values = group_colors, breaks = groups)
  }

  # 形状映射
  if (has_shape) {
    p_main <- p_main + scale_shape_manual(values = shape_manual, breaks = shapes)
  }

  # 坐标轴
  if (!is.null(xlim) || !is.null(ylim)) {
    p_main <- p_main + coord_cartesian(xlim = xlim, ylim = ylim)
  }

  # 主题与标签
  p_main <- p_main + theme_F() +
    labs(x = x_label, y = y_label, title = title, color = legend_title, fill = legend_title)

  if (has_shape) {
    p_main <- p_main + labs(shape = shape_col)
  }

  # 图例位置
  if (legend_position == "none") {
    p_main <- p_main + theme(legend.position = "none")
  } else if (legend_position == "bottom") {
    p_main <- p_main + theme(legend.position = "bottom")
  }

  # ===========================================================================
  # 4. 上方密度图 (PC1)
  # ===========================================================================
  if (density_position %in% c("top", "both")) {
    if (has_group) {
      top_aes <- aes(x = !!sym(pc1_col), fill = !!sym(group_col), color = !!sym(group_col))
    } else {
      top_aes <- aes(x = !!sym(pc1_col))
    }

    p_top <- ggplot(data, top_aes) +
      geom_density(alpha = density_alpha, linewidth = density_linewidth) +
      theme_void() +
      theme(plot.margin = margin(0, 0, 0, 0))

    if (has_group) {
      p_top <- p_top + scale_fill_manual(values = group_colors, guide = "none") +
               scale_color_manual(values = group_colors, guide = "none")
    }

    # 与主图共享x轴范围
    if (!is.null(xlim)) {
      p_top <- p_top + coord_cartesian(xlim = xlim)
    }
  }

  # ===========================================================================
  # 5. 右侧密度图 (PC2)
  # ===========================================================================
  if (density_position %in% c("right", "both")) {
    if (has_group) {
      right_aes <- aes(x = !!sym(pc2_col), fill = !!sym(group_col), color = !!sym(group_col))
    } else {
      right_aes <- aes(x = !!sym(pc2_col))
    }

    p_right <- ggplot(data, right_aes) +
      geom_density(alpha = density_alpha, linewidth = density_linewidth) +
      coord_flip() +  # 翻转: 密度沿y轴显示
      theme_void() +
      theme(plot.margin = margin(0, 0, 0, 0))

    if (has_group) {
      p_right <- p_right + scale_fill_manual(values = group_colors, guide = "none") +
                 scale_color_manual(values = group_colors, guide = "none")
    }

    # 与主图共享y轴范围
    if (!is.null(ylim)) {
      p_right <- p_right + coord_flip(ylim = ylim)
    }
  }

  # ===========================================================================
  # 6. 组合布局 (aplot)
  # ===========================================================================
  if (density_position == "both") {
    p_combined <- p_main %>%
      insert_top(p_top, height = density_height) %>%
      insert_right(p_right, width = density_width)
  } else if (density_position == "top") {
    p_combined <- p_main %>%
      insert_top(p_top, height = density_height)
  } else if (density_position == "right") {
    p_combined <- p_main %>%
      insert_right(p_right, width = density_width)
  } else {
    p_combined <- p_main
  }

  # ===========================================================================
  # 7. 输出
  # ===========================================================================
  save_plot_F(p_combined, output_name, output_dir, width = width, height = height, dpi = dpi)

  # 导出PCA坐标数据
  export_cols <- c(pc1_col, pc2_col)
  if (has_group) export_cols <- c(export_cols, group_col)
  if (has_shape) export_cols <- c(export_cols, shape_col)
  write.table(data[, export_cols, drop = FALSE],
              file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = TRUE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  # 导出方差解释率
  if (!is.null(var_explained)) {
    ve_df <- data.frame(
      PC = names(var_explained),
      Variance = as.numeric(var_explained),
      Cumulative = cumsum(as.numeric(var_explained)),
      stringsAsFactors = FALSE
    )
    write.table(ve_df, file.path(output_dir, paste0(output_name, "_var_explained.tsv")),
                sep = "\t", row.names = FALSE, quote = FALSE)
    cat("  Saved:", paste0(output_name, "_var_explained.tsv"), "\n")
  }

  # 诊断信息
  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[密度位置] %s\n", density_position))
  cat(sprintf("[置信椭圆] %s (level=%.0f%%)\n",
              if(show_ellipse) "ON" else "OFF", ellipse_level * 100))
  if (has_group) {
    cat(sprintf("[分组] %s (%d 组): %s\n", group_col, n_groups, paste(groups, collapse = ", ")))
    cat("[配色] assign_group_colors():\n")
    for (g in groups) cat(sprintf("  %s: %s\n", g, group_colors[g]))
  }
  if (has_shape) {
    cat(sprintf("[形状] %s (%d 组): %s\n", shape_col, n_shapes, paste(shapes, collapse = ", ")))
  }
  if (!is.null(var_explained)) {
    cat(sprintf("[方差解释率] PC1: %.1f%%, PC2: %.1f%%\n",
                var_explained[1] * 100, var_explained[2] * 100))
  }
  cat("Fplot-D03 PCA密度曲线图 v0.1 完成 ✓\n")

  invisible(p_combined)
}

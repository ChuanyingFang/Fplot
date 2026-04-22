# =============================================================================
# Fplot-B04: 分组小提琴图 v0.1
#
# 基于 Fplot-B02-分组箱线图_v0.6 架构 + Fplot-B03-简单小提琴图_v0.1
# 将箱线图替换为小提琴图: 核密度估计 + 内嵌迷你箱线图(四分位+whisker) + 中位数圆点 + 散点
# 保留 B02 的双因素统计体系: Two-way ANOVA / Scheirer-Ray-Hare + 交互效应 + 简单主效应
#
# 规格参数:
#   小提琴: 按内分组 (group_col) 着色, 0.3pt黑色边框
#   内嵌箱线图: 宽度为小提琴的25%, 白色填充, 0.3pt边框
#   中位数: 白色圆点 (size=1.5)
#   分面: 按外分组 (x_col) 横向分面 (facet_grid), 相邻分面无边距重叠
#   Whisker: 95% 分位数端帽 (与B02/B03一致)
#   散点: 统一灰色 (#999999), 空心圆 (shape=1)
#   显著性标注: 智能选择模式 (2-3组→bracket, ≥4组→CLD)
#   CLD字母: 按分面内whisker上端统一对齐, 交互显著时每分面独立
#   Bracket字号: 与CLD一致 (stat_textsize / .pt)
#   对照组优先排序: con/control/CK/WT/wildtype 等自动排最左
#   默认图宽: 12 cm (分面需要更多空间)
#   默认图高: 6.6 cm (2.60 inch)
#   Y轴上限: 不小于数据最大值的120%
#   配色: 自动识别OE/CR/WT, 遵循全局规范
#   图例: 无边框 (theme_F v1.1: legend.key color=NA)
#
# 数据格式 (长格式):
#   x_col     — 外分组列 (分面变量, 如 Treatment)
#   y_col     — 数值列 (如 Height)
#   group_col — 内分组列 (着色变量, 如 Genotype)
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/stat_utils.R")
#   source("scripts/Fplot-B04.R")
#   plot_grouped_violin(data = df, x_col = "Treatment",
#                       y_col = "Height", group_col = "Genotype")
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

# ---- 常量: 默认图尺寸 12×6.6 cm ----
DEFAULT_WIDTH_CM  <- 12
DEFAULT_HEIGHT_CM <- 6.6
DEFAULT_WIDTH_IN  <- DEFAULT_WIDTH_CM / 2.54   # ≈ 4.72 inch
DEFAULT_HEIGHT_IN <- DEFAULT_HEIGHT_CM / 2.54   # ≈ 2.60 inch

# ---- 常量: Y轴上限保底比例 ----
Y_UPPER_FLOOR_RATIO <- 1.2

# ---- 常量: 对照组关键词 (不区分大小写, 自动排最左) ----
CONTROL_KEYWORDS <- c("con", "control", "ck", "wt", "wildtype", "wild type", "wild-type")

# ---- 辅助函数: 对照组优先排序 ----
sort_control_first <- function(levels_vec) {
  if (length(levels_vec) <= 1) return(levels_vec)
  is_control <- tolower(levels_vec) %in% CONTROL_KEYWORDS
  controls   <- levels_vec[is_control]
  others     <- levels_vec[!is_control]
  c(controls, others)
}

plot_grouped_violin <- function(
    data,
    x_col,
    y_col,
    group_col,
    # ---- 小提琴样式 ----
    violin_width    = 0.8,         # 小提琴最大宽度 (占分类间距的比例)
    violin_scale    = "area",      # "area"(等面积) | "count"(按样本量) | "width"(等宽)
    violin_color    = "black",     # 小提琴边框色
    violin_linewidth = 0.3,        # 小提琴边框粗细 (pt)
    # ---- 内嵌箱线图样式 ----
    inner_box_width = 0.2,         # 内嵌箱线图宽度 (占分类间距的比例)
    inner_box_fill  = "white",     # 内嵌箱线图填充
    inner_box_color = "black",     # 内嵌箱线图边框色
    inner_box_linewidth = 0.3,     # 内嵌箱线图边框粗细
    # ---- 中位数标记 ----
    median_size     = 1.5,         # 中位数圆点大小
    median_color    = "white",     # 中位数圆点颜色
    # ---- Whisker ----
    whisker_linewidth = 0.3,       # Whisker线粗细
    # ---- 内分组颜色 ----
    group_colors    = NULL,        # 手动指定颜色向量 (命名), 默认 seq_6
    # ---- 散点样式 ----
    add_points      = TRUE,        # 是否叠加散点
    point_shape     = 1,           # 空心圆
    point_size      = 1,
    point_color     = "#999999",   # 散点统一灰色
    point_linewidth = 0.25,        # 散点边框 1/4pt
    point_jitter    = 0.08,        # 散点水平抖动宽度 (小提琴内较窄)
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
    x_label         = NULL,       # X轴标签 (分面变量名)
    y_label         = NULL,       # Y轴标签
    ylim            = NULL,
    y_upper_floor   = Y_UPPER_FLOOR_RATIO,
    x_group_order   = NULL,       # 外分组 (分面) 顺序
    inner_group_order = NULL,     # 内分组 (着色) 顺序
    # ---- 分面样式 ----
    facet_scales    = "free_x",   # "free_x" | "fixed"
    facet_space     = "free_x",   # "free_x" | "fixed"
    # ---- 输出 ----
    width           = DEFAULT_WIDTH_IN,   # 默认12cm
    height          = DEFAULT_HEIGHT_IN,  # 默认6.6cm
    dpi             = OUTPUT_DPI,
    output_name     = "grouped_violin",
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
    output_dir <- file.path(root_dir, "output", paste0("grouped_violin_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # ===========================================================================
  # 1. 数据校验
  # ===========================================================================
  if (!is.data.frame(data)) stop("data 必须为数据框")
  if (!x_col %in% names(data)) stop(paste("列", x_col, "不存在"))
  if (!y_col %in% names(data)) stop(paste("列", y_col, "不存在"))
  if (!group_col %in% names(data)) stop(paste("列", group_col, "不存在"))

  data[[x_col]] <- as.factor(data[[x_col]])
  data[[y_col]] <- as.numeric(data[[y_col]])
  data[[group_col]] <- as.factor(data[[group_col]])

  # 去除 NA
  data <- data[!is.na(data[[y_col]]) & !is.na(data[[x_col]]) & !is.na(data[[group_col]]), ]

  # 外分组 (分面) 顺序: 对照组优先, 其余按字母序
  if (!is.null(x_group_order)) {
    data[[x_col]] <- factor(data[[x_col]], levels = x_group_order)
  } else {
    auto_x_order <- sort(unique(as.character(data[[x_col]])))
    data[[x_col]] <- factor(data[[x_col]], levels = sort_control_first(auto_x_order))
  }

  # 内分组 (着色) 顺序: 对照组优先, 其余按字母序
  if (!is.null(inner_group_order)) {
    data[[group_col]] <- factor(data[[group_col]], levels = inner_group_order)
  } else {
    auto_inner_order <- sort(unique(as.character(data[[group_col]])))
    data[[group_col]] <- factor(data[[group_col]], levels = sort_control_first(auto_inner_order))
  }

  x_groups <- levels(data[[x_col]])
  inner_groups <- levels(data[[group_col]])
  n_x_groups <- length(x_groups)
  n_inner <- length(inner_groups)

  if (n_x_groups < 2) warning("外分组数 < 2, 分面可能无意义")
  if (n_inner < 2) warning("内分组数 < 2, 着色分组可能无意义")

  # 轴标签
  if (is.null(x_label)) x_label <- x_col
  if (is.null(y_label)) y_label <- y_col

  # ===========================================================================
  # 2. 内分组颜色
  # ===========================================================================
  if (is.null(group_colors)) {
    group_colors <- assign_group_colors(inner_groups)
  }
  if (is.null(names(group_colors))) names(group_colors) <- inner_groups

  # ===========================================================================
  # 3. Whisker 计算 (95%分位数端帽, 与B02/B03一致)
  # ===========================================================================
  whisker_df <- data %>%
    group_by(!!sym(x_col), !!sym(group_col)) %>%
    summarise(
      y_median = median(!!sym(y_col), na.rm = TRUE),
      y_q1     = quantile(!!sym(y_col), 0.25, na.rm = TRUE),
      y_q3     = quantile(!!sym(y_col), 0.75, na.rm = TRUE),
      y_lower  = quantile(!!sym(y_col), 0.025, na.rm = TRUE),
      y_upper  = quantile(!!sym(y_col), 0.975, na.rm = TRUE),
      .groups = "drop"
    )
  whisker_df[[group_col]] <- factor(whisker_df[[group_col]], levels = inner_groups)
  whisker_df[[x_col]]     <- factor(whisker_df[[x_col]], levels = x_groups)

  cap_half_width <- inner_box_width / 4

  # ===========================================================================
  # 4. 绘制分组小提琴图
  # ===========================================================================
  p <- ggplot(data, aes(x = !!sym(group_col), y = !!sym(y_col), fill = !!sym(group_col)))

  # 4a. 小提琴主体 (核密度估计)
  p <- p + geom_violin(
    width     = violin_width,
    scale     = violin_scale,
    linewidth = violin_linewidth,
    color     = violin_color,
    trim      = TRUE
  ) + scale_fill_manual(values = group_colors)

  # 4b. Whisker线 (下: y_lower → y_q1, 上: y_q3 → y_upper)
  p <- p +
    geom_segment(data = whisker_df,
                 aes(x = !!sym(group_col), xend = !!sym(group_col),
                     y = y_lower, yend = y_q1),
                 linewidth = whisker_linewidth, color = "black") +
    geom_segment(data = whisker_df,
                 aes(x = !!sym(group_col), xend = !!sym(group_col),
                     y = y_q3, yend = y_upper),
                 linewidth = whisker_linewidth, color = "black")

  # 4c. Whisker端帽 (上下水平短线)
  p <- p +
    geom_segment(data = whisker_df,
                 aes(x = as.numeric(!!sym(group_col)) - cap_half_width,
                     xend = as.numeric(!!sym(group_col)) + cap_half_width,
                     y = y_lower, yend = y_lower),
                 linewidth = whisker_linewidth, color = "black") +
    geom_segment(data = whisker_df,
                 aes(x = as.numeric(!!sym(group_col)) - cap_half_width,
                     xend = as.numeric(!!sym(group_col)) + cap_half_width,
                     y = y_upper, yend = y_upper),
                 linewidth = whisker_linewidth, color = "black")

  # 4d. 内嵌迷你箱线图 (Q1→Q3, 覆盖在小提琴中心)
  p <- p + geom_crossbar(
    data     = whisker_df,
    aes(y = y_median, ymin = y_q1, ymax = y_q3),
    width    = inner_box_width,
    fill     = inner_box_fill,
    color    = inner_box_color,
    linewidth = inner_box_linewidth,
    middle.linewidth = 0  # 不自动加粗中位数线 (用圆点替代)
  )

  # 4e. 中位数白色圆点
  p <- p + geom_point(
    data     = whisker_df,
    aes(x = !!sym(group_col), y = y_median),
    size     = median_size,
    color    = median_color,
    show.legend = FALSE
  )

  # ----- 分面 -----
  p <- p + facet_grid(
    cols = vars(!!sym(x_col)),
    scales = facet_scales,
    space  = facet_space
  )

  # ===========================================================================
  # 5. 叠加散点 (统一灰色)
  # ===========================================================================
  if (add_points) {
    p <- p + geom_jitter(
      shape       = point_shape,
      color       = point_color,
      size        = point_size,
      stroke      = point_linewidth,
      width       = point_jitter,
      height      = 0,
      alpha       = 0.5,
      show.legend = FALSE
    )
  }

  # ===========================================================================
  # 6. 双因素统计 + 按分面独立标注
  # ===========================================================================
  two_way_result <- NULL
  chosen_style <- "none"

  if (add_stats && n_inner >= 2) {

    # ----- 6a. 双因素分析 -----
    two_way_result <- auto_two_way_test(
      data, y_col, x_col, group_col,
      p_adjust = p_adjust
    )

    # 选择标注风格
    if (stat_style == "auto") {
      if (n_inner <= 3) {
        chosen_style <- "bracket"
      } else {
        chosen_style <- "cld"
      }
    } else {
      chosen_style <- stat_style
    }

    # ----- 6b. 交互显著 → 统一用 CLD (每分面独立字母) -----
    if (two_way_result$interaction_significant) {

      chosen_style <- "cld"  # 强制 CLD

      se <- two_way_result$simple_effects
      cld_all_df <- data.frame()

      for (lv in names(se)) {
        if (is.null(se[[lv]])) next
        se_df <- se[[lv]]
        pair_df <- se_df[se_df$group1 != "All", , drop = FALSE]
        if (nrow(pair_df) == 0) next

        cld_result <- generate_cld_from_pairs(pair_df, inner_groups)
        if (is.null(cld_result)) next

        cld_df <- data.frame(
          inner_group = inner_groups,
          x_group = lv,
          letter = sapply(inner_groups, function(g) cld_result[g]),
          stringsAsFactors = FALSE
        )
        names(cld_df)[1] <- group_col
        names(cld_df)[2] <- x_col
        cld_all_df <- rbind(cld_all_df, cld_df)
      }

      if (nrow(cld_all_df) > 0) {
        cld_all_df[[group_col]] <- factor(cld_all_df[[group_col]], levels = inner_groups)
        cld_all_df[[x_col]]     <- factor(cld_all_df[[x_col]], levels = x_groups)

        # 位置: whisker 上端 (97.5% 分位数)
        cld_pos_df <- whisker_df %>%
          select(!!sym(x_col), !!sym(group_col), y_upper) %>%
          rename(y_pos = y_upper)
        cld_pos_df[[group_col]] <- factor(cld_pos_df[[group_col]], levels = inner_groups)
        cld_pos_df[[x_col]]     <- factor(cld_pos_df[[x_col]], levels = x_groups)

        cld_all_df <- cld_all_df %>%
          left_join(cld_pos_df, by = setNames(c(x_col, group_col), c(x_col, group_col)))

        na_rows <- is.na(cld_all_df$y_pos)
        if (any(na_rows)) {
          warning(paste0("CLD位置缺失 (", sum(na_rows), " 个)"))
          cld_all_df <- cld_all_df[!na_rows, ]
        }

        p <- p + geom_text(
          data     = cld_all_df,
          aes(x = !!sym(group_col), y = y_pos, label = letter),
          vjust    = cld_vjust,
          size     = stat_textsize / .pt,
          fontface = cld_fontface,
          color    = "black",
          show.legend = FALSE
        )
      }

    } else {
      # ----- 6c. 交互不显著 → 只标注主效应 (共享标注) -----
      stat_result_full <- auto_stat_test(
        data, y_col, group_col,
        paired = paired,
        comparisons = comparisons,
        ref_group = ref_group,
        p_adjust = p_adjust
      )

      if (chosen_style == "bracket") {
        comp_list <- build_comparisons(stat_result_full, inner_groups, comparisons, ref_group)
        if (length(comp_list$pair_list) > 0) {
          p <- p + ggsignif::geom_signif(
            comparisons   = comp_list$pair_list,
            annotations   = comp_list$labels,
            tip_length    = stat_tip_len,
            step_increase = stat_step_increase,
            textsize      = stat_textsize / .pt,
            size          = stat_linewidth,
            color         = "black",
            vjust         = 0.3
          )
        }
      }

      if (chosen_style == "cld") {
        cld_result <- generate_cld(stat_result_full, inner_groups, p_adjust)
        if (!is.null(cld_result)) {
          cld_pos_df <- whisker_df %>%
            select(!!sym(x_col), !!sym(group_col), y_upper) %>%
            rename(y_pos = y_upper)
          cld_pos_df[[group_col]] <- factor(cld_pos_df[[group_col]], levels = inner_groups)
          cld_pos_df[[x_col]]     <- factor(cld_pos_df[[x_col]], levels = x_groups)

          cld_df <- expand.grid(
            inner_group = inner_groups,
            x_group = x_groups,
            stringsAsFactors = FALSE
          )
          names(cld_df)[1] <- group_col
          names(cld_df)[2] <- x_col
          cld_df$letter <- cld_result[cld_df[[group_col]]]
          cld_df[[group_col]] <- factor(cld_df[[group_col]], levels = inner_groups)
          cld_df[[x_col]]     <- factor(cld_df[[x_col]], levels = x_groups)

          cld_df <- cld_df %>%
            left_join(cld_pos_df, by = setNames(c(x_col, group_col), c(x_col, group_col)))

          na_rows <- is.na(cld_df$y_pos)
          if (any(na_rows)) {
            warning(paste0("CLD位置缺失 (", sum(na_rows), " 个)"))
            cld_df <- cld_df[!na_rows, ]
          }

          p <- p + geom_text(
            data     = cld_df,
            aes(x = !!sym(group_col), y = y_pos, label = letter),
            vjust    = cld_vjust,
            size     = stat_textsize / .pt,
            fontface = cld_fontface,
            color    = "black",
            show.legend = FALSE
          )
        }
      }
    }

    # ----- 总体检验 p 值 (双因素) -----
    if (show_overall_p && !is.null(two_way_result)) {
      tw <- two_way_result$two_way_results
      method_label <- if (two_way_result$method_used == "two_way_anova") {
        "Two-way ANOVA"
      } else {
        "Scheirer-Ray-Hare"
      }

      interaction_row <- tw[grepl(":", tw$effect), ]
      if (nrow(interaction_row) > 0) {
        p_val <- interaction_row$p_value[1]
        p_text <- format_p_label(p_val, style = "numeric")
        int_label <- paste0(method_label, " Interaction P", p_text)
        p <- p + annotate(
          "text", x = n_inner, y = Inf,
          label = int_label, hjust = 1, vjust = 2,
          size = stat_textsize / .pt, fontface = "plain", color = "black"
        )
      }
    }
  }

  # ===========================================================================
  # 7. 主题与标签
  # ===========================================================================
  p <- p + theme_F() +
    theme(
      panel.spacing = unit(0, "pt")
    ) +
    labs(x = x_label, y = y_label, title = title, fill = group_col)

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
  # 8. 输出
  # ===========================================================================
  save_plot_F(p, output_name, output_dir, width = width, height = height, dpi = dpi)

  if (output_stat_table && !is.null(two_way_result)) {
    # 双因素结果表
    write.table(two_way_result$two_way_results,
                file.path(output_dir, paste0(output_name, "_two_way.tsv")),
                sep = "\t", row.names = FALSE, quote = FALSE)
    cat("  Saved:", paste0(output_name, "_two_way.tsv"), "\n")

    # 简单主效应表
    if (!is.null(two_way_result$simple_effects)) {
      se_all <- do.call(rbind, two_way_result$simple_effects)
      write.table(se_all,
                  file.path(output_dir, paste0(output_name, "_simple_effects.tsv")),
                  sep = "\t", row.names = FALSE, quote = FALSE)
      cat("  Saved:", paste0(output_name, "_simple_effects.tsv"), "\n")
    }

    # CLD 表 (交互显著时按分面)
    if (two_way_result$interaction_significant && chosen_style == "cld") {
      se <- two_way_result$simple_effects
      cld_all_out <- data.frame()
      for (lv in names(se)) {
        if (is.null(se[[lv]])) next
        pair_df <- se[[lv]][se[[lv]]$group1 != "All", , drop = FALSE]
        if (nrow(pair_df) == 0) next
        cld_result <- generate_cld_from_pairs(pair_df, inner_groups)
        if (!is.null(cld_result)) {
          cld_out <- data.frame(
            facet = lv,
            group = inner_groups,
            CLD = sapply(inner_groups, function(g) cld_result[g]),
            stringsAsFactors = FALSE
          )
          cld_all_out <- rbind(cld_all_out, cld_out)
        }
      }
      if (nrow(cld_all_out) > 0) {
        write.table(cld_all_out, file.path(output_dir, paste0(output_name, "_cld.tsv")),
                    sep = "\t", row.names = FALSE, quote = FALSE)
        cat("  Saved:", paste0(output_name, "_cld.tsv"), "\n")
      }
    }
  }

  # 汇总表
  summary_df <- data %>%
    group_by(!!sym(x_col), !!sym(group_col)) %>%
    summarise(
      y_mean = mean(!!sym(y_col), na.rm = TRUE),
      y_sd   = sd(!!sym(y_col), na.rm = TRUE),
      y_se   = sd(!!sym(y_col), na.rm = TRUE) / sqrt(n()),
      y_n    = n(),
      .groups = "drop"
    )
  write.table(summary_df, file.path(output_dir, paste0(output_name, "_summary.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_summary.tsv"), "\n")

  if (output_assumption_log && !is.null(two_way_result)) {
    log_text <- format_two_way_log(two_way_result, y_col, x_col, group_col)
    log_text <- paste0(log_text, "\n\n[标注模式] ", chosen_style,
                       "\n[图尺寸] ", DEFAULT_WIDTH_CM, "×", DEFAULT_HEIGHT_CM, " cm",
                       "\n[小提琴宽度] ", violin_width,
                       "\n[内嵌箱线图宽度] ", inner_box_width,
                       "\n[小提琴缩放] ", violin_scale,
                       "\n[Y轴上限保底] data_max × ", y_upper_floor,
                       " = ", sprintf("%.2f", y_upper_floor_val))
    writeLines(log_text, file.path(output_dir, paste0(output_name, "_assumptions.txt")))
    cat("  Saved:", paste0(output_name, "_assumptions.txt"), "\n")
  }

  write.table(data, file.path(output_dir, paste0(output_name, "_data.tsv")),
              sep = "\t", row.names = FALSE, quote = FALSE)
  cat("  Saved:", paste0(output_name, "_data.tsv"), "\n")

  # 控制台摘要
  if (!is.null(two_way_result)) {
    cat("\n--- 双因素统计摘要 ---\n")
    cat("方法:", two_way_result$method_used, "\n")
    cat("交互显著:", if (two_way_result$interaction_significant) "是 ✓" else "否", "\n")
    print(two_way_result$two_way_results[, c("effect", "p_value", "significance")])
    if (!is.null(two_way_result$simple_effects)) {
      cat("\n--- 简单主效应 ---\n")
      for (lv in names(two_way_result$simple_effects)) {
        if (is.null(two_way_result$simple_effects[[lv]])) next
        cat(paste0("\n  [", x_col, " = ", lv, "]\n"))
        se_df <- two_way_result$simple_effects[[lv]]
        print(se_df[, c("test", "group1", "group2", "p_adjusted", "significance")])
      }
    }
  }

  cat(sprintf("\n[图尺寸] %.1f×%.1f cm (%.2f×%.2f inch)\n",
              DEFAULT_WIDTH_CM, DEFAULT_HEIGHT_CM, DEFAULT_WIDTH_IN, DEFAULT_HEIGHT_IN))
  cat(sprintf("[外分组] %s (%d 组): %s\n", x_col, n_x_groups, paste(x_groups, collapse=", ")))
  cat(sprintf("[内分组] %s (%d 组): %s\n", group_col, n_inner, paste(inner_groups, collapse=", ")))
  cat(sprintf("[Y轴上限] data_max=%.2f, 保底=%.2f (×%.1f)\n",
              data_y_max, y_upper_floor_val, y_upper_floor))
  cat("Fplot-B04 分组小提琴图 v0.1 完成 ✓\n")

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
# 辅助函数: 生成 CLD 字母 (Compact Letter Display) — 单因素版本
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


# =============================================================================
# 辅助函数: 从配对比较结果生成 CLD 字母 (用于按分面独立生成)
# =============================================================================
generate_cld_from_pairs <- function(pair_df, groups) {
  if (!requireNamespace("multcompView", quietly = TRUE)) {
    warning("multcompView 包未安装, 无法生成 CLD 字母标注")
    return(NULL)
  }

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
      if (g1 %in% groups && g2 %in% groups) {
        p_mat[g1, g2] <- p_val
        p_mat[g2, g1] <- p_val
      }
    }
  }
  diag(p_mat) <- 1

  cld_letters <- multcompView::multcompLetters(p_mat, compare = "<",
                                                threshold = ALPHA_LEVEL,
                                                Letters = c(letters, LETTERS),
                                                reversed = FALSE)

  return(cld_letters$Letters)
}

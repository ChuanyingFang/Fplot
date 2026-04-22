# =============================================================================
# Fplot-Z01: IMATE分析组合热图 v0.1
#
# 基于 run_all_r-Fv1.4 【49】IMATE分析组合热图
# 适配 Fplot 模块化架构 + Fv1.4 配色规范
#
# 功能:
#   环境-微生物相关性热图 (qcorrplot + geom_couple 连线)
#   左上三角: 环境因子间 pearson/spearman 相关性色块
#   连线: 环境因子→微生物属 (按分组着色, 线宽映射|r|, 颜色映射P值)
#   支持自动读取 xlsx 三sheet格式 (Annotation + genus + Env)
#   支持灵活的 cor_breaks / p_breaks 自定义
#
# 规格参数:
#   热图: HEAT_COLORS_RdBu 渐变, 灰色网格线 0.1pt
#   连线: curvature=0.15, 颜色=P值(红/蓝/灰), 粗细=|r|
#   标注: geom_mark 显著性标记 (sig.thres=0.05)
#   默认图宽: 8 inch, 默认图高: 7 inch
#
# 数据格式:
#   方式1 (xlsx三sheet): Annotation(genus,group) + genus(OTU+样本丰度) + Env(ID+环境因子)
#   方式2 (分离data.frame): env_data + genus_data + annotation
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/Fplot-Z01.R")
#
#   plot_imate(data_file = "datasample-imate.xlsx")
#   plot_imate(env_data = env_df, genus_data = genus_df, annotation = anno_df)
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(reshape2)
  library(linkET)
  library(psych)
  library(ggtext)
})

# ---- 常量 ----
DEFAULT_WIDTH_IN  <- 8
DEFAULT_HEIGHT_IN <- 7


# =============================================================================
# 辅助函数: 从 xlsx 三sheet 读取 IMATE 数据
# =============================================================================
read_imate_xlsx <- function(file,
                             annotation_sheet = "Annotation",
                             genus_sheet      = "genus",
                             env_sheet        = "Env") {

  # --- Annotation: genus→group 映射 ---
  anno <- readxl::read_xlsx(file, sheet = annotation_sheet)
  colnames(anno)[1:2] <- c("genus", "group")

  # --- genus: 行=属, 列=样本(OTU列=属名) → 转置为 行=样本, 列=属 ---
  genus_raw <- readxl::read_xlsx(file, sheet = genus_sheet)
  col1_name <- colnames(genus_raw)[1]
  genus_mat <- as.data.frame(t(genus_raw[, -1]))
  colnames(genus_mat) <- genus_raw[[1]]
  rownames(genus_mat) <- colnames(genus_raw)[-1]
  # 转为数值
  genus_mat[] <- lapply(genus_mat, as.numeric)

  # --- Env: 行=样本, 列=环境因子(ID列=样本名) ---
  env_raw <- readxl::read_xlsx(file, sheet = env_sheet)
  env_data <- as.data.frame(env_raw[, -1])
  colnames(env_data) <- colnames(env_raw)[-1]
  rownames(env_data) <- env_raw[[1]]
  # 转为数值
  env_data[] <- lapply(env_data, as.numeric)

  # 对齐样本
  common_samples <- intersect(rownames(env_data), rownames(genus_mat))
  if (length(common_samples) == 0) stop("No common samples between Env and genus!")
  env_data   <- env_data[common_samples, , drop = FALSE]
  genus_mat  <- genus_mat[common_samples, , drop = FALSE]

  cat("  read_imate_xlsx: ", nrow(env_data), " samples, ",
      ncol(env_data), " env vars, ", ncol(genus_mat), " genera, ",
      nrow(anno), " annotations\n", sep = "")

  return(list(env_data = env_data, genus_data = genus_mat, annotation = anno))
}


# =============================================================================
# 辅助函数: 计算 IMATE 相关性 (env × genus)
# =============================================================================
compute_imate_cor <- function(env_data, genus_data,
                               method = "pearson",
                               adjust = "fdr") {

  pp <- corr.test(env_data, genus_data, method = method, adjust = adjust)
  cor_mat    <- pp$r
  pvalue_mat <- pp$p

  # 整理为长格式
  df <- reshape2::melt(cor_mat, varnames = c("env", "genus"), value.name = "r") %>%
    mutate(p = reshape2::melt(pvalue_mat)[, 3])

  # 显著性符号
  df$p_signif <- symnum(df$p, corr = FALSE, na = FALSE,
                         cutpoints = c(0, 0.001, 0.01, 0.05, 0.1, 1),
                         symbols = c("***", "**", "*", "", " "))

  return(df)
}


# =============================================================================
# 辅助函数: 构造 IMATE 连线数据 (给 geom_couple)
# =============================================================================
build_cordata <- function(cor_df, annotation,
                           cor_breaks  = c(-Inf, 0, 0.4, Inf),
                           cor_labels  = c("< 0", "0 - 0.4", ">= 0.4"),
                           p_breaks    = c(-Inf, 0.01, 0.05, Inf),
                           p_labels    = c("< 0.01", "0.01 - 0.05", ">= 0.05")) {

  # 合并 annotation (genus → group)
  cordata <- cor_df %>%
    left_join(annotation, by = "genus") %>%
    select(group, env, r, p) %>%
    rename(spc = group) %>%
    mutate(
      rd = cut(r, breaks = cor_breaks, labels = cor_labels),
      pd = cut(p, breaks = p_breaks, labels = p_labels)
    )

  return(cordata)
}


# =============================================================================
# 主绘图函数: plot_imate()
# =============================================================================
plot_imate <- function(
    data_file        = NULL,
    env_data         = NULL,
    genus_data       = NULL,
    annotation       = NULL,
    # 相关性参数
    cor_method       = "spearman",      # 环境因子间相关性方法
    imate_method     = "pearson",       # env-genus 相关性方法
    p_adjust         = "fdr",           # P值校正方法
    sig_thres        = 0.05,            # 显著性阈值
    # 分组/连线参数
    cor_breaks       = c(-Inf, 0, 0.4, Inf),
    cor_labels       = c("< 0", "0 - 0.4", ">= 0.4"),
    p_breaks         = c(-Inf, 0.01, 0.05, Inf),
    p_labels         = c("< 0.01", "0.01 - 0.05", ">= 0.05"),
    # 连线外观
    curvature_val    = 0.15,
    nudge_x          = 0.2,
    label_fontface   = 2,
    label_size       = 3,
    mark_size        = 2.5,
    # 配色
    heatmap_colors   = HEAT_COLORS_RdBu,
    p_colors         = NULL,           # P值配色 (自动)
    cor_size_values  = c(0.5, 1, 2),  # 线宽映射
    # 输出
    output_dir       = NULL,
    output_name      = "imate_heatmap",
    width            = DEFAULT_WIDTH_IN,
    height           = DEFAULT_HEIGHT_IN,
    dpi              = OUTPUT_DPI,
    save_pdf         = TRUE,
    save_svg         = TRUE
) {

  # ---- 1. 读取/整理数据 ----
  if (!is.null(data_file)) {
    imate_data <- read_imate_xlsx(data_file)
    env_data   <- imate_data$env_data
    genus_data <- imate_data$genus_data
    annotation <- imate_data$annotation
  }

  stopifnot(!is.null(env_data), !is.null(genus_data), !is.null(annotation))

  # ---- 2. 计算 env × genus 相关性 ----
  cor_df  <- compute_imate_cor(env_data, genus_data,
                                method = imate_method, adjust = p_adjust)
  cordata <- build_cordata(cor_df, annotation,
                            cor_breaks = cor_breaks, cor_labels = cor_labels,
                            p_breaks = p_breaks, p_labels = p_labels)

  # ---- 3. 配色 ----
  # P值配色: 红(显著) / 蓝(中等) / 灰(不显著)
  if (is.null(p_colors)) {
    p_colors <- c(OE_COLOR, CR_COLORS[2], paste0(NEUTRAL_COLOR, "88"))
  }

  # ---- 4. 绘图 ----
  p <- qcorrplot(correlate(env_data, method = cor_method),
                  diag = FALSE, type = "upper") +
    geom_tile(color = "grey80", linewidth = 0.1) +
    geom_mark(size = mark_size, sig_level = sig_thres, sep = "\n") +
    geom_couple(aes(colour = pd, size = rd),
                data       = cordata,
                label.colour  = "black",
                curvature     = nice_curvature(curvature_val),
                nudge_x       = nudge_x,
                label.fontface = label_fontface,
                label.size    = label_size,
                drop          = TRUE) +
    scale_fill_gradientn(colors = heatmap_colors) +
    scale_size_manual(values = cor_size_values) +
    scale_colour_manual(values = p_colors) +
    guides(
      size   = guide_legend(title = "cor", override.aes = list(colour = "grey35"), order = 2),
      colour = guide_legend(title = "P_value", override.aes = list(size = 3), order = 1),
      fill   = guide_colorbar(title = paste0(cor_method, "'s r"), order = 3)
    ) +
    theme_F() +
    theme(
      plot.margin = unit(c(0, 0, 0, -1), units = "cm"),
      axis.text   = element_markdown(color = "black", size = 8),
      legend.key  = element_blank(),
      legend.position = "right"
    )

  # ---- 5. 保存 ----
  if (is.null(output_dir)) {
    timestamp   <- format(Sys.time(), "%Y%m%d_%H%M%S")
    output_dir  <- file.path(OUTPUT_ROOT, paste0("imate_", timestamp))
  }
  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  # PNG
  ggsave(file.path(output_dir, paste0(output_name, ".png")),
         p, width = width, height = height, dpi = dpi)
  cat("  Saved:", file.path(output_dir, paste0(output_name, ".png")), "\n")

  # PDF
  if (save_pdf) {
    ggsave(file.path(output_dir, paste0(output_name, ".pdf")),
           p, width = width, height = height, device = cairo_pdf)
    cat("  Saved:", file.path(output_dir, paste0(output_name, ".pdf")), "\n")
  }

  # SVG
  if (save_svg) {
    tryCatch({
      if (requireNamespace("svglite", quietly = TRUE)) {
        svglite::svglite(file.path(output_dir, paste0(output_name, ".svg")),
                          width = width, height = height)
        print(p)
        dev.off()
      } else {
        ggsave(file.path(output_dir, paste0(output_name, ".svg")),
               p, width = width, height = height)
      }
      cat("  Saved:", file.path(output_dir, paste0(output_name, ".svg")), "\n")
    }, error = function(e) message("  SVG unavailable: ", e$message))
  }

  return(invisible(p))
}

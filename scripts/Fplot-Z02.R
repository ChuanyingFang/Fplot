# =============================================================================
# Fplot-Z02: 热图 v0.1
#
# 基于 run_all_r-Fv1.4 【43】热图
# 适配 Fplot 模块化架构 + Fv1.4 配色规范
#
# 功能:
#   相关性热图 (R值色块 + P值显著性标注 + 可选分面分组)
#   支持 xlsx 双sheet格式 (R + p) 或 分离 data.frame
#   geom_tile 色块 + geom_point 方块点(大小映射|r|) + geom_text 显著性标记
#   可选 facet_grid 行分组分面 (switch="y" 左侧行标签)
#   支持自定义列名重命名 (rename_cols)
#   支持自定义行分组 (row_groups)
#
# 规格参数:
#   色块: 白底灰边 (grey80, 0.1pt)
#   点: shape=22 方块, size 映射 |Rvalue|
#   显著性: *** / ** / * / . / " " (白色文字)
#   配色: HEAT_COLORS_RdBu (红蓝渐变, 中心=0)
#   X轴: 顶部, 45度倾斜
#   默认图宽: 10 inch, 默认图高: 14 inch
#
# 数据格式:
#   方式1 (xlsx双sheet): R(ID+相关系数) + p(ID+P值), 行名=变量, 列名=环境因子
#   方式2 (分离data.frame): r_df + p_df
#
# 调用方式:
#   source("config/global_settings.R")
#   source("scripts/Fplot-Z02.R")
#
#   plot_heatmap(data_file = "datasample-heatmap.xlsx")
#   plot_heatmap(r_df = R, p_df = P, row_groups = groups)
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readxl)
  library(stringr)
})

# ---- 常量 ----
DEFAULT_WIDTH_IN  <- 10
DEFAULT_HEIGHT_IN <- 14


# =============================================================================
# 辅助函数: 从 xlsx 双sheet读取热图数据
# =============================================================================
read_heatmap_xlsx <- function(file,
                                r_sheet = "R",
                                p_sheet = "p") {

  r_raw <- read_xlsx(file, sheet = r_sheet)
  p_raw <- read_xlsx(file, sheet = p_sheet)

  # 长格式化 R
  r_long <- r_raw %>%
    pivot_longer(-1, names_to = "name", values_to = "Rvalue")
  colnames(r_long)[1] <- "ID"

  # 长格式化 p
  p_long <- p_raw %>%
    pivot_longer(-1, names_to = "name", values_to = "Pvalue")
  colnames(p_long)[1] <- "ID"

  # 合并
  df <- r_long %>%
    left_join(p_long, by = c("ID", "name")) %>%
    mutate(
      p_signif = as.character(symnum(Pvalue, corr = FALSE, na = FALSE,
                         cutpoints = c(0, 0.001, 0.01, 0.05, 0.1, 1),
                         symbols = c("***", "**", "*", ".", " ")))
    )

  cat("  read_heatmap_xlsx: ", length(unique(df$ID)), " rows x ",
      length(unique(df$name)), " cols\n", sep = "")

  return(df)
}


# =============================================================================
# 辅助函数: 自动推断行分组 (基于ID的行号范围)
# =============================================================================
auto_detect_row_groups <- function(ids) {
  n <- length(ids)
  # 基于关键词自动分组
  groups <- rep(NA_character_, n)
  for (i in seq_along(ids)) {
    id <- tolower(ids[i])
    if (grepl("bacter", id) && grepl("total|richness", id)) {
      groups[i] <- "Bacterial\ntotal"
    } else if (grepl("fung", id) && grepl("total|richness", id)) {
      groups[i] <- "Fungal\ntotal"
    } else if (grepl("protist", id) && grepl("total|richness", id)) {
      groups[i] <- "Protistan\ntotal"
    } else if (grepl("bacter|proteob|firmic|actino|acidob|bactero|chlorof|verruco|plancto|nitrosp|gemmat|chlamyd|delta|alpha|beta|gamma", id) &&
               !grepl("total|richness|fung|protist", id)) {
      groups[i] <- "Bacterial\nphyla"
    } else if (grepl("ascomyc|basidio|mortier|fung|mycota|am\\.fung", id) &&
               !grepl("total|richness|protist", id)) {
      groups[i] <- "Fungal\nphyla"
    } else if (grepl("pathogen|saprotroph|sapro", id)) {
      groups[i] <- "Fungal\nguilds"
    } else if (grepl("cercozo|cilioph|conosa|lobosa|ochrophy", id)) {
      groups[i] <- "Protistan\nlineages"
    } else if (grepl("consumer|phototroph|parasite", id)) {
      groups[i] <- "Protistan\ntrophic\ngroups"
    } else {
      groups[i] <- " "
    }
  }
  return(groups)
}


# =============================================================================
# 主绘图函数: plot_heatmap()
# =============================================================================
plot_heatmap <- function(
    data_file        = NULL,
    r_df             = NULL,
    p_df             = NULL,
    # 行分组
    row_groups       = NULL,           # 命名向量: names=ID, values=分组标签
    auto_group       = FALSE,          # 自动推断行分组
    # 列名重命名
    rename_cols      = NULL,           # 命名向量: names=旧名, values=新名
    # 显著性
    sig_cutpoints    = c(0, 0.001, 0.01, 0.05, 0.1, 1),
    sig_symbols      = c("***", "**", "*", ".", " "),
    # 配色
    heatmap_colors   = HEAT_COLORS_RdBu,
    r_limits         = NULL,           # c(min, max) 限制色标范围
    # 外观
    tile_color       = "grey80",
    tile_linewidth   = 0.1,
    point_shape      = 22,             # 方块
    point_min_size   = 1,
    point_max_size   = 5,
    text_color       = "white",
    text_size        = 3,
    # 分面
    facet_switch     = "y",            # "y"=左侧行标签, NULL=不分面
    facet_spacing_y  = unit(0, "cm"),
    # 坐标轴
    x_text_angle     = 45,
    x_text_hjust     = 0,
    x_text_vjust     = 1,
    x_position       = "top",
    y_position       = "left",
    # colorbar
    barwidth         = unit(0.5, "cm"),
    barheight        = unit(20, "cm"),
    # 输出
    output_dir       = NULL,
    output_name      = "heatmap",
    width            = DEFAULT_WIDTH_IN,
    height           = DEFAULT_HEIGHT_IN,
    dpi              = OUTPUT_DPI,
    save_pdf         = TRUE,
    save_svg         = TRUE
) {

  # ---- 1. 读取/整理数据 ----
  if (!is.null(data_file)) {
    df <- read_heatmap_xlsx(data_file)
  } else {
    stopifnot(!is.null(r_df), !is.null(p_df))
    r_long <- r_df %>% pivot_longer(-1, names_to = "name", values_to = "Rvalue")
    colnames(r_long)[1] <- "ID"
    p_long <- p_df %>% pivot_longer(-1, names_to = "name", values_to = "Pvalue")
    colnames(p_long)[1] <- "ID"
    df <- r_long %>%
      left_join(p_long, by = c("ID", "name")) %>%
      mutate(p_signif = as.character(symnum(Pvalue, corr = FALSE, na = FALSE,
                                cutpoints = sig_cutpoints, symbols = sig_symbols)))
  }

  # ---- 2. 列名重命名 ----
  if (!is.null(rename_cols)) {
    df$name <- str_replace_all(df$name, rename_cols)
    df$ID   <- str_replace_all(df$ID, rename_cols)
  }

  # ---- 3. 行分组 ----
  if (is.null(row_groups) && auto_group) {
    ids <- unique(df$ID)
    groups <- auto_detect_row_groups(ids)
    row_groups <- setNames(groups, ids)
  }

  if (!is.null(row_groups)) {
    # row_groups 可以是命名向量, 也可以是 data.frame
    if (is.data.frame(row_groups)) {
      df <- df %>% left_join(row_groups, by = "ID")
    } else {
      group_df <- data.frame(ID = names(row_groups), group = as.character(row_groups),
                              stringsAsFactors = FALSE)
      df <- df %>% left_join(group_df, by = "ID")
    }
  } else {
    df$group <- " "
  }

  # ---- 4. 因子排序 ----
  # 行: 保持原始顺序, 反转 (第一行在顶部)
  id_levels <- df$ID %>% unique() %>% rev()
  df$ID <- factor(df$ID, levels = id_levels)

  # 分组: 保持原始出现顺序
  group_levels <- df$group %>% unique()
  df$group <- factor(df$group, levels = group_levels)

  # 列: 保持原始出现顺序
  name_levels <- df$name %>% unique()
  df$name <- factor(df$name, levels = name_levels)

  # ---- 5. 配色范围 ----
  if (is.null(r_limits)) {
    r_range <- range(df$Rvalue, na.rm = TRUE)
    r_limits <- c(-max(abs(r_range)), max(abs(r_range)))  # 对称
  }

  # ---- 6. 绘图 ----
  p <- ggplot(df, aes(x = name, y = ID, color = Rvalue, fill = Rvalue)) +
    geom_tile(color = tile_color, fill = "white", linewidth = tile_linewidth) +
    geom_point(aes(size = abs(Rvalue)), shape = point_shape) +
    geom_text(aes(label = p_signif), size = text_size, color = text_color,
              hjust = 0.5, vjust = 0.7, family = FONT_FAMILY)

  # 分面
  if (!is.null(facet_switch) && any(df$group != " ")) {
    p <- p + facet_grid(vars(group), scales = "free_y", switch = facet_switch)
  }

  p <- p +
    labs(x = NULL, y = NULL, color = NULL, fill = NULL) +
    scale_color_gradientn(colors = heatmap_colors, limits = r_limits) +
    scale_fill_gradientn(colors = heatmap_colors, limits = r_limits) +
    scale_size_continuous(range = c(point_min_size, point_max_size), guide = "none") +
    scale_y_discrete(expand = c(0, 0), position = y_position) +
    scale_x_discrete(expand = c(0, 0), position = x_position) +
    theme_F() +
    theme(
      axis.text.x    = element_text(angle = x_text_angle, hjust = x_text_hjust,
                                     vjust = x_text_vjust, size = 8),
      axis.text.y    = element_text(size = 8),
      axis.ticks     = element_blank(),
      strip.placement = "outside",
      panel.spacing.y = facet_spacing_y,
      strip.text.y   = element_text(size = 9, family = FONT_FAMILY),
      legend.key     = element_blank()
    ) +
    guides(
      fill  = guide_colorbar(direction = "vertical", reverse = FALSE,
                               barwidth = barwidth, barheight = barheight),
      color = guide_colorbar(direction = "vertical", reverse = FALSE,
                               barwidth = barwidth, barheight = barheight)
    )

  # ---- 7. 保存 ----
  if (is.null(output_dir)) {
    timestamp  <- format(Sys.time(), "%Y%m%d_%H%M%S")
    output_dir <- file.path(OUTPUT_ROOT, paste0("heatmap_", timestamp))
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

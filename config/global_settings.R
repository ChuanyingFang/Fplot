# =============================================================================
# Fplot-B01 全局设置 v1.0
# 所有绘图脚本 source 此文件以获得统一规范
# 基于 Fv1.4 规范体系，适配模块化架构
# =============================================================================

# ---------- 加载基础包 (ggplot2 依赖 grid, 提供 unit/margin) ----------
library(ggplot2)

# ---------- 推断 Fplot 根目录 ----------
# 无论从哪个脚本 source 此文件，都能正确定位根目录
FPLOT_ROOT <- tryCatch({
  # 优先从 source 文件路径推断
  sf <- sys.frame(1)$ofile
  if (!is.null(sf)) {
    normalizePath(dirname(dirname(sf)))
  } else {
    # 回退1: 检查当前工作目录是否为 Fplot 根目录
    cwd <- normalizePath(".")
    if (file.exists(file.path(cwd, "config", "global_settings.R"))) {
      cwd
    # 回退2: 向上查找 Fplot 根目录 (从脚本所在目录向上搜索)
    } else {
      # 尝试从已加载脚本的调用栈中查找
      found <- NULL
      for (i in seq_len(sys.nframe())) {
        frame_file <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
        if (!is.null(frame_file)) {
          candidate <- normalizePath(dirname(dirname(frame_file)))
          if (file.exists(file.path(candidate, "config", "global_settings.R"))) {
            found <- candidate
            break
          }
        }
      }
      if (!is.null(found)) found else cwd
    }
  }
}, error = function(e) normalizePath("."))

# ---------- 输出规范 ----------
OUTPUT_DPI      <- 300
OUTPUT_FORMATS  <- c("PNG", "PDF", "SVG")
OUTPUT_WIDTH    <- 8            # 默认图宽 (inch)
OUTPUT_HEIGHT   <- 6            # 默认图高 (inch)

# ---------- 字体规范 (Fv1.4: Arial 全局) ----------
FONT_FAMILY     <- "Arial"
FONT_FAMILY_ALT <- "Times"
FONT_SIZE_BASE  <- 8            # Fv1.4: 8pt 基础
FONT_SIZE_AXIS  <- 9            # Fv1.4: 9pt 坐标轴标签
FONT_SIZE_TICK  <- 8            # Fv1.4: 8pt 刻度标签
FONT_SIZE_LEGEND <- 8           # Fv1.4: 8pt 图例
FONT_SIZE_TITLE <- 9            # Fv1.4: 9pt 标题 (bold)
FONT_SIZE_ANNOT <- 7            # 标注 (统计标记等)

# ---------- 线条/点规范 (Fv1.4) ----------
LINE_WIDTH      <- 1.5          # 主线条 1.5pt (Fv1.4: 4-3-6)
AXIS_LINE_WIDTH <- 0.5          # 坐标轴线 0.5pt (Fv1.4: 4-4-2)
BORDER_WIDTH    <- 0.25         # Box/Bar 边框 1/4pt (Fv1.4: 4-4-4)
ERRORBAR_WIDTH  <- 0.25         # Error bar 1/4pt (Fv1.4: 4-4-5)
TICK_LENGTH     <- unit(2, "pt") # Fv1.4: 2pt 刻度长度
POINT_SIZE      <- 2.5

# ---------- 边距 ----------
PLOT_MARGIN     <- margin(5, 5, 5, 5, "pt")

# ---------- 特殊标识配色 (Fv1.4) ----------
OE_COLOR        <- "#B2182B"    # OE 深红
CR_COLOR        <- "#2166AC"    # CR 深蓝
NEUTRAL_COLOR   <- "#999999"    # 中性组 (mock/WT/control)

# ---------- 路径 ----------
OUTPUT_ROOT     <- file.path(FPLOT_ROOT, "output")

# ---------- 加载子配置 ----------
source(file.path(FPLOT_ROOT, "config", "color_palettes.R"), encoding = "UTF-8")
source(file.path(FPLOT_ROOT, "config", "theme_F.R"), encoding = "UTF-8")
source(file.path(FPLOT_ROOT, "config", "stat_settings.R"), encoding = "UTF-8")

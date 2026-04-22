# =============================================================================
# Fplot-B01 色板定义 v1.0
# 基于 Fv1.4 规范配色系统，适配模块化架构
# OE → 红色系 | CR → 蓝色系 | 中性组 → 灰色
# =============================================================================

# --- Fv1.4 OE/CR 专用色阶 ---
OE_COLORS <- c("#FDDBC7", "#F4A582", "#D6604D", "#B2182B")  # 浅→深红
CR_COLORS <- c("#D1E5F0", "#92C5DE", "#4393C3", "#2166AC")  # 浅→深蓝

# --- 序列色板 (Fv1.4 seq_6 完整版) ---
SEQ_6 <- c("#B2182B", "#D6604D", "#F4A582", "#D1E5F0", "#92C5DE", "#2166AC")

# --- 活跃色板 (OE/CR混合渐变) ---
ACTIVE_PALETTE <- c("#2166AC", "#67A9CF", "#D1E5F0", "#FDDBC7", "#F4A582", "#D6604D", "#B2182B")

# --- 热图配色 (Fv1.4) ---
HEAT_COLORS_RdBu   <- rev(RColorBrewer::brewer.pal(11, "RdBu"))
HEAT_COLORS_RdYlBu <- rev(RColorBrewer::brewer.pal(11, "RdYlBu"))
HEAT_COLORS_PuOr   <- rev(RColorBrewer::brewer.pal(11, "PuOr"))
HEAT_COLORS_Abundance <- RColorBrewer::brewer.pal(9, "YlOrRd")

# --- 火山图配色 ---
VOLCANO_UP   <- "#B2182B"   # 上调 → 红
VOLCANO_DOWN <- "#2166AC"   # 下调 → 蓝
VOLCANO_NS   <- "#CCCCCC"   # 不显著 → 灰

# =============================================================================
# Fv1.4 自动配色函数：OE/CR 识别 + 中性组处理
# =============================================================================

NEUTRAL_PATTERNS <- c("mock", "^wt$", "wild\\s*type", "wild-type", "\\bcon\\b", "control")
OE_PATTERNS <- c("^oe$", "oe\\d*", "overexpression", "over-express", "overexpress",
                 "\\boe_", "_oe$", "ox$", "\\bovex\\b", "upregulated", "up_regulated", "\\bup\\b$")
CR_PATTERNS <- c("^cr$", "^ko$", "crispr", "knockout", "knock.out", "knock_down",
                 "knockdown", "kd$", "_ko$", "\\bcr_", "\\bko_", "edited$", "edit",
                 "mutant$", "\\bmut\\b", "KO$", "CRISPR", "Cas9", "cas9")

is_neutral_label <- function(label) {
  label_low <- tolower(trimws(label))
  any(sapply(NEUTRAL_PATTERNS, function(pat) grepl(pat, label_low, perl = TRUE)))
}

is_oe_label <- function(label) {
  label_low <- tolower(trimws(label))
  any(sapply(OE_PATTERNS, function(pat) grepl(pat, label_low, perl = TRUE)))
}

is_cr_label <- function(label) {
  label_low <- tolower(trimws(label))
  any(sapply(CR_PATTERNS, function(pat) grepl(pat, label_low, perl = TRUE)))
}

#' 自动分配分组颜色 (Fv1.4 核心配色逻辑)
#' @param group_labels 字符向量，分组标签
#' @return 命名字符向量，颜色值
assign_group_colors <- function(group_labels) {
  n <- length(group_labels)
  neutral_flags <- sapply(group_labels, is_neutral_label)
  oe_flags     <- sapply(group_labels, is_oe_label)
  cr_flags     <- sapply(group_labels, is_cr_label)

  n_neutral <- sum(neutral_flags)
  n_oe      <- sum(oe_flags)
  n_cr      <- sum(cr_flags)
  n_other   <- n - n_neutral - n_oe - n_cr

  colors <- character(n)
  names(colors) <- group_labels

  if (n > 0) {
    # OE 组 → 红色系
    if (n_oe > 0) {
      idx_oe <- round(seq(1, length(OE_COLORS), length.out = n_oe))
      colors[oe_flags] <- OE_COLORS[idx_oe]
    }
    # CR 组 → 蓝色系
    if (n_cr > 0) {
      idx_cr <- round(seq(1, length(CR_COLORS), length.out = n_cr))
      colors[cr_flags] <- CR_COLORS[idx_cr]
    }
    # 其他组 → 活跃色板
    other_flags <- !neutral_flags & !oe_flags & !cr_flags
    if (n_other > 0) {
      if (n_other <= length(ACTIVE_PALETTE)) {
        idx <- round(seq(1, length(ACTIVE_PALETTE), length.out = n_other))
        colors[other_flags] <- ACTIVE_PALETTE[idx]
      } else {
        colors[other_flags] <- rep(ACTIVE_PALETTE, length.out = n_other)[1:n_other]
      }
    }
    # 中性组 → 灰色
    if (n_neutral > 0) {
      colors[neutral_flags] <- NEUTRAL_COLOR
    }
  }
  return(colors)
}

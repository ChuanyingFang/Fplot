# =============================================================================
# Fplot-B01 统计全局参数 v1.0
# =============================================================================

# ---------- 显著性阈值 ----------
ALPHA_LEVEL       <- 0.05
P_CUTOFF_VOLCANO  <- 0.05
FC_CUTOFF_VOLCANO <- 1.0

# ---------- 多重校正方法 ----------
# "holm", "hochberg", "hommel", "bonferroni", "BH", "BY", "fdr", "none"
P_ADJUST_METHOD   <- "BH"

# ---------- 正态性检验 ----------
NORMALITY_TEST    <- "shapiro"    # Shapiro-Wilk (n < 5000)
NORMALITY_ALPHA   <- 0.05

# ---------- 方差齐性检验 ----------
VARIANCE_TEST     <- "levene"     # Levene (car::leveneTest)

# ---------- 效应量 ----------
EFFECT_SIZE       <- TRUE

# ---------- 统计标注样式 ----------
STAT_LABEL_STYLE  <- "asterisk"   # "asterisk" | "numeric" | "bracket"

# ---------- 置信区间 ----------
CI_LEVEL          <- 0.95

# ---------- 自动降级 ----------
AUTO_DOWNGRADE    <- TRUE

# =============================================================================
# Fplot 统计工具函数库 v1.1
# 供所有绘图脚本调用，不直接出图
# 检验逻辑：前提诊断 → 自动选方法 → 执行 → 效应量 → 格式化标注
# v1.1 变更 (vs v1.0):
#   1. 新增 auto_two_way_test(): 双因素分析 (Two-way ANOVA / Scheirer-Ray-Hare)
#   2. 新增 simple_main_effects(): 简单主效应拆分 (交互显著时按分面水平做单因素)
#   3. 新增 partial_eta_squared(): 偏 Eta-squared (双因素效应量)
#   4. 新增 format_two_way_log(): 双因素诊断报告格式化
# =============================================================================

# ---- 依赖包 ----
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(car)
  library(rstatix)
  if (requireNamespace("FSA", quietly = TRUE)) library(FSA)
  if (requireNamespace("nortest", quietly = TRUE)) library(nortest)
})

# ===========================================
# 1. 前提诊断
# ===========================================

#' 检验单组正态性 (Shapiro-Wilk / Anderson-Darling)
check_normality <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) return(list(test = "none", statistic = NA, p_value = NA, is_normal = TRUE))

  if (n < 5000) {
    res <- shapiro.test(x)
    test_name <- "Shapiro-Wilk"
  } else {
    if (!requireNamespace("nortest", quietly = TRUE)) {
      warning("nortest package not installed; falling back to Shapiro-Wilk (may be inaccurate for n>=5000)")
      res <- shapiro.test(x)
      test_name <- "Shapiro-Wilk"
    } else {
      res <- nortest::ad.test(x)
      test_name <- "Anderson-Darling"
    }
  }
  list(test = test_name, statistic = res$statistic,
       p_value = res$p.value, is_normal = res$p.value > NORMALITY_ALPHA)
}

#' 检验方差齐性 (Levene / Bartlett / Fligner)
check_homogeneity <- function(data, value_col, group_col) {
  formula_str <- paste(value_col, "~", group_col)

  if (VARIANCE_TEST == "levene") {
    res <- car::leveneTest(as.formula(formula_str), data = data)
    list(test = "Levene", statistic = res$`F value`[1],
         p_value = res$`Pr(>F)`[1],
         is_homogeneous = res$`Pr(>F)`[1] > ALPHA_LEVEL)
  } else if (VARIANCE_TEST == "bartlett") {
    res <- bartlett.test(as.formula(formula_str), data = data)
    list(test = "Bartlett", statistic = res$statistic,
         p_value = res$p.value,
         is_homogeneous = res$p.value > ALPHA_LEVEL)
  } else {
    res <- fligner.test(as.formula(formula_str), data = data)
    list(test = "Fligner-Killeen", statistic = res$statistic,
         p_value = res$p.value,
         is_homogeneous = res$p.value > ALPHA_LEVEL)
  }
}

#' 综合前提诊断 (单因素)
check_assumptions <- function(data, value_col, group_col) {
  groups <- split(data[[value_col]], data[[group_col]])
  norm_results <- lapply(groups, check_normality)
  homo_result  <- check_homogeneity(data, value_col, group_col)

  all_normal    <- all(sapply(norm_results, `[[`, "is_normal"))
  parametric_ok <- all_normal && homo_result$is_homogeneous

  list(normality = norm_results, homogeneity = homo_result,
       parametric_ok = parametric_ok)
}

#' 综合前提诊断 (双因素: 按两因子交叉分组的残差正态性 + 方差齐性)
check_assumptions_two_way <- function(data, value_col, factor_a, factor_b) {
  # 残差正态性: 拟合完整模型后检查残差
  formula_str <- paste(value_col, "~", factor_a, "*", factor_b)
  aov_full <- aov(as.formula(formula_str), data = data)
  resid_vec <- residuals(aov_full)

  n_resid <- length(resid_vec)
  if (n_resid < 3) {
    norm_result <- list(test = "none", statistic = NA, p_value = NA, is_normal = TRUE)
  } else if (n_resid < 5000) {
    sw <- shapiro.test(resid_vec)
    norm_result <- list(test = "Shapiro-Wilk (residuals)", statistic = sw$statistic,
                        p_value = sw$p.value, is_normal = sw$p.value > NORMALITY_ALPHA)
  } else {
    if (requireNamespace("nortest", quietly = TRUE)) {
      ad <- nortest::ad.test(resid_vec)
      norm_result <- list(test = "Anderson-Darling (residuals)", statistic = ad$statistic,
                          p_value = ad$p.value, is_normal = ad$p.value > NORMALITY_ALPHA)
    } else {
      sw <- shapiro.test(resid_vec)
      norm_result <- list(test = "Shapiro-Wilk (residuals)", statistic = sw$statistic,
                          p_value = sw$p.value, is_normal = sw$p.value > NORMALITY_ALPHA)
    }
  }

  # 方差齐性: Levene 检验按两因子交叉分组
  data$.cell <- interaction(data[[factor_a]], data[[factor_b]], drop = TRUE)
  homo_result <- check_homogeneity(data, value_col, ".cell")
  data$.cell <- NULL

  parametric_ok <- norm_result$is_normal && homo_result$is_homogeneous

  list(normality = norm_result, homogeneity = homo_result,
       parametric_ok = parametric_ok)
}

# ===========================================
# 2. 效应量
# ===========================================

#' Cohen's d (两组)
cohens_d <- function(x, y) {
  x <- x[!is.na(x)]; y <- y[!is.na(y)]
  nx <- length(x); ny <- length(y)
  mx <- mean(x); my <- mean(y)
  s_pooled <- sqrt(((nx - 1) * var(x) + (ny - 1) * var(y)) / (nx + ny - 2))
  d <- (mx - my) / s_pooled
  se <- sqrt((nx + ny) / (nx * ny) + d^2 / (2 * (nx + ny)))
  magnitude <- ifelse(abs(d) < 0.2, "negligible",
               ifelse(abs(d) < 0.5, "small",
               ifelse(abs(d) < 0.8, "medium", "large")))
  list(d = d, CI_lower = d - 1.96 * se, CI_upper = d + 1.96 * se, magnitude = magnitude)
}

#' Eta-squared (ANOVA)
eta_squared <- function(aov_result) {
  ss <- summary(aov_result)[[1]]
  ss_between <- ss[1, "Sum Sq"]
  ss_total   <- sum(ss[, "Sum Sq"])
  eta2 <- ss_between / ss_total
  magnitude <- ifelse(eta2 < 0.01, "negligible",
               ifelse(eta2 < 0.06, "small",
               ifelse(eta2 < 0.14, "medium", "large")))
  list(eta2 = eta2, magnitude = magnitude)
}

#' 偏 Eta-squared (双因素 ANOVA 各主效应/交互效应)
partial_eta_squared <- function(aov_result) {
  ss <- summary(aov_result)[[1]]
  # ss 行: factor_a, factor_b, interaction, Residuals
  n_rows <- nrow(ss)
  results <- list()

  for (i in 1:(n_rows - 1)) {
    ss_effect  <- ss[i, "Sum Sq"]
    ss_error   <- ss[n_rows, "Sum Sq"]
    petasq     <- ss_effect / (ss_effect + ss_error)
    magnitude  <- ifelse(petasq < 0.01, "negligible",
                  ifelse(petasq < 0.06, "small",
                  ifelse(petasq < 0.14, "medium", "large")))
    row_name   <- rownames(ss)[i]
    results[[row_name]] <- list(partial_eta2 = petasq, magnitude = magnitude)
  }
  results
}

# ===========================================
# 3. 自动统计检验
# ===========================================

#' 自动选择并执行组间差异检验
#' @param data 数据框
#' @param value_col 数值列名
#' @param group_col 分组列名
#' @param paired 是否配对
#' @param comparisons 比较方式: "auto"/"all_pairs"/"vs_ref"/自定义列表
#' @param ref_group 参照组 (vs_ref 时)
#' @param p_adjust 多重校正方法
#' @return list(stat_results, assumptions, method_used, comparisons_made)
auto_stat_test <- function(data, value_col, group_col,
                           paired = FALSE,
                           comparisons = "auto",
                           ref_group = NULL,
                           p_adjust = P_ADJUST_METHOD) {
  groups <- unique(data[[group_col]])
  n_groups <- length(groups)

  # Step 1: 前提诊断
  assumptions <- check_assumptions(data, value_col, group_col)

  # Step 2: 选择检验方法
  if (assumptions$parametric_ok && !paired) {
    if (n_groups == 2) {
      method <- "t_test"
    } else {
      method <- "anova"
    }
  } else if (paired) {
    if (assumptions$parametric_ok) {
      method <- "paired_t"
    } else {
      method <- "wilcox_signed"
    }
  } else {
    if (n_groups == 2) {
      method <- "wilcox"
    } else {
      method <- "kruskal"
    }
  }

  # Step 3: 执行检验
  stat_results <- list()

  if (method == "t_test") {
    g1 <- data[[value_col]][data[[group_col]] == groups[1]]
    g2 <- data[[value_col]][data[[group_col]] == groups[2]]
    # Welch t-test (不假设等方差，更稳健)
    res <- t.test(g1, g2, var.equal = FALSE)
    eff <- cohens_d(g1, g2)
    stat_results <- data.frame(
      test = "Welch t-test", group1 = groups[1], group2 = groups[2],
      statistic = res$statistic, df = res$parameter,
      p_value = res$p.value, p_adjusted = res$p.value,
      significance = format_p_label(res$p.value),
      effect_size = eff$d, effect_magnitude = eff$magnitude
    )
  } else if (method == "anova") {
    aov_res <- aov(as.formula(paste(value_col, "~", group_col)), data = data)
    aov_summary <- summary(aov_res)[[1]]
    eff <- eta_squared(aov_res)

    # 事后 Tukey HSD
    tukey <- TukeyHSD(aov_res)
    tukey_df <- as.data.frame(tukey[[group_col]])
    comparisons_df <- data.frame(
      test = "ANOVA + Tukey HSD",
      group1 = sapply(strsplit(rownames(tukey_df), "-"), `[`, 1),
      group2 = sapply(strsplit(rownames(tukey_df), "-"), `[`, 2),
      statistic = aov_summary[1, "F value"],
      df = aov_summary[1, "Df"],
      p_value = tukey_df[, "p adj"],
      p_adjusted = tukey_df[, "p adj"],
      significance = sapply(tukey_df[, "p adj"], format_p_label),
      effect_size = eff$eta2,
      effect_magnitude = eff$magnitude,
      stringsAsFactors = FALSE
    )
    # 添加 ANOVA 总检验行
    anova_overall <- data.frame(
      test = "ANOVA (overall)",
      group1 = "All", group2 = "All",
      statistic = aov_summary[1, "F value"],
      df = aov_summary[1, "Df"],
      p_value = aov_summary[1, "Pr(>F)"],
      p_adjusted = NA,
      significance = format_p_label(aov_summary[1, "Pr(>F)"]),
      effect_size = eff$eta2,
      effect_magnitude = eff$magnitude,
      stringsAsFactors = FALSE
    )
    stat_results <- rbind(anova_overall, comparisons_df)
  } else if (method == "wilcox") {
    g1 <- data[[value_col]][data[[group_col]] == groups[1]]
    g2 <- data[[value_col]][data[[group_col]] == groups[2]]
    res <- wilcox.test(g1, g2, exact = FALSE, correct = TRUE)
    eff <- cohens_d(g1, g2)
    stat_results <- data.frame(
      test = "Wilcoxon rank sum", group1 = groups[1], group2 = groups[2],
      statistic = res$statistic, df = NA,
      p_value = res$p.value, p_adjusted = res$p.value,
      significance = format_p_label(res$p.value),
      effect_size = eff$d, effect_magnitude = eff$magnitude
    )
  } else if (method == "kruskal") {
    kw_res <- kruskal.test(as.formula(paste(value_col, "~", group_col)), data = data)

    # Dunn 后续检验 (rstatix)
    dunn_res <- rstatix::dunn_test(data, as.formula(paste(value_col, "~", group_col)),
                                    p.adjust.method = p_adjust)
    dunn_df <- as.data.frame(dunn_res)

    comparisons_df <- data.frame(
      test = "Kruskal-Wallis + Dunn",
      group1 = dunn_df$group1,
      group2 = dunn_df$group2,
      statistic = dunn_df$statistic,  # Dunn Z 统计量
      df = NA_real_,
      p_value = dunn_df$p,
      p_adjusted = dunn_df$p.adj,
      significance = sapply(dunn_df$p.adj, format_p_label),
      effect_size = NA_real_,
      effect_magnitude = NA_character_,
      stringsAsFactors = FALSE
    )
    # 添加 KW 总检验行
    kw_overall <- data.frame(
      test = "Kruskal-Wallis (overall)",
      group1 = "All", group2 = "All",
      statistic = kw_res$statistic,
      df = kw_res$parameter,
      p_value = kw_res$p.value,
      p_adjusted = NA_real_,
      significance = format_p_label(kw_res$p.value),
      effect_size = NA_real_,
      effect_magnitude = NA_character_,
      stringsAsFactors = FALSE
    )
    stat_results <- rbind(kw_overall, comparisons_df)
  }

  list(
    stat_results  = stat_results,
    assumptions   = assumptions,
    method_used   = method,
    n_groups      = n_groups
  )
}

# ===========================================
# 3b. 双因素自动统计检验
# ===========================================

#' 自动双因素分析: Two-way ANOVA 或 Scheirer-Ray-Hare
#' @param data 数据框
#' @param value_col 数值列名
#' @param factor_a 因子A列名 (通常为外分组/分面变量, 如 Treatment)
#' @param factor_b 因子B列名 (通常为内分组/着色变量, 如 Genotype)
#' @param p_adjust 多重校正方法
#' @return list(two_way_results, simple_effects, assumptions, method_used, interaction_significant)
auto_two_way_test <- function(data, value_col, factor_a, factor_b,
                               p_adjust = P_ADJUST_METHOD) {

  # Step 1: 前提诊断
  assumptions <- check_assumptions_two_way(data, value_col, factor_a, factor_b)

  # Step 2: 选择并执行检验
  if (assumptions$parametric_ok) {
    # ---- 参数路径: Two-way ANOVA ----
    formula_str <- paste(value_col, "~", factor_a, "*", factor_b)
    aov_res <- aov(as.formula(formula_str), data = data)
    aov_summary <- summary(aov_res)[[1]]
    n_rows <- nrow(aov_summary)

    # 提取各效应的 F, p
    effects <- list()
    for (i in 1:(n_rows - 1)) {
      row_name <- rownames(aov_summary)[i]
      effects[[row_name]] <- list(
        F_value = aov_summary[i, "F value"],
        p_value = aov_summary[i, "Pr(>F)"],
        Df1     = aov_summary[i, "Df"],
        Df2     = aov_summary[n_rows, "Df"]
      )
    }

    # 偏 Eta-squared
    petasq <- partial_eta_squared(aov_res)

    # 构建结果数据框
    two_way_df <- do.call(rbind, lapply(names(effects), function(en) {
      eff <- effects[[en]]
      pe <- petasq[[en]]
      data.frame(
        effect     = en,
        F_value    = eff$F_value,
        df1        = eff$Df1,
        df2        = eff$Df2,
        p_value    = eff$p_value,
        significance = format_p_label(eff$p_value),
        partial_eta2 = if (!is.null(pe)) pe$partial_eta2 else NA_real_,
        effect_magnitude = if (!is.null(pe)) pe$magnitude else NA_character_,
        stringsAsFactors = FALSE
      )
    }))

    method_used <- "two_way_anova"

    # 判断交互效应是否显著
    interaction_row <- two_way_df[grepl(":", two_way_df$effect), ]
    interaction_significant <- if (nrow(interaction_row) > 0) {
      interaction_row$p_value[1] < ALPHA_LEVEL
    } else {
      FALSE
    }

  } else {
    # ---- 非参数路径: Scheirer-Ray-Hare 检验 ----
    # Scheirer-Ray-Hare 是双因素非参数检验
    # 基于 rank 变换后的 Two-way ANOVA (近似)
    data$.rank_y <- rank(data[[value_col]], ties.method = "average")

    formula_str <- paste(".rank_y ~", factor_a, "*", factor_b)
    aov_rank <- aov(as.formula(formula_str), data = data)
    aov_summary <- summary(aov_rank)[[1]]
    n_rows <- nrow(aov_summary)
    n_total <- nrow(data)

    # Scheirer-Ray-Hare H 统计量 = SS / (n_total * (n_total + 1) / 12)
    h_constant <- n_total * (n_total + 1) / 12

    effects <- list()
    for (i in 1:(n_rows - 1)) {
      row_name <- rownames(aov_summary)[i]
      H_stat <- aov_summary[i, "Sum Sq"] / h_constant
      p_val <- aov_summary[i, "Pr(>F)"]  # 基于 F 近似
      effects[[row_name]] <- list(
        H_stat = H_stat,
        p_value = p_val,
        Df = aov_summary[i, "Df"]
      )
    }

    two_way_df <- do.call(rbind, lapply(names(effects), function(en) {
      eff <- effects[[en]]
      data.frame(
        effect     = en,
        F_value    = eff$H_stat,  # 这里实际是 H 统计量
        df1        = eff$Df,
        df2        = NA_real_,
        p_value    = eff$p_value,
        significance = format_p_label(eff$p_value),
        partial_eta2 = NA_real_,
        effect_magnitude = NA_character_,
        stringsAsFactors = FALSE
      )
    }))

    # 重命名 F_value 为 H_stat
    names(two_way_df)[names(two_way_df) == "F_value"] <- "H_stat"

    data$.rank_y <- NULL
    method_used <- "scheirer_ray_hare"

    interaction_row <- two_way_df[grepl(":", two_way_df$effect), ]
    interaction_significant <- if (nrow(interaction_row) > 0) {
      interaction_row$p_value[1] < ALPHA_LEVEL
    } else {
      FALSE
    }
  }

  # Step 3: 简单主效应分析 (交互显著时按 factor_a 水平拆分做单因素)
  simple_effects <- NULL
  if (interaction_significant) {
    simple_effects <- compute_simple_effects(data, value_col, factor_a, factor_b,
                                              method_used, p_adjust)
  }

  list(
    two_way_results       = two_way_df,
    simple_effects        = simple_effects,
    assumptions           = assumptions,
    method_used           = method_used,
    interaction_significant = interaction_significant
  )
}

#' 简单主效应: 交互显著时按 factor_a 每个水平做单因素检验 (factor_b 的效应)
#' @param data 数据框
#' @param value_col 数值列名
#' @param factor_a 外分组因子 (分面变量)
#' @param factor_b 内分组因子 (着色变量)
#' @param method "two_way_anova" → Tukey, "scheirer_ray_hare" → Dunn
#' @param p_adjust 多重校正方法
#' @return list: 每个factor_a水平对应一个单因素统计结果
compute_simple_effects <- function(data, value_col, factor_a, factor_b,
                                    method, p_adjust) {
  a_levels <- levels(data[[factor_a]])
  results <- list()

  for (lv in a_levels) {
    subset_data <- data[data[[factor_a]] == lv, ]
    subset_data[[factor_b]] <- droplevels(subset_data[[factor_b]])

    # 检查该水平下 factor_b 的组数
    n_groups_b <- length(unique(subset_data[[factor_b]]))
    if (n_groups_b < 2) {
      results[[lv]] <- NULL
      next
    }

    if (method == "two_way_anova") {
      # 参数: ANOVA + Tukey HSD
      formula_str <- paste(value_col, "~", factor_b)
      aov_res <- aov(as.formula(formula_str), data = subset_data)
      tukey <- TukeyHSD(aov_res)
      tukey_df <- as.data.frame(tukey[[factor_b]])
      aov_summary <- summary(aov_res)[[1]]

      comparisons_df <- data.frame(
        facet_level = lv,
        test = "simple_effect_Tukey",
        group1 = sapply(strsplit(rownames(tukey_df), "-"), `[`, 1),
        group2 = sapply(strsplit(rownames(tukey_df), "-"), `[`, 2),
        p_value = tukey_df[, "p adj"],
        p_adjusted = tukey_df[, "p adj"],
        significance = sapply(tukey_df[, "p adj"], format_p_label),
        stringsAsFactors = FALSE
      )

      # 总检验行
      overall_row <- data.frame(
        facet_level = lv,
        test = "simple_effect_ANOVA",
        group1 = "All", group2 = "All",
        p_value = aov_summary[1, "Pr(>F)"],
        p_adjusted = NA_real_,
        significance = format_p_label(aov_summary[1, "Pr(>F)"]),
        stringsAsFactors = FALSE
      )
      results[[lv]] <- rbind(overall_row, comparisons_df)

    } else {
      # 非参数: Kruskal-Wallis + Dunn
      formula_str <- paste(value_col, "~", factor_b)
      kw_res <- kruskal.test(as.formula(formula_str), data = subset_data)
      dunn_res <- rstatix::dunn_test(subset_data, as.formula(formula_str),
                                      p.adjust.method = p_adjust)
      dunn_df <- as.data.frame(dunn_res)

      comparisons_df <- data.frame(
        facet_level = lv,
        test = "simple_effect_Dunn",
        group1 = dunn_df$group1,
        group2 = dunn_df$group2,
        p_value = dunn_df$p,
        p_adjusted = dunn_df$p.adj,
        significance = sapply(dunn_df$p.adj, format_p_label),
        stringsAsFactors = FALSE
      )

      overall_row <- data.frame(
        facet_level = lv,
        test = "simple_effect_KW",
        group1 = "All", group2 = "All",
        p_value = kw_res$p.value,
        p_adjusted = NA_real_,
        significance = format_p_label(kw_res$p.value),
        stringsAsFactors = FALSE
      )
      results[[lv]] <- rbind(overall_row, comparisons_df)
    }
  }
  results
}

# ===========================================
# 4. 标注格式化
# ===========================================

#' p值 → 显著性标记
format_p_label <- function(p, style = STAT_LABEL_STYLE) {
  if (is.na(p)) return("ns")
  if (style == "asterisk") {
    ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "ns")))
  } else if (style == "numeric") {
    if (p < 0.001) return("< 0.001")
    sprintf("= %.3g", p)
  }
}

#' 生成前提诊断文本
format_assumptions_log <- function(assumptions, value_col, group_col) {
  lines <- c(
    "Fplot-B01 前提诊断报告",
    paste0(rep("=", 40), collapse = ""),
    paste0("变量: ", value_col, " (数值) ~ ", group_col, " (分组)"),
    ""
  )

  # 正态性
  lines <- c(lines, paste0("[正态性检验] ", assumptions$normality[[1]]$test))
  for (nm in names(assumptions$normality)) {
    res <- assumptions$normality[[nm]]
    mark <- if (res$is_normal) "正态 ✓" else "非正态 ✗"
    lines <- c(lines, sprintf("  %s: W = %.3f, p = %.4f → %s", nm,
                              res$statistic, res$p_value, mark))
  }
  lines <- c(lines, "")

  # 方差齐性
  h <- assumptions$homogeneity
  mark <- if (h$is_homogeneous) "齐性 ✓" else "不齐 ✗"
  lines <- c(lines, paste0("[方差齐性] ", h$test))
  lines <- c(lines, sprintf("  F = %.3f, p = %.4f → %s", h$statistic, h$p_value, mark))
  lines <- c(lines, "")

  # 结论
  if (assumptions$parametric_ok) {
    lines <- c(lines, "[结论] 满足参数检验前提 → 参数路径 (ANOVA/t-test)")
  } else {
    lines <- c(lines, "[结论] 不满足参数前提 → 自动降级非参数路径 (Kruskal-Wallis/Wilcoxon)")
  }

  paste(lines, collapse = "\n")
}

#' 双因素前提诊断文本
format_two_way_log <- function(two_way_result, value_col, factor_a, factor_b) {
  lines <- c(
    "Fplot 双因素分析诊断报告",
    paste0(rep("=", 50), collapse = ""),
    paste0("变量: ", value_col, " ~ ", factor_a, " * ", factor_b),
    ""
  )

  # 前提诊断
  assumptions <- two_way_result$assumptions
  norm <- assumptions$normality
  h <- assumptions$homogeneity

  # 正态性 (残差)
  lines <- c(lines, paste0("[残差正态性] ", norm$test))
  mark <- if (norm$is_normal) "正态 ✓" else "非正态 ✗"
  stat_name <- if ("W" == names(norm$statistic)) "W" else names(norm$statistic)
  if (length(stat_name) == 0) stat_name <- "statistic"
  lines <- c(lines, sprintf("  %s = %.4f, p = %.4f → %s",
                            stat_name, norm$statistic, norm$p_value, mark))
  lines <- c(lines, "")

  # 方差齐性
  lines <- c(lines, paste0("[方差齐性] ", h$test))
  mark <- if (h$is_homogeneous) "齐性 ✓" else "不齐 ✗"
  lines <- c(lines, sprintf("  F = %.3f, p = %.4f → %s", h$statistic, h$p_value, mark))
  lines <- c(lines, "")

  # 方法选择
  if (assumptions$parametric_ok) {
    lines <- c(lines, "[结论] 满足参数前提 → Two-way ANOVA")
  } else {
    lines <- c(lines, "[结论] 不满足参数前提 → Scheirer-Ray-Hare 检验")
  }
  lines <- c(lines, "")

  # 双因素结果
  tw <- two_way_result$two_way_results
  lines <- c(lines, "[双因素检验结果]")
  for (i in 1:nrow(tw)) {
    stat_col <- if ("F_value" %in% names(tw)) "F_value" else "H_stat"
    stat_val <- tw[[stat_col]][i]
    stat_label <- if ("F_value" %in% names(tw)) "F" else "H"
    lines <- c(lines, sprintf("  %s: %s = %.3f, p = %.4f → %s",
                              tw$effect[i], stat_label, stat_val,
                              tw$p_value[i], tw$significance[i]))
  }
  lines <- c(lines, "")

  # 交互效应
  if (two_way_result$interaction_significant) {
    lines <- c(lines, "[交互效应] 显著 → 执行简单主效应分析")
  } else {
    lines <- c(lines, "[交互效应] 不显著 → 报告主效应即可")
  }

  # 简单主效应
  se <- two_way_result$simple_effects
  if (!is.null(se)) {
    lines <- c(lines, "")
    lines <- c(lines, "[简单主效应分析]")
    for (lv in names(se)) {
      if (is.null(se[[lv]])) next
      lines <- c(lines, paste0("  === ", factor_a, " = ", lv, " ==="))
      se_df <- se[[lv]]
      pair_df <- se_df[se_df$group1 != "All", ]
      if (nrow(pair_df) > 0) {
        for (j in 1:nrow(pair_df)) {
          lines <- c(lines, sprintf("    %s vs %s: p_adj = %.4f → %s",
                                    pair_df$group1[j], pair_df$group2[j],
                                    pair_df$p_adjusted[j], pair_df$significance[j]))
        }
      }
      overall <- se_df[se_df$group1 == "All", ]
      if (nrow(overall) > 0) {
        lines <- c(lines, sprintf("    总检验: p = %.4f → %s",
                                  overall$p_value[1], overall$significance[1]))
      }
    }
  }

  paste(lines, collapse = "\n")
}

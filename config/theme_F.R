# =============================================================================
# Fplot-B01 主题定义 v1.1
# 基于 Fv1.4 theme_norm，适配模块化架构
# 规范: Arial 8/9pt, 0.5pt边框, 白底, 无网格
#
# v1.1 变更 (vs v1.0):
#   1. legend.key 添加 color=NA, 去除图例色块外边框
# =============================================================================

# --- 默认主题 (Fv1.4 Nature 规范) ---
theme_F <- function() {
  theme_bw(base_family = "Arial") +
    theme(
      # 字体 (Fv1.4: 全部 Arial)
      text            = element_text(family = "Arial"),
      axis.text       = element_text(size = 8, color = "black", family = "Arial"),
      axis.title      = element_text(size = 9, color = "black", family = "Arial"),
      legend.text     = element_text(size = 8, family = "Arial"),
      legend.title    = element_text(size = 9, family = "Arial"),
      plot.title      = element_text(size = 9, face = "bold", family = "Arial"),
      strip.text      = element_text(size = 9, family = "Arial"),
      strip.background = element_rect(fill = "white", color = "black", linewidth = 0.5),

      # 线条 (Fv1.4: 0.5pt 边框/坐标轴)
      axis.ticks      = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(2, "pt"),
      panel.border    = element_rect(color = "black", linewidth = 0.5, fill = NA),

      # 背景
      panel.grid      = element_blank(),
      panel.background = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),

      # 图例
      legend.background = element_blank(),
      legend.key       = element_rect(fill = NA, color = NA)  # v1.1: color=NA 去除色块外边框
    )
}

# --- 极简主题 (坐标轴线 + 无边框) ---
theme_F_minimal <- function() {
  theme_F() +
    theme(
      panel.border    = element_blank(),
      axis.line.x     = element_line(color = "black", linewidth = 0.5),
      axis.line.y     = element_line(color = "black", linewidth = 0.5)
    )
}

# =============================================================================
# 通用保存函数 (Fv1.4 save_plot 规范)
# =============================================================================
save_plot_F <- function(plot, filename, output_dir,
                        width = 8, height = 6, dpi = 300,
                        is_line_plot = FALSE) {
  actual_dpi <- if (is_line_plot) max(dpi, 1200) else dpi

  # PNG
  ggsave(file.path(output_dir, paste0(filename, ".png")),
         plot, width = width, height = height, dpi = actual_dpi)
  # PDF (cairo)
  ggsave(file.path(output_dir, paste0(filename, ".pdf")),
         plot, width = width, height = height, device = cairo_pdf)
  # SVG (优先 svglite, 回退 ggsave 默认)
  tryCatch({
    if (requireNamespace("svglite", quietly = TRUE)) {
      svglite::svglite(file.path(output_dir, paste0(filename, ".svg")),
                       width = width, height = height)
      print(plot)
      dev.off()
    } else {
      ggsave(file.path(output_dir, paste0(filename, ".svg")),
             plot, width = width, height = height)
    }
  }, error = function(e) message("  SVG unavailable for ", filename, ": ", e$message))

  cat("  Saved:", filename, "\n")
}

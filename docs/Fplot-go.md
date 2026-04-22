# Fplot 科研绘图系统

> 版本：B01-v0.6 / A01-v0.4 / A02-v0.2 / A03-v0.4 / B02-v0.6 / B03-v0.1 / B04-v0.1 / C01-v0.3 / D01-v0.1 / D02-v0.1 / D03-v0.1 / Z01-v0.1 / Z02-v0.1

---

## 第一部分：作图类型总览

| 编号 | 图表类型 | 触发词 | 适用数据类型 | 函数名 |
|------|----------|--------|--------------|--------|
| **A01** | 简单柱状图 | `Fplot-A01 (F skills)` / `简单柱状图 (F skills)` | 长格式：分组列 + 数值列 | `plot_simple_barplot()` |
| **A02** | 分组柱状图 | `Fplot-A02 (F skills)` / `分组柱状图 (F skills)` | 长格式：外分组 + 内分组 + 数值列 | `plot_grouped_barplot()` |
| **A03** | 堆积柱形图 | `Fplot-A03 (F skills)` / `堆积柱形图 (F skills)` | 宽格式CSV / 长格式(分组+分量+值) | `plot_stacked_barplot()` |
| **B01** | 简单箱线图 | `Fplot-B01 (F skills)` / `简单箱线图 (F skills)` | 长格式：分组列 + 数值列 | `plot_simple_boxplot()` |
| **B02** | 分组箱线图 | `Fplot-B02 (F skills)` / `分组箱线图 (F skills)` | 长格式：外分组 + 内分组 + 数值列 | `plot_grouped_boxplot()` |
| **B03** | 简单小提琴图 | `Fplot-B03 (F skills)` / `简单小提琴图 (F skills)` | 长格式：分组列 + 数值列 | `plot_simple_violin()` |
| **B04** | 分组小提琴图 | `Fplot-B04 (F skills)` / `分组小提琴图 (F skills)` | 长格式：外分组 + 内分组 + 数值列 | `plot_grouped_violin()` |
| **C01** | 简单折线图 | `Fplot-C01 (F skills)` / `简单折线图 (F skills)` | 长格式：有序X列 + 数值列 + 可选分组 | `plot_simple_lineplot()` |
| **D01** | 拟合曲线散点图 | `Fplot-D01 (F skills)` / `拟合曲线散点图 (F skills)` | 连续变量 X + Y + 可选分组 | `plot_fitted_scatter()` |
| **D02** | 相关性散点图 | `Fplot-D02 (F skills)` / `相关性散点图 (F skills)` | 连续变量 X + Y + 可选分组 / cor.density.txt | `plot_cor_scatter()` |
| **D03** | PCA密度曲线图 | `Fplot-D03 (F skills)` / `PCA密度曲线图 (F skills)` | PC1+PC2+分组 / 原始矩阵(自动PCA) | `plot_pca_density()` |
| **Z01** | IMATE组合热图 | `Fplot-Z01 (F skills)` / `IMATE组合热图 (F skills)` | xlsx三sheet(Annotation+genus+Env) | `plot_imate()` |
| **Z02** | 热图 | `Fplot-Z02 (F skills)` / `热图 (F skills)` | xlsx双sheet(R+p) / 分离R/P矩阵 | `plot_heatmap()` |

---

## 第二部分：环境与依赖

### 2.1 R 环境

- **R 版本**：≥ 4.5.0（测试环境 R-4.5.3）
- **工作目录**：需 `setwd(Fplot根目录)` 或脚本自动推断 `FPLOT_ROOT`

### 2.2 核心 R 包

| 包名 | 用途 | 适用的图 |
|------|------|----------|
| `ggplot2` | 绘图引擎 | 全部 |
| `dplyr` | 数据处理 | 全部 |
| `tidyr` | 长宽格式转换 | 全部 |
| `ggsignif` | 括号显著性标注 (bracket) | A01-A03, B01-B04, C01 |
| `car` | Levene 方差齐性检验 | A01-A03, B01-B04, C01 |
| `rstatix` | 统计检验 (t/Wilcoxon/ANOVA/Kruskal/Dunn) | A01-A03, B01-B04, C01 |
| `multcompView` | CLD 字母标注 | A01-A03, B01-B04, C01 |
| `FSA` | Dunn 检验 (可选, 缺失时 rstatix 替代) | A01-A03, B01-B04, C01 |
| `linkET` | qcorrplot + geom_couple 连线热图 | Z01 |
| `psych` | corr.test 相关性计算 | Z01 |
| `ggtext` | 富文本标注 | Z01 |
| `reshape2` | 矩阵格式转换 | Z01 |
| `aplot` | 组合布局 (insert_top/right) | D03 |
| `readxl` | xlsx 读取 | Z01, Z02 |
| `stringr` | 字符串处理 | Z02 |

### 2.3 配置文件体系

| 文件 | 作用 |
|------|------|
| `config/global_settings.R` | 全局参数：字体(Arial 8pt)、线宽规范、OE/CR配色、DPI(300)、输出格式(PNG+PDF+SVG) |
| `config/color_palettes.R` | 配色方案：seq_6色板、OE红(#B2182B)/CR蓝(#2166AC)、HEAT_COLORS_RdBu |
| `config/theme_F.R` | 主题模板：theme_bw 基础 + Fv1.4 规范 + 无图例边框 |
| `config/stat_settings.R` | 统计参数：α=0.05、BH校正、Shapiro正态性、Levene方差齐性 |
| `scripts/stat_utils.R` | 统计工具库：auto_test→auto_two_way_test→CLD/bracket智能标注 |

### 2.4 数据文件要求

#### 编码格式

| 文件格式 | 编码要求 | 说明 |
|----------|----------|------|
| **CSV** | **UTF-8** (无BOM) | R 默认 `read.csv()` 使用系统编码；中文列名/分组名需 UTF-8；宽格式 CSV 合并单元格需前向填充空值 |
| **TXT/TSV** | **UTF-8** | 制表符分隔；`datasample-cor.density.txt` 为特殊拼接格式，需用 `read_cor_density_data()` 解析 |
| **XLSX** | 无特殊要求 | `readxl::read_xlsx()` 自动处理编码；sheet 名需与函数参数一致 |

#### 数据格式详解

| 编号 | 数据格式 | 说明 |
|------|----------|------|
| A01/B01/B03/C01 | **长格式** data.frame | 必须有：分组列(x_col) + 数值列(y_col)；可选：第二分组(group_col) |
| A02/B02/B04 | **长格式** data.frame | 必须有：外分组(x_col, 分面) + 内分组(group_col, 着色) + 数值列(y_col) |
| A03 | **宽格式** CSV 或 **长格式** | 宽格式：第1行=外分组名(合并单元格), 第2行=堆积分量名, 数据行=重复值；长格式：x_col + y_col + stack_col |
| D01/D02 | **标准** data.frame | 连续变量 x_col + y_col + 可选 group_col |
| D02 特殊 | cor.density.txt | 多变量块拼接格式，需 `read_cor_density_data()` 解析 |
| D03 | PC1+PC2+group 或原始矩阵 | 方式1：已完成PCA结果(PC1/PC2/group列)；方式2：原始数值矩阵 + `perform_pca=TRUE` |
| Z01 | xlsx **三sheet** | Annotation(genus+group) + genus(OTU+样本丰度,需转置) + Env(ID+环境因子) |
| Z02 | xlsx **双sheet** 或分离矩阵 | R(ID+相关系数) + p(ID+P值)；行名=变量, 列名=环境因子 |

#### 数据注意事项

- **合并单元格**：宽格式 CSV 中合并单元格（如 `salt,,,con,,`）需**前向填充**空值，脚本自动处理
- **样本对齐**：Z01 的 genus 与 Env sheet 样本名必须一致，脚本自动取交集
- **对照组排序**：所有分组图自动识别 `con/control/CK/WT/wildtype` 关键词排最左
- **数值列**：XLSX 读取后数值列自动 `as.numeric()` 转换

---

## 第三部分：作图效果展示

### A01 简单柱状图 v0.4

**功能**：均值柱体 + SE/SD/CI 误差棒 + 散点 + 智能统计标注

**核心特性**：
- 白色填充柱体，1/2pt 黑色边框
- Y 轴从 0 开始（双重保障：expand + coord_cartesian）
- 2-3 组 → bracket 括号标注；≥4 组 → CLD 字母标注
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample.csv`

![A01示例](docs/examples/example-A01-简单柱状图.png)

---

### A02 分组柱状图 v0.2

**功能**：分面柱状图 + 内分组并排着色 + 误差棒 + 双因素统计

**核心特性**：
- 按外分组横向分面（facet_grid），相邻分面无边距
- 内分组并排着色（自动 OE 红/CR 蓝/中性灰）
- 双因素 ANOVA / Scheirer-Ray-Hare + 交互效应检测
- 交互显著时按分面独立 CLD 标注
- 默认 12 × 6.6 cm

**测试数据**：`datasample-grouped.csv`

![A02示例](docs/examples/example-A02-分组柱状图.png)

---

### A03 堆积柱形图 v0.4

**功能**：堆积柱体 + 每层误差棒 + 跨组辅助线 + 散点

**核心特性**：
- 手动 geom_rect 精确控制堆积位置
- 统一蓝色系深浅渐变（CR_COLORS）
- 误差棒中心=段顶部（非累积均值）
- 灰色 1/2pt 虚线连接同层跨组
- 图例显示"X组·堆积层"
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample-stacking.csv`

![A03示例](docs/examples/example-A03-堆积柱形图.png)

---

### B01 简单箱线图 v0.6

**功能**：箱线图 + 95% 分位数 whisker + 散点 + 智能统计标注

**核心特性**：
- 白色填充箱体，0.3pt 黑色边框
- Whisker 端帽宽度=箱体宽度一半
- 2-3 组 → bracket；≥4 组 → CLD
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample.csv`

![B01示例](docs/examples/example-B01-简单箱线图.png)

---

### B02 分组箱线图 v0.6

**功能**：分面箱线图 + 内分组着色 + 双因素统计 + 交互效应

**核心特性**：
- 按外分组横向分面，内分组着色
- Whisker 95% 分位数 + 端帽
- 双因素 ANOVA / Scheirer-Ray-Hare + 交互效应
- 交互显著时按分面独立 CLD（避免 ggsignif 与 facet 不兼容）
- 默认 12 × 6.6 cm

**测试数据**：`datasample-grouped.csv`

![B02示例](docs/examples/example-B02-分组箱线图.png)

---

### B03 简单小提琴图 v0.1

**功能**：核密度估计 + 内嵌迷你箱线图 + 中位数圆点 + 散点

**核心特性**：
- 小提琴按分组着色（自动 OE/CR/中性配色）
- 内嵌箱线图宽度=小提琴 25%，白色填充
- 白色中位数圆点 (size=1.5)
- Whisker 95% 分位数 + 端帽
- 2-3 组 → bracket；≥4 组 → CLD
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample.csv`

![B03示例](docs/examples/example-B03-简单小提琴图.png)

---

### B04 分组小提琴图 v0.1

**功能**：分面小提琴图 + 内分组着色 + 双因素统计

**核心特性**：
- 按外分组横向分面，内分组着色
- 内嵌迷你箱线图 + 白色中位数圆点
- 双因素 ANOVA / Scheirer-Ray-Hare + 交互效应
- 交互显著时按分面独立 CLD
- 默认 12 × 6.6 cm

**测试数据**：`datasample-grouped.csv`

![B04示例](docs/examples/example-B04-分组小提琴图.png)

---

### C01 简单折线图 v0.3

**功能**：均值连线 + 误差棒 + 数据点 + 可选分组折线

**核心特性**：
- 均值连线 1/2pt，数据点实心圆
- 误差棒 SE/SD/CI，1/4pt
- 原始散点灰色空心圆叠加
- 支持第二分组（多折线 + 颜色/线型映射）
- 时间序列/梯度趋势比较
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample.csv`

![C01示例](docs/examples/example-C01-简单折线图.png)

---

### D01 拟合曲线散点图 v0.1

**功能**：散点 + 拟合曲线 (lm/loess/polynomial/rlm) + 可选 CI + 统计标注

**核心特性**：
- 支持分组着色（颜色+形状+线型三重映射）
- assign_group_colors() 自动 OE 红/CR 蓝/中性配色
- 可选参考线 (hline/vline)
- 可标注 R² / P 值 / 回归方程
- 默认 7.8 × 6.6 cm

**测试数据**：`datasample-scatter.txt`

![D01示例](docs/examples/example-D01-拟合曲线散点图.png)

---

### D02 相关性散点图 v0.1

**功能**：两变量相关性散点图 + 拟合曲线 + 边际分布 + 密度着色

**核心特性**：
- Pearson / Spearman / Kendall 相关性检验
- 可选边际分布（上方/右侧密度曲线）
- 可选密度着色（散点按局部密度着色）
- 可标注 r / R² / P / 方程 / n
- 特殊格式：`read_cor_density_data()` 解析多变量块拼接
- 默认 7.8 × 7.8 cm（正方形）

**测试数据**：`datasample-cor.density.txt`

![D02示例](docs/examples/example-D02-相关性散点图.png)

---

### D03 PCA密度曲线图 v0.1

**功能**：PCA 散点 + 95% 置信椭圆 + 上方/右侧密度曲线 + aplot 组合布局

**核心特性**：
- 散点 + 椭圆 (stat_ellipse, 95%) + 密度曲线 (geom_density)
- 支持分组着色 + 亚组着形状
- aplot::insert_top/right 组合布局
- 支持直接传入 PCA 结果或从原始矩阵自动 PCA (prcomp)
- 方差解释率自动标注
- 默认 7.8 × 7.8 cm（正方形）

**测试数据**：`datasample-PCA.csv`

![D03示例](docs/examples/example-D03-PCA密度曲线图.png)

---

### Z01 IMATE组合热图 v0.1

**功能**：环境因子×微生物属相关性热图 + qcorrplot + geom_couple 连线

**核心特性**：
- 上三角：环境因子间 pearson/spearman 相关性色块（HEAT_COLORS_RdBu）
- 连线：环境因子→微生物属，按 annotation 分组着色，线宽映射 |r|，颜色映射 P 值
- 显著性标注：geom_mark (*, **, ***)
- FDR 校正 (BH)
- xlsx 三 sheet 自动解析 (read_imate_xlsx)
- 默认 8 × 7 inch

**测试数据**：`datasample-imate.xlsx`

![Z01示例](docs/examples/example-Z01-IMATE组合热图.png)

---

### Z02 热图 v0.1

**功能**：相关性热图 (R 值色块 + P 值显著性标注 + 可选分面行分组)

**核心特性**：
- 三层叠加：geom_tile(白底灰边) + geom_point(shape=22, size 映射 |r|) + geom_text(白色显著性)
- facet_grid 行分组 (switch="y" 左侧标签)
- 对称色标以 0 为中心 (HEAT_COLORS_RdBu)
- X 轴顶部 45° 倾斜
- 自动推断行分组 (auto_detect_row_groups)
- 自定义列名重命名 (rename_cols)
- 默认 10 × 14 inch

**测试数据**：`datasample-heatmap.xlsx`

![Z02示例](docs/examples/example-Z02-热图.png)

---

## 附录：版本迭代记录

| 编号 | 版本链 | 重大变更节点 |
|------|--------|-------------|
| A01 | v0.1→v0.2→v0.3→**v0.4** | v0.3: Y轴从0开始; v0.4: 统一白色填充 |
| A02 | v0.1→**v0.2** | v0.2: 双因素统计+交互效应 |
| A03 | v0.1→v0.2→v0.3→**v0.4** | v0.3: 蓝色系渐变; v0.4: 误差棒中心修正+散点 |
| B01 | v0.1→...→v0.5→**v0.6** | v0.5: 7.8cm默认宽; v0.6: 统一白色填充 |
| B02 | v0.1→...→v0.5→**v0.6** | v0.4: 对照组排序; v0.5: 无边框图例; v0.6: 双因素统计 |
| B03 | **v0.1** | 基于 B01 架构，箱线图→小提琴图 |
| B04 | **v0.1** | 基于 B02 架构 + B03 小提琴主体 |
| C01 | v0.1→v0.2→**v0.3** | v0.2: 7.8cm默认宽; v0.3: 线宽1/2pt |
| D01 | **v0.1** | 基于 Fv1.4【45】 |
| D02 | **v0.1** | 基于 Fv1.4【73】 |
| D03 | **v0.1** | 基于 Fv1.4【40】 |
| Z01 | **v0.1** | 基于 Fv1.4【49】 |
| Z02 | **v0.1** | 基于 Fv1.4【43】 |

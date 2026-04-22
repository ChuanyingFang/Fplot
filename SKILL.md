---
name: Fplot
description: |
  FangLab 高质量科研图表生成技能。基于 R/ggplot2，遵循 Fv1.4 配色规范。
  支持自动统计检验（正态性诊断→参数/非参数选择→效应量→多重校正BH）。
  每次绘图自动生成学术总结报告（图注+统计分析+数据风险提示）。
  触发词：
  Fplot-go (F skills)、Fplot-A01 (F skills)、Fplot-A02 (F skills)、Fplot-A03 (F skills)、
  Fplot-B01 (F skills)、Fplot-B02 (F skills)、Fplot-B03 (F skills)、Fplot-B04 (F skills)、
  Fplot-C01 (F skills)、Fplot-D01 (F skills)、Fplot-D02 (F skills)、Fplot-D03 (F skills)、
  Fplot-Z01 (F skills)、Fplot-Z02 (F skills)、
  简单柱状图 (F skills)、分组柱状图 (F skills)、堆积柱形图 (F skills)、
  简单箱线图 (F skills)、分组箱线图 (F skills)、简单小提琴图 (F skills)、分组小提琴图 (F skills)、
  简单折线图 (F skills)、拟合曲线散点图 (F skills)、相关性散点图 (F skills)、PCA密度曲线图 (F skills)、
  IMATE组合热图 (F skills)、热图 (F skills)
---

# Fplot — FangLab 科研绘图技能

FangLab 高质量科研图表生成系统，基于 R/ggplot2，遵循 Fv1.4 配色与统计规范。
支持 13 类图表，自动统计诊断，每次绘图生成学术总结报告。

---

## 触发词与路由规则

### 总览触发词

| 触发词 | 动作 |
|--------|------|
| `Fplot-go (F skills)` | 打开 `docs/Fplot-go.md` 详细介绍文档 |

### 绘图触发词（严格二选一格式）

每种图支持两种触发词——**编号式** 或 **类型名式**：

| 编号触发词 | 类型名触发词 | 脚本 | 函数 |
|-----------|-------------|------|------|
| `Fplot-A01 (F skills)` | `简单柱状图 (F skills)` | `scripts/Fplot-A01.R` | `plot_simple_barplot()` |
| `Fplot-A02 (F skills)` | `分组柱状图 (F skills)` | `scripts/Fplot-A02.R` | `plot_grouped_barplot()` |
| `Fplot-A03 (F skills)` | `堆积柱形图 (F skills)` | `scripts/Fplot-A03.R` | `plot_stacked_barplot()` |
| `Fplot-B01 (F skills)` | `简单箱线图 (F skills)` | `scripts/Fplot-B01.R` | `plot_simple_boxplot()` |
| `Fplot-B02 (F skills)` | `分组箱线图 (F skills)` | `scripts/Fplot-B02.R` | `plot_grouped_boxplot()` |
| `Fplot-B03 (F skills)` | `简单小提琴图 (F skills)` | `scripts/Fplot-B03.R` | `plot_simple_violin()` |
| `Fplot-B04 (F skills)` | `分组小提琴图 (F skills)` | `scripts/Fplot-B04.R` | `plot_grouped_violin()` |
| `Fplot-C01 (F skills)` | `简单折线图 (F skills)` | `scripts/Fplot-C01.R` | `plot_simple_lineplot()` |
| `Fplot-D01 (F skills)` | `拟合曲线散点图 (F skills)` | `scripts/Fplot-D01.R` | `plot_fitted_scatter()` |
| `Fplot-D02 (F skills)` | `相关性散点图 (F skills)` | `scripts/Fplot-D02.R` | `plot_cor_scatter()` |
| `Fplot-D03 (F skills)` | `PCA密度曲线图 (F skills)` | `scripts/Fplot-D03.R` | `plot_pca_density()` |
| `Fplot-Z01 (F skills)` | `IMATE组合热图 (F skills)` | `scripts/Fplot-Z01.R` | `plot_imate()` |
| `Fplot-Z02 (F skills)` | `热图 (F skills)` | `scripts/Fplot-Z02.R` | `plot_heatmap()` |

---

## 工作流程

当用户触发任一绘图请求时，**必须**按以下流程执行：

### Step 1：识别图表类型

根据触发词确定脚本和函数，若用户未指定数据则使用对应的 `datasample/` 测试数据。

### Step 2：准备 R 环境

```r
# 设定工作目录为 skill 根目录
setwd("SKILL_ROOT")  # SKILL_ROOT = 本 SKILL.md 所在目录

# 加载配置（顺序不可变更）
source("config/global_settings.R", encoding = "UTF-8")
source("scripts/stat_utils.R",     encoding = "UTF-8")
source("scripts/Fplot-XX.R",       encoding = "UTF-8")  # 对应脚本
```

> **关键**：`global_settings.R` 会自动推断 `FPLOT_ROOT` 并加载 `color_palettes.R`、`theme_F.R`、`stat_settings.R`。
> 用户的工作目录可以为任意位置，脚本内部 `setwd(FPLOT_ROOT)` 保证路径正确。

### Step 3：读取数据并绘图

根据用户指定的参数调用对应函数。若用户未指定参数，使用默认值和测试数据。

### Step 4：生成总结报告（Mandatory）

**每次绘图完成后，必须在输出目录中额外生成一个 Markdown 总结文件**，文件名格式：
`{图表类型}_{时间戳}_report.md`

总结报告**必须**包含以下四个部分：

#### (1) 作图流程和工具使用

- R 版本、ggplot2 版本、关键 R 包版本
- 调用的脚本名称和函数名
- 数据读取方式（文件路径、编码、格式转换）
- 图表参数设置（非默认值需明确标注）
- 输出文件列表（PNG/PDF/SVG + 尺寸 + DPI）

#### (2) 详细图注（中英文双语）

必须符合学术期刊规范，包含：
- **中文图注**：图表编号 + 简述 + 统计方法 + 显著性标注说明 + 误差棒类型 + 样本量
- **英文图注**：Figure number + description + statistical method + significance notation + error bar type + sample size
- 示例格式：
  ```
  图1 不同处理下株高的比较
  箱线图展示各处理组株高分布 (n=5)。中心线为中位数，箱体为四分位距，
  须线为95%分位数。不同字母表示组间差异显著 (Kruskal-Wallis + Dunn test,
  P<0.05, BH校正)。灰色空心圆为个体观测值。

  Figure 1. Comparison of plant height across treatments.
  Box plots showing the distribution of plant height in each treatment group (n=5).
  Center line, median; box, interquartile range; whiskers, 95th percentiles.
  Different letters indicate significant differences (Kruskal-Wallis + Dunn test,
  P<0.05, BH adjustment). Open grey circles denote individual observations.
  ```

#### (3) 数据初步分析

- 各组描述性统计（均值、标准差、中位数、样本量）
- 数据分布特征（是否偏态、有无离群值）
- 组间趋势描述

#### (4) 统计方法选择与合理性分析

- 正态性检验结果（Shapiro-Wilk W 值和 P 值）及判断
- 方差齐性检验结果（Levene F 值和 P 值）及判断
- 据此选择的参数/非参数方法的合理性论证
- 多重比较方法及校正方式
- **数据风险提示**：
  - 小样本导致的检验效力不足
  - 正态性/方差齐性假设违反的风险
  - 离群值对结果的潜在影响
  - 非显著结果可能的第二类错误风险
  - 双因素交互效应的解释注意事项（如适用）

---

## 文件结构

```
Fplot/
├── SKILL.md                          # 本文件（技能定义）
├── README.md                         # GitHub 项目说明
├── .gitignore                        # Git 忽略规则
├── LICENSE                           # MIT 许可证
├── config/                           # 全局配置
│   ├── global_settings.R             # 字体/尺寸/路径/配色常量
│   ├── color_palettes.R              # seq_6 + OE红/CR蓝 + HEAT_COLORS_RdBu
│   ├── theme_F.R                     # ggplot2 主题 + save_plot_F()
│   └── stat_settings.R               # α/BH校正/正态性/方差齐性参数
├── scripts/                          # 绘图脚本（仅最终版本）
│   ├── stat_utils.R                  # 统计工具函数库
│   ├── Fplot-A01.R                   # 简单柱状图
│   ├── Fplot-A02.R                   # 分组柱状图
│   ├── Fplot-A03.R                   # 堆积柱形图
│   ├── Fplot-B01.R                   # 简单箱线图
│   ├── Fplot-B02.R                   # 分组箱线图
│   ├── Fplot-B03.R                   # 简单小提琴图
│   ├── Fplot-B04.R                   # 分组小提琴图
│   ├── Fplot-C01.R                   # 简单折线图
│   ├── Fplot-D01.R                   # 拟合曲线散点图
│   ├── Fplot-D02.R                   # 相关性散点图
│   ├── Fplot-D03.R                   # PCA密度曲线图
│   ├── Fplot-Z01.R                   # IMATE组合热图
│   └── Fplot-Z02.R                   # 热图
├── datasample/                       # 测试数据
│   ├── datasample.csv                # A01/B01/B03/C01 通用
│   ├── datasample-grouped.csv        # A02/B02/B04 双因素
│   ├── datasample-stacking.csv       # A03 堆积柱形图
│   ├── datasample-scatter.txt        # D01 拟合散点
│   ├── datasample-cor.density.txt    # D02 相关性散点
│   ├── datasample-PCA.csv            # D03 PCA密度
│   ├── datasample-imate.xlsx         # Z01 IMATE组合热图
│   └── datasample-heatmap.xlsx       # Z02 热图
├── templates/                        # 数据模板
│   ├── DATA_FORMAT_GUIDE.md          # 数据格式说明
│   ├── sample_grouped.csv            # 双因素样表
│   └── sample_grouped_boxplot.csv    # 箱线图样表
├── docs/                             # 文档
│   ├── Fplot-go.md                   # 详细介绍（Fplot-go触发词打开此文件）
│   └── examples/                     # 示例图
└── output/                           # 输出目录（运行时自动创建）
```

---

## 兼容性说明

### MoLiLi 运行

- MoLiLi 通过 `use_skill("Fplot")` 加载本技能
- 加载后 SKILL.md 内容注入上下文，AI 按工作流程执行
- R 脚本通过 `Rscript` 命令行执行，无需 RStudio
- 输出文件保存到 `output/` 子目录，用户可通过附件获取

### WorkBuddy 运行

- WorkBuddy 通过 skill 目录 `~/.workbuddy/skills/Fplot/` 识别
- 所有路径使用绝对路径或通过 `FPLOT_ROOT` 推断
- `execute_command` 调用 Rscript 执行脚本
- 总结报告通过 `deliver_attachments` 发送给用户

---

## 配色规范

| 标识 | 颜色 | Hex | 适用场景 |
|------|------|-----|---------|
| OE (过表达) | 深红 | `#B2182B` | OE/OE-cr 实验组 |
| CR (敲除/编辑) | 深蓝 | `#2166AC` | cr/CR 实验组 |
| 中性 | 灰色 | `#999999` | WT/mock/control |
| seq_6 色板 | 6色渐变 | 见 color_palettes.R | 多分组自动配色 |
| HEAT_RdBu | 红蓝渐变 | RdBu 色阶 | 热图相关性 |

---

## 统计规范

- **自动诊断链**：Shapiro-Wilk 正态性 → Levene 方差齐性 → 参数/非参数选择
- **参数路径**：One-way ANOVA → Tukey HSD / Two-way ANOVA + 交互效应
- **非参数路径**：Kruskal-Wallis → Dunn test / Scheirer-Ray-Hare
- **多重校正**：BH (默认)
- **效应量**：Cohen's d / η²
- **显著性标注**：2-3组→bracket(括号+星号), ≥4组→CLD(Compact Letter Display)
- **双因素策略**：交互显著→简单主效应→按分面独立CLD；交互不显著→全局bracket/CLD

---

## 关键踩坑记录

1. `ggsignif::geom_signif` 用 `size` 非 `linewidth` 控制线粗，`tip_length` 非 `tip_len`
2. `coord_cartesian` 只控可视范围不移动X轴；X轴贴齐Y=0需 `scale_y_continuous(expand=expansion(mult=c(0,0.05)))` 底部扩展=0
3. `ggplot2` 图例外边框需 `legend.key = element_rect(color=NA)` 去除（仅 `fill=NA` 不够）
4. `ggsignif` 与 `facet_grid` 不兼容——交互显著时强制用 CLD 标注
5. 宽格式 CSV 合并单元格需前向填充空值
6. `ggplot2` 4.0 弃用 `geom_crossbar(fatten=)`，需改用 `middle.linewidth=`
7. `linkET::geom_mark` 参数名是 `sig_level` 非 `sig.thres`
8. `symnum()` 返回 `noquote` 类型，ggplot2 无法识别，必须 `as.character()` 转换

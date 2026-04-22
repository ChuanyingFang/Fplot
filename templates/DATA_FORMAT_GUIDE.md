# Fplot 数据格式标准

## 核心原则：长格式 (Long Format)

所有 Fplot 脚本统一使用 **长格式** 数据：每一行 = 一个观测值。

```
✗ 宽格式 (Wide) — 不支持          ✓ 长格式 (Long) — 标准
┌──────┬──────┬──────┐            ┌───────────┬───────┬───────┐
│ Group │ WT   │ OE   │            │ Treatment │ Geno  │ Height│
├──────┼──────┼──────┤            ├───────────┼───────┼───────┤
│ CK    │ 12.5 │ 15.2 │            │ CK        │ WT    │ 12.5  │
│ Drought│ 8.2 │ 13.5 │            │ CK        │ OE    │ 15.2  │
│ Salt  │ 9.5  │ 14.2 │            │ CK        │ cr    │ 10.1  │
└──────┴──────┴──────┘            │ Drought   │ WT    │ 8.2   │
                                   │ Drought   │ OE    │ 13.5  │
                                   │ ...       │ ...   │ ...   │
                                   └───────────┴───────┴───────┘
```

---

## 三种图的分组能力

### B01 箱线图 — 单分组
| 参数 | 说明 |
|------|------|
| `x_col` | X轴分组（如 Treatment） |
| `y_col` | 数值列（如 Height） |
| `color_by_group` | `TRUE` 时箱体按组填色 |
| `group_order` | 自定义X轴顺序 |

**适用场景**：多组间比较（如 CK vs Drought vs Salt）

### A01 柱状图 — 单分组
| 参数 | 说明 |
|------|------|
| `x_col` | X轴分组（如 Treatment） |
| `y_col` | 数值列（如 Height） |
| `color_by_group` | `TRUE` 时柱子按组填色 |
| `group_order` | 自定义X轴顺序 |

**适用场景**：均值+误差棒的组间比较

### C01 折线图 — 双分组 ★
| 参数 | 说明 |
|------|------|
| `x_col` | X轴有序分组（如 Treatment） |
| `y_col` | 数值列（如 Height） |
| `group_col` | **第二分组**（如 Genotype）→ 多条折线 |
| `group_colors` | 手动指定颜色 |
| `group_linetypes` | 手动指定线型 |

**适用场景**：时间序列 / 处理梯度 × 基因型的趋势比较

> ⚠️ C01 多分组折线模式下，统计标注自动关闭（需先做交互分析）

---

## 标准样表：sample_grouped.csv

| 列名 | 类型 | 说明 | 示例 |
|------|------|------|------|
| `Treatment` | 因子 | X轴分组 | CK, Drought, Salt |
| `Genotype` | 因子 | 第二分组 | WT, OE, cr |
| `Rep` | 整数 | 重复编号 | 1-5 |
| `Height` | 数值 | 观测值 | 12.5 |

3 处理 × 3 基因型 × 5 重复 = 45 行

---

## 调用示例

### 单分组（B01 / A01 通用）
```r
df <- read.csv("templates/sample_grouped.csv")

# 箱线图：按 Treatment 分组
plot_simple_boxplot(data = df, x_col = "Treatment", y_col = "Height",
                    color_by_group = TRUE)

# 柱状图：按 Treatment 分组
plot_simple_barplot(data = df, x_col = "Treatment", y_col = "Height",
                    color_by_group = TRUE)
```

### 双分组折线（C01）
```r
# 折线图：X=Treatment, 多线=Genotype
plot_simple_lineplot(data = df, x_col = "Treatment", y_col = "Height",
                     group_col = "Genotype",
                     group_colors = c(WT = "#999999", OE = "#E64B35", cr = "#4DBBD5"))
```

### 指定分组顺序
```r
plot_simple_barplot(data = df, x_col = "Treatment", y_col = "Height",
                    group_order = c("CK", "Drought", "Salt"))
```

---

## 宽格式 → 长格式转换

如果你的数据是宽格式，用 `tidyr::pivot_longer()` 转换：

```r
library(tidyr)
df_wide <- read.csv("your_wide_data.csv")
#   Treatment  WT   OE   cr
#   CK         12.5 15.2 10.1
#   Drought    8.2  13.5  6.8

df_long <- pivot_longer(df_wide,
                        cols = c(WT, OE, cr),  # 需要转行的列
                        names_to = "Genotype",  # 新列名
                        values_to = "Height")   # 数值列名
#   Treatment Genotype Height
#   CK        WT       12.5
#   CK        OE       15.2
#   ...
```

---

## 常见数据结构

### 结构1：单因素完全随机
```
Group, Value
CK,   12.5
CK,   13.1
Drought, 8.2
...
```
→ B01/A01: `x_col="Group"`, `y_col="Value"`

### 结构2：双因素（处理×基因型）
```
Treatment, Genotype, Height
CK,        WT,       12.5
CK,        OE,       15.2
Drought,   WT,       8.2
...
```
→ B01/A01: `x_col="Treatment"`, `y_col="Height"`（按Treatment比较）
→ C01: `x_col="Treatment"`, `y_col="Height"`, `group_col="Genotype"`（趋势线）

### 结构3：时间序列
```
Day,  Genotype, Expression
0,    WT,       1.00
0,    OE,       1.05
3,    WT,       2.30
3,    OE,       5.10
...
```
→ C01: `x_col="Day"`, `y_col="Expression"`, `group_col="Genotype"`

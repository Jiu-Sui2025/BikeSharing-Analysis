# D 部分使用指南 · 厦门高需求区域识别

厦门 v1 采用七特征逻辑回归。先在提交 `3646a45` 中记录[固定方案](../code/R/classification_plan.R)，再评价按空间块留出的 78 个测试网格。测试结果未用于修改特征、模型或阈值。

## 独立测试集结果

模型在 78 个测试网格中判对 64 个。实际有 28 个高需求网格，模型识别出 22 个，漏掉 6 个。模型标出的 30 个高需求网格中，8 个属于误报。[下载测试集汇总表](../results/models/classification_test.csv)。

| 实际类别 | 预测普通 | 预测高需求 | 合计 |
|---|---:|---:|---:|
| 普通 | 42 | 8 | 50 |
| 高需求 | 6 | 22 | 28 |
| 合计 | 48 | 30 | 78 |

| 数据集 | 准确率 | 精确率 | 召回率 | F1 | AUC |
|---|---:|---:|---:|---:|---:|
| 验证集（选方案） | 84.00% | 87.10% | 77.14% | 0.8182 | 0.8779 |
| 测试集（最终评价） | 82.05% | 73.33% | 78.57% | 0.7586 | 0.9286 |

两组使用相同的七个特征和概率阈值。测试集汇总表中的 `fixed` 表示沿用验证集选出的 0.36693889644119948。Shiny 页面另设 0.5 作为对照。测试集的召回率与验证集接近，精确率更低，F1 也随之下降。

AUC 衡量概率排序。在测试集 28 × 50 个高需求与普通网格配对中，高需求网格有 1,300 次得分更高，没有并列，因此 AUC 为 1,300 / 1,400。排序较好和固定阈值下出现误报可以同时发生。

结果反映本次空间划分下，同一观察期内其他活跃网格的识别效果。[数据说明](../data/processed/README.md)记录了前期全样本探索。分类阶段只使用训练集和验证集选方案。测试样本量有限，且相邻网格可能存在空间相关。结论不能直接推广到其他城市、其他时段或没有出发记录的网格。

### 在 RStudio 查看或复现

在仓库根目录运行以下命令即可读取保存的结果，不会重新训练。

```r
read.csv("results/models/classification_test.csv")
```

如需用[评价脚本](../code/R/evaluate_classification.R)重新计算，在 RStudio 里显式开启测试集。下面的调用只返回内存对象。

```r
source("code/R/evaluate_classification.R", encoding = "UTF-8")
result <- run_classification_test(evaluate_test = TRUE)
result$confusion_matrix
result$summary
```

脚本先复现固定方案，再开启测试集评价。两次拟合均只用 346 个训练网格。脚本核对模型系数、两种界值、421 个训练和验证网格的预测以及测试网格编号。供 A 联调的 `result$predictions` 只含测试网格编号、概率、标签和集合名，须与同版本、同一划分的回归结果按字符型 `region_id` 联接。

命令行运行 `Rscript --vanilla code/R/evaluate_classification.R --evaluate-test` 会重写一行测试集汇总，不导出网格明细。省略开关时脚本会停止。常规自测 `Rscript --vanilla tests/classification_evaluation.R` 检查开关及已保存的汇总，不重新预测测试网格。

## 巡查联调

供 A 在仓库根目录验收。使用 B 的厦门 v1 共享划分（`0bcbe1f`）、C 的三特征线性回归预测（`5a3ed6a`）和 D 的七特征逻辑回归评价（`e9fb7aa`）。三方均覆盖 2020 年 12 月 21 至 25 日每天 06:00–10:00（北京时间）。C 的 CSV 没有数据版本和观察期字段，换文件前须核实来源。

在 RStudio 运行下列代码。已整合 C 的分支可直接读取 CSV。当前分支缺少该文件时，若本地已有提交 `5a3ed6a` 且 R 能调用 Git，脚本会从该提交只读获取预测，无需切换分支。只需基础 R。

```r
source("code/R/classification_handoff.R", encoding = "UTF-8")
csv <- "results/models/regression_test_predictions.csv"
if (!file.exists(csv)) {
  csv <- pipe("git show 5a3ed6a:results/models/regression_test_predictions.csv")
}
reg <- read.csv(csv, fileEncoding = "UTF-8", colClasses = c(
  region_id = "character", observed_ride_count = "NULL", residual = "NULL"
))

# 已有上节的 result 时可以直接复用，跳过下一行
result <- run_classification_test(evaluate_test = TRUE)
patrol <- check_classification_handoff(reg, result)
patrol$join_report
with(patrol$priority, table(regression_high, predicted_label))
sum(patrol$priority$review_required)
```

[联调函数](../code/R/classification_handoff.R)先核对两张表是否各自覆盖 [B 的 78 个测试网格](../data/processed/splits.csv)，再调用 A 的 [generate_priority_list](../code/R/priority.R)。两张表均按字符型 `region_id` 联接，`split` 必须为 `test`。回归结果只用于生成巡查名单，分类训练和预测均独立完成。

| 输入 | 用途 |
|---|---|
| C 的 `predicted_ride_count` | 预测出发量达到训练集需求界值 474.5 次时，回归判为高需求。实际值和残差不参与排序。 |
| D 的 `result$predictions` | `high_demand_prob` 达到完整概率阈值 0.36693889644119948 时，`predicted_label` 为 1。 |
| D 的 `result$summary$demand_cutoff` | 传给巡查函数作为需求界值。概率阈值只用于分类。 |

**验收结果**　78 个编号全部匹配。两种模型均判为高需求的有 29 个，均判为普通的有 38 个。仅回归判为高需求的有 10 个，仅分类判为高需求的有 1 个。后两组共 11 个标为待复核，表示模型判断有分歧，不能据此计算错误率。

巡查顺序按预测出发量和高需求概率的百分位名次等权平均后降序排列，同分按编号升序。将任意一张预测表倒序后，名单应保持不变。A 可将整个 `patrol` 对象传给 `integration_server("integration", patrol)`。本次单独验证了巡查模块，应用入口仍传入模拟结果，正式接入时需同步调整页面的模拟数据说明。

本例只在内存中生成名单，不写出网格明细。日常运行 `Rscript --vanilla tests/classification_handoff.R` 即可用模拟预测检查乱序、重复编号、错误集合、阈值边界和复核标记，无需重新评价测试集。

## 固定方案与复现方法

以验证集 F1 为主要选择依据，兼顾误报和漏报。七特征模型的 F1 为 0.8182，高于去掉人口密度后的 0.7126。保留人口密度后少了 17 个误报，同时多了 4 个漏报。两种模型的完整对照见下文。

| 项目 | 固定内容 |
|---|---|
| 数据与划分 | B 交付的厦门 v1（提交 `0bcbe1f`），沿用 splits.csv 和填补后的人口密度 |
| 模型 | 二项逻辑回归，只用 346 个训练网格拟合，不合并验证集 |
| 特征 | 人口密度、商业设施数、住宅建筑对象数、学校数、地铁站数、公交站数、道路密度 |
| 真实标签 | 训练集出发量第 75 百分位为 474.5 次，五天累计出发至少 475 次记为高需求 |
| 预测标签 | 模型概率达到 `0.36693889644119948` 即判为高需求，保留相等的边界网格 |
| 最终评价 | 单独开启测试集，在 78 个网格上报告混淆矩阵、准确率、精确率、召回率、F1 和 AUC |

在 RStudio 中将工作目录设为仓库根目录，然后运行以下代码。只需基础 R。

```r
source("code/R/classification_plan.R", encoding = "UTF-8")
locked <- run_locked_classification()

# 显示完整阈值，确认只使用一个预先指定的值
sprintf("%.17g", locked$probability_cutoff)
locked$diagnostics$threshold_selection$method
subset(locked$metrics, split == "validation")
locked$diagnostics$confusion_matrices$validation
```

方法应显示 `fixed`。验证集有 27 个命中、4 个误报、8 个漏报和 36 个正确排除。脚本不写文件。已有 B 的基线对象时可调用 `run_locked_classification(prepared)`，按字符型 `region_id` 联接预测。

固定方案沿用 B 按网格编号排序的方式。训练行顺序会影响浮点运算的末位，边界网格可能因此改变分类。更换 R 环境后，可运行 `Rscript --vanilla tests/classification_plan.R`，核对训练集和验证集的 421 个预测。若结果有差异，先核对数据版本、划分和运行环境，保留原始阈值。

Shiny 和后面的基线脚本保留自动选阈值的过程，便于展示 76 个候选值的比较。固定方案直接读取配置中的完整阈值，不再用验证集选择阈值。

## 在 Shiny 中查看厦门结果

将 RStudio 工作目录设为仓库根目录，在控制台运行以下命令。应用依赖见 [README](../README.md#环境与启动)。

```r
shiny::runApp("code", launch.browser = TRUE)
```

打开“高需求区域识别”页，检查标题下方的“厦门 v1”标记。应用启动时读取 [B 提供的四张表](../data/processed/README.md)，分类页在当前会话中拟合一次模型。切换选项时复用预测概率。

1. 默认显示 75 个验证网格，自动阈值下准确率为 84.0%，F1 为 0.818。勾选“只看误报和漏报”后，明细剩 12 行，指标仍按全部 75 个网格计算。
2. 将概率阈值切换到“固定 0.5”，错判变为 21 个，准确率为 72.0%。在“拟合诊断”中可查看当前阈值的完整数值。
3. 取消筛选并切换到训练集，明细显示 346 个网格。“验证集阈值对比”始终使用同一批验证网格。测试集没有页面入口。

概览、预处理、描述统计、回归和分类共用同一份厦门数据，综合巡查页仍使用模拟预测。若厦门数据读取失败，前五页会提示暂时不可用，模拟巡查仍可查看。请检查 `data/processed/` 下四张表的文件名、字段和网格编号，修复后重启应用。详细错误显示在 R 控制台。

从仓库根目录运行 `Rscript --vanilla tests/classification_page.R` 可检验页面。测试会在临时副本中模拟缺少厦门表的情况。

## 在 RStudio 里复现阈值选择实验

将工作目录设为仓库根目录。脚本使用 R 自带的统计函数，无需安装额外包。

```r
source("code/R/run_classification.R", encoding = "UTF-8")
baseline <- run_classification_baseline()

# 每行代表一个数据子集和一种概率阈值
subset(baseline$comparison, split == "validation")

# 自动阈值下的混淆矩阵，行是真实标签，列是预测标签
baseline$fit$diagnostics$confusion_matrices$validation
baseline$fit$diagnostics$coefficient_stats
baseline$fit$diagnostics$fit_summary
```

默认只返回 R 对象。若要重新生成[基线汇总表](../results/models/classification_baseline.csv)，在 R 控制台调用 `run_classification_baseline("results/models")`，或运行下方第一条命令。第二条命令在临时目录复算并核对结果。

```powershell
Rscript --vanilla code/R/run_classification.R
Rscript --vanilla tests/classification_xiamen.R
```

## 数据与标签

按 [B 的读取指南](B_GUIDE.md) 加载厦门 v1。数据覆盖 2020 年 12 月 21 日至 25 日每天 06:00 至 10:00，共 220,675 次出发。样本包含这五个早高峰期间累计至少有一次出发记录的 499 个网格，网格边长约 500 米。模型识别其中骑行出发量较高的区域，结论不适用于零出发网格或全天需求。

- 沿用空间分块划分。346 个训练网格用于拟合，75 个验证网格用于选阈值，78 个测试网格留给方案锁定后的最终评价。
- 训练集骑行量的第 75 百分位数为 474.5 次。骑行量是整数，因此五天累计至少 475 次出发的网格标为高需求。训练集有 87 个，验证集有 35 个。
- 使用人口密度、商业设施数、住宅建筑对象数、学校数、地铁站数、公交站数和道路密度。使用 B 按训练集填补的人口基线。排除围栏数、区域编号、骑行量及回归预测值。字段定义和数据署名见[数据字典](../data/processed/README.md)。

## 七特征模型的验证集结果

| 概率阈值 | 命中 | 误报 | 漏报 | 正确排除 | 准确率 | 精确率 | 召回率 | F1 | AUC |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 固定 0.5 | 17 | 3 | 18 | 37 | 72.00% | 85.00% | 48.57% | 0.6182 | 0.8779 |
| 验证集 F1 最高，约 0.366939 | 27 | 4 | 8 | 36 | 84.00% | 87.10% | 77.14% | 0.8182 | 0.8779 |

降低阈值后，判为高需求的网格从 20 个增加到 31 个。多识别出 10 个高需求网格，增加 1 个误报。两行来自同一个模型，概率排序相同，所以 AUC 相同。CSV 中 tp、fp、fn、tn 依次对应命中、误报、漏报、正确排除。

概率等于阈值时也判为高需求。这次恰好有一个高需求网格卡在边界，手动填入四舍五入后的 0.366939 会漏掉它。CSV 用 17 位有效数字保存概率阈值。正式复现请直接使用固定方案。

验证集既用于比较 76 个候选阈值，也用于报告上述指标，结果可能偏乐观。训练集的高需求占比为 25.1%，验证集为 46.7%。两组区域构成不同，不能用这张表直接推断最终测试效果。

## 人口密度值得保留吗

训练集中有 126 个网格的人口数据覆盖不完整，验证集中有 15 个。B 保留已覆盖部分的人口估计，用训练集中覆盖完整网格的密度中位数估计未覆盖部分。水域等因素可能使填补值偏高。为了检查模型对这一特征的依赖，第二个模型只去掉人口密度，保留其余六个特征。两次拟合都用相同的 346 个训练网格，真实标签的界值不变。

在 RStudio 中运行以下代码查看对照结果。两组模型先用同一个固定阈值 0.5，再分别在全部 75 个验证网格上选取 F1 最高的阈值。

```r
source("code/R/compare_classification.R", encoding = "UTF-8")
experiment <- compare_classification_features()
subset(experiment$comparison, group == "all")
subset(experiment$comparison, group != "all" & rule == "validation_f1")
```

表中 `with_population` 表示保留人口密度，`without_population` 表示去掉人口密度。脚本用 `setdiff(prepared$features, "population_density")` 从特征名列表移除这一列，对应的网格仍参与建模。

| 是否使用人口密度 | 概率阈值 | 命中 | 误报 | 漏报 | 精确率 | 召回率 | F1 | AUC |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| 保留 | 0.5 | 17 | 3 | 18 | 85.00% | 48.57% | 0.6182 | 0.8779 |
| 去掉 | 0.5 | 4 | 1 | 31 | 80.00% | 11.43% | 0.2000 | 0.7000 |
| 保留 | 约 0.366939 | 27 | 4 | 8 | 87.10% | 77.14% | 0.8182 | 0.8779 |
| 去掉 | 约 0.140690 | 31 | 21 | 4 | 59.62% | 88.57% | 0.7126 | 0.7000 |

**建议保留人口密度。** 在各自选定的阈值下，去掉人口密度后多识别出 4 个高需求网格，同时多出 17 个误报。若兼顾精确率和召回率，保留人口密度的 F1 更高。比较不依赖单个阈值的 AUC，七特征模型的排序表现也更好。

### 优势是否只出现在填补过的网格中

用原始人口密度是否缺失来分组。填补标记只用于核对结果，不作为模型输入。下表沿用各自在整体验证集选定的阈值，组内没有重新调参。

| 人口数据 | 网格数 | 实际高需求 | 保留人口密度时的 F1 | 去掉人口密度时的 F1 |
|---|---:|---:|---:|---:|
| 覆盖完整（observed） | 60 | 28 | 0.8148 | 0.6857 |
| 经过填补（imputed） | 15 | 7 | 0.8333 | 0.8235 |

即便只看人口数据覆盖完整的网格，七特征模型的 F1 仍较高。填补组只有 15 个网格，两个 F1 很接近，无法据此判断填补值是否准确。两组得分只用于描述这次划分下的表现。

运行 `Rscript --vanilla code/R/compare_classification.R` 可重新生成[特征对照汇总表](../results/models/classification_features.csv)。表中每个模型和阈值组合都有总体（all）及两个分组，统计总量时只取总体行。运行 `Rscript --vanilla tests/classification_features.R` 可核对各组计数、阈值和导出结果。

## 如何解读七特征模型

模型迭代 5 次后收敛。下列几率比均以其他特征相同为前提，区间为近似 95% Wald 置信区间。几率等于高需求概率除以普通区域概率。

- 人口密度每增加 1,000 人/平方千米，高需求几率估计为原来的 1.172 倍，区间约为 1.123 至 1.223。原系数按每 1 人/平方千米计算，换算时可运行 `exp(1000 * coef(baseline$fit$model)[["population_density"]])`。
- 训练集中仅有 18 个网格记录到地铁站。每多 1 个地铁站，高需求几率估计为原来的 3.695 倍，区间约为 1.072 至 12.737。区间较宽，估计值不够精确。

这些结果描述区域特征与已发生骑行活动的关联。空间相关、设施漏标和人口填补都可能影响估计，不能据此推断新增设施会带来的因果效果。

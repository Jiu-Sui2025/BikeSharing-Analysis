# C 部分使用指南 · 回归 v1

本模块使用 B 交付的厦门活跃网格数据，提供 `train_regression()`、回归 Shiny 页面、筛选脚本和独立自测。最终方案已在验证集锁定为三特征多元线性回归：`population_density`、`bus_count`、`road_density`；测试集只对该锁定方案及同特征泊松比较模型评价一次。

## 数据与调用

在仓库根目录执行：

```r
source("code/R/data.R", encoding = "UTF-8")
source("code/R/regression.R", encoding = "UTF-8")
source("code/preprocessing/read_xiamen.R", encoding = "UTF-8")

xiamen <- read_xiamen()
linear <- train_regression(xiamen, list(
  model_type = "linear",
  features = c("population_density", "bus_count", "road_density"),
  evaluate_test = FALSE
))
poisson <- train_regression(xiamen, list(
  model_type = "poisson",
  features = c("population_density", "bus_count", "road_density"),
  evaluate_test = FALSE
))
```

`config` 支持三项：

- `model_type`：`"linear"`（多元线性回归）或 `"poisson"`（泊松回归）；
- `features`：`prepared$features` 的非空子集，默认使用全部候选特征；
- `evaluate_test`：默认 `FALSE`；方案锁定后才改为 `TRUE`，此前不生成测试集预测或测试集指标。

返回命名列表 `model`、`predictions`、`metrics`、`interpretation`、`diagnostics`。`predictions` 含 `region_id`、非负有限的 `predicted_ride_count` 与 `split`；`metrics` 为含 `split`、`metric`、`value` 的长表，提供 MAE 与 RMSE。

对新区域或外部区域特征表使用同一模型预测时，调用：

```r
predict_regression(linear, new_regions)
```

`new_regions` 需包含模型使用的解释变量，可选包含字符型 `region_id`。函数沿用训练集中位数填补、非负截断和相同预测口径，返回 `region_id` 与 `predicted_ride_count`。

## 模型筛选与最终结果

筛选只使用训练集拟合、验证集比较，测试集在方案锁定前不参与选型。

1. 以人口密度和道路密度为基础方案，验证集 MAE/RMSE 为 261.476 / 358.907。
2. 加入公交站数量后，验证集 MAE/RMSE 改善为 254.442 / 352.217，训练集调整 R² 从 0.3104 升至 0.3147，保留该变量。
3. 再加入商业 POI，验证集 MAE/RMSE 仅降至 252.632 / 350.626（改善不足 1%），但商业 POI 系数不显著（p = 0.718），训练集调整 R² 降至 0.3130，按简约原则不纳入。
4. 全部 7 个特征的验证集表现更差：线性模型 MAE/RMSE 为 279.414 / 382.055；泊松模型为 274.753 / 408.156，Pearson 离散度 689.23，存在显著过度离散。
5. 在同一组三特征上比较模型，线性回归在验证集和锁定后的测试集上均优于泊松回归。

| 模型（三特征） | 验证集 MAE | 验证集 RMSE | 测试集 MAE | 测试集 RMSE | 说明 |
|---|---:|---:|---:|---:|---|
| 多元线性回归（最终） | 254.442 | 352.217 | 265.171 | 422.457 | 训练/验证/测试分别有 38/4/10 个原始负预测截断至 0 |
| 泊松回归 | 260.105 | 377.187 | 290.596 | 463.300 | Pearson 离散度 696.77（df = 342），p < 0.001，显著过度离散 |

最终线性模型训练集调整 R² 为 0.3147，F 检验 p < 0.001。系数解释如下：

- 人口密度每增加 1 人/km²，其他变量不变时，预测出发量平均增加约 0.0317 次（p < 0.001）；
- 道路密度每增加 1 km/km²，预测出发量平均增加约 19.69 次（p < 0.001）；
- 公交站数量每增加 1 个，预测出发量平均增加约 62.07 次，但估计不确定性较大（p = 0.076）。

预测值按非负口径截断至 0。验证集残差呈明显右偏和异方差，模型低估了少数高需求网格；测试集最大绝对误差为 1950.25，RMSE 高于验证集，报告时应同时说明高需求极端值对误差的影响。

## Shiny 页面

A 接入本模块时保持 UI 调用不变，并把预处理结果传给 Server：

```r
regression_ui("regression")
regression_server("regression", prepared = xiamen, config = list(
  model_type = "linear",
  features = c("population_density", "bus_count", "road_density"),
  evaluate_test = FALSE
))
```

`config` 只设置页面初始选项，页面仍可在模型类型间切换、勾选解释变量并显式开启测试集评价，展示预测表、MAE/RMSE、参数解释、中位数填补、负预测值处理、泊松过度离散诊断及残差/Q-Q 图。`regression_server(id, predictions = ...)` 仍兼容原模拟预测演示，现有 `tests/smoke.R` 不受影响。

## 复现实验与输出

从仓库根目录执行：

```powershell
$env:R_LIBS_USER = (Resolve-Path .R-library).Path
$env:LC_ALL = '.UTF-8'
Rscript --vanilla code/R/run_regression.R
```

脚本在验证集比较候选方案，锁定后评价最终模型，并生成：

- `results/models/regression_validation_comparison.csv`：验证集候选方案对比；
- `results/models/regression_final_comparison.csv`：最终线性与泊松模型的训练/验证/测试指标；
- `results/models/regression_final_coefficients.csv`：最终模型系数、区间和文字解释；
- `results/models/regression_test_predictions.csv`：测试集预测值、实际值和残差，供 A 联接巡查名单；
- `results/figures/regression_validation_diagnostics.png`：验证集实际值—预测值、残差和 Q-Q 图。

## 验证

从仓库根目录运行：

```powershell
$env:R_LIBS_USER = (Resolve-Path .R-library).Path
$env:LC_ALL = '.UTF-8'
Rscript --vanilla tests/regression.R
Rscript --vanilla tests/xiamen.R
Rscript --vanilla tests/smoke.R
```

`tests/regression.R` 覆盖模型输出契约、MAE/RMSE 复算、测试集默认关闭、特征子集、新区域预测函数、观测人口缺失按训练集中位数填补、共线性和参数校验，以及回归页面在预制模式和预处理模式下的渲染。

## 已知限制

- 样本仅覆盖 2020 年 12 月 21—25 日每天 06:00—10:00 中有出发记录的 499 个网格，不外推到全市、全天或零需求网格。
- 设施记录稀疏，住宅 POI 使用住宅建筑对象数，不能等同于小区数量；零值可能来自漏标。
- 线性模型存在负预测值截断，残差非正态且异方差，对极高需求网格明显低估；高误差会显著抬高 RMSE。
- 泊松模型存在严重过度离散，常规标准误与显著性检验不可靠，因此未选为最终预测模型。
- 模型系数表示控制其他变量后的统计关联，不能直接解释为因果关系。

# 模块接口规范

以 R `data.frame` 交换表格，以命名 `list` 交换配置。统计和建模函数由 `code/R/` 提供，Shiny 模块只负责响应输入和渲染结果。预处理、描述统计、分布图和巡查名单接口已实现。C、D 按下列契约分别实现训练函数。

## 数据处理与描述统计

### `prepare_data(raw_data, field_map, split_spec)`

`raw_data` 为源表。 `field_map` 提供命名字符向量 `columns`，可选命名数值向量 `unit_factors` 和命名列表 `metadata`。 `split_spec$assignments` 为 B 已生成的划分表，至少含字符 `region_id` 和合法的 `split`。

返回以下键。

| 键 | 内容 |
|---|---|
| `data` | 标准表。按源表顺序保留有效目标行 |
| `split` | 按 `data` 的区域顺序对齐的两列划分表 |
| `features` | 当前已映射的候选字段名 |
| `report` | `input_rows`、`missing`、`excluded_regions`、`unmapped_features` |
| `metadata` | 来源、观察期等调用者提供的信息 |

### `summarize_data(data, fields)`

`data` 为标准表，`fields` 为非空数值列名向量。每个字段返回一行，列包括 `field`、`n`、`missing`、`mean`、`median`、`min`、`max`。统计量忽略缺失值，全缺失时为 `NA`。

### `plot_distribution(data, field, group = NULL)`

`field` 是一个数值列名。 `group` 为可选的分面列名。返回 `ggplot` 直方图。

```r
prepared <- prepare_data(
  raw_regions,
  field_map = list(columns = c(region_id = "area_code", ride_count = "trips",
                               population_density = "residents_per_km2")),
  split_spec = list(assignments = region_splits)
)
summarize_data(prepared$data, c("ride_count", "population_density"))
plot_distribution(prepared$data, "ride_count")
```

## 回归与分类训练

### `train_regression(prepared, config)`

`prepared` 使用预处理返回结构。拟定 `config` 含字符 `model_type`、候选特征子集 `features` 和逻辑值 `evaluate_test`，默认关闭测试集评价。C 维护允许的模型标识与模型特有选项。

返回命名列表 `model`、`predictions`、`metrics`、`interpretation`、`diagnostics`。预测表至少含字符 `region_id`、非负有限数值 `predicted_ride_count` 和 `split`。C 应记录负预测值的约束或修正方法及评估口径。

### `train_classification(prepared, config)`

输入结构同回归。D 增补模型特有选项和验证集阈值选择规则。分类模块以训练集骑行量生成高需求界值。

返回命名列表 `model`、`predictions`、`metrics`、`interpretation`、`diagnostics`、`demand_cutoff`、`probability_cutoff`。预测表至少含字符 `region_id`、数值 `high_demand_prob`（0 至 1）、0/1 `predicted_label` 和 `split`。概率达到所选阈值时标为 1。需求界值与概率阈值均为单个数值。

### 两类模型共享的返回约定

- `metrics` 为长表，包含字符 `split`、`metric` 和数值 `value`。建议回归提供 MAE、RMSE，分类提供 AUC、精确率、召回率、F1，并在诊断结果提供混淆矩阵及无法计算指标的原因。
- `interpretation` 为表，至少含 `term`、`estimate` 和文字 `interpretation`。 `diagnostics` 为命名列表，可提供表格或可绘制对象。
- 训练集用于拟合，验证集用于选择模型、特征方案及分类概率阈值。测试集评价只在方案锁定且显式开启 `evaluate_test` 后运行。接入巡查页前，按相同数据版本、观察期和子集选择结果。
- 两个训练函数独立实现、独立调用。分类以训练集实际骑行量构造目标，分类输入特征不得使用回归结果。

```r
# 等 C、D 提交模型后使用
reg <- train_regression(prepared, list(model_type = "linear",
                        features = prepared$features, evaluate_test = TRUE))
cls <- train_classification(prepared, list(model_type = "logistic",
                            features = prepared$features, evaluate_test = TRUE))
```

## 综合巡查

### `generate_priority_list(regression_predictions, classification_predictions, config)`

传入同一批区域的两张预测表。 `config$demand_cutoff` 是分类模块从训练集获得的需求界值。函数检查区域键唯一且覆盖相同，并按 ID 联接。百分位排序定义为 `rank(x, ties.method = "average") / n`。两项等权平均后由高到低排序，分数相同按区域编号升序。预测骑行量达到需求界值时 `regression_high` 为真，与分类标签有分歧时 `review_required` 为真。

返回 `priority` 和 `join_report`。前者含 `priority_rank`、`region_id`、`predicted_ride_count`、`high_demand_prob`、`regression_high`、`predicted_label`、`score`、`review_required`。后者给出 `matched_regions`。

```r
result <- generate_priority_list(
  subset(reg$predictions, split == "test"),
  subset(cls$predictions, split == "test"),
  list(demand_cutoff = cls$demand_cutoff)
)
head(result$priority)
```

原型使用 `read_demo_bundle()` 读取预制结果，提供相同预测列及模拟需求界值。巡查排序属于应用规则，无须等训练函数实现即可独立测试。

# B 部分使用指南 · 厦门 v1

本版供 A、C、D 联调。研究对象是 2020 年 12 月 21—25 日每天 06:00 至 10:00 有过出发记录的 499 个约 500 米网格，共 220,675 次出发。模型目标是估计同一观察期内未参与训练区域的出发量。样本没有覆盖零出发区域和全天时段。

## C、D 如何开始建模

在 RStudio 打开项目根目录（能看到 code、data、tests）。已有 [四张交付表及字段字典](../data/processed/README.md) 时，只需基础 R。缺文件请检查是否拿到了包含厦门 v1 的版本，或按下文重建。

~~~r
source("code/R/data.R", encoding = "UTF-8")
source("code/preprocessing/read_xiamen.R", encoding = "UTF-8")
b <- read_xiamen()
stopifnot(identical(b$data$region_id, b$split$region_id))
train <- b$data[b$split$split == "train", ]
validation <- b$data[b$split$split == "validation", ]
test <- b$data[b$split$split == "test", ]
x_train <- train[b$features]
y_train <- train$ride_count
table(b$split$split)
~~~

- 共用 splits.csv，不再随机划分。训练、验证、测试分别为 346、75、78 个网格。只把 b$features 作为预测变量。保留 region_id 供结果联接。
- C 预测 ride_count。D 仅用训练集计算阈值，运行 quantile(y_train, 0.75, type = 7) 应得到 474.5。三个集合均按达到或超过该值记为高需求。概率决策阈值另用验证集选择。
- 默认读取已按固定训练集填补的基线。做折内交叉验证请用 read_xiamen(observed = TRUE)，结合 population_support.csv 在每折训练部分重新估计填补参数。两版不要拼接。测试集仅用于最后评价。
- residential_poi 采用住宅建筑对象数。CSV 中另有 fence_count，只有 read_xiamen(include_fence = TRUE) 才启用。围栏设置时间未经核实，建议只做对照实验。设施零值可能源于漏标。

## A 如何验收

从根目录在 R 控制台执行以下命令。

~~~r
source("tests/xiamen.R", encoding = "UTF-8")
~~~

预期输出 PASS: Xiamen v1。检查包含编号对齐、总骑行量、共享分块、人口填补和围栏开关。回归与分类结果请按字符型 region_id 联接，参见 [接口说明](API_SPEC.md)。Shiny 的概览、预处理、描述统计、[回归](C_GUIDE.md)和[分类](D_GUIDE.md)页共用厦门 v1，综合巡查页使用模拟预测。系统集成后还要独立运行 tests/smoke.R。

## B 如何从原始资料重建

仅重建需要 readxl 和 terra。可在 R 控制台执行 install.packages(c("readxl", "terra"))。下载 [厦门原始数据](https://doi.org/10.5281/zenodo.17415891)，保留文件名。订单与围栏虽以 csv 结尾，内部是 Excel 工作簿。按 [地理数据说明](XIAMEN_FEATURES.md) 准备 WorldPop 及三条 Overpass 查询的原始响应。

~~~text
data/raw/
  Xiamen/Order data/order data.csv
  Xiamen/Electronic fence data/STATION.csv
  Xiamen/Weather data/Weather data.csv
  worldpop_2020.tif
  xiamen_poi.psv
  xiamen_roads.osm
  xiamen_water.osm
~~~

以下代码会重写本地中间表、交付表和同名图表。只验收现有数据时不必执行。

~~~r
run_b <- function(name) {
  source(file.path("code/preprocessing", paste0(name, ".R")), encoding = "UTF-8")
}
for (s in c("run_pilot", "pilot_features", "pilot_population",
            "pilot_osm", "build_candidate")) run_b(s)
source("tests/xiamen.R", encoding = "UTF-8")
for (s in c("plot_pilot", "plot_population", "plot_diagnostics", "plot_eda")) run_b(s)
~~~

run_pilot 自动调用订单清洗和网格统计。pilot_features 处理围栏和天气，pilot_population 与 pilot_osm 匹配人口和地图要素。build_candidate 生成两版区域表、划分和辅助表。四个绘图脚本在 results/figures 生成 15 张 PNG。检查复核记录可查看 data/interim/model_v1。

## 发布范围

- 版本库保留可复现脚本、查询、测试、说明与可公开的图表。交付表须随版本一起提供，本版按来源分表发布，读取时自动联接。使用和转载前请阅读各表的署名与许可，勿将混合表按统一许可转发。
- data/raw、data/interim、.R-library 和个人 RStudio 配置留在本地。打包时也要排除这些目录，直接压缩整个工作目录会包含 Git 忽略的文件。
- 数据控制在 10 MB 内。与组长确认课程完整数据要求是否接受聚合表、原始来源和重建方法。GitHub/Gitee 公开项目与 Canvas 小组压缩包均需准备。报告另记 AI 辅助范围及人工核验情况。

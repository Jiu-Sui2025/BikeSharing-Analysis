# 厦门 v1 本地联调版

从仓库根目录运行以下代码。直接读取四张 CSV 无需下载原始数据。

~~~r
source("code/R/data.R", encoding="UTF-8")
source("code/preprocessing/read_xiamen.R", encoding="UTF-8")
b <- read_xiamen()
observed <- read_xiamen(observed=TRUE)
extended <- read_xiamen(include_fence=TRUE)
~~~

b$data 为训练基线表，b$features 是候选解释变量，b$split 是按行对齐的划分。表间按字符型 region_id 关联。两版数据不能拼接。原始来源与处理详见 [地理特征说明](../../docs/XIAMEN_FEATURES.md)。本版新增住宅建筑映射，围栏为可选扩展。公开版本提供以下四张独立表，读取函数在本地按 region_id 对齐。分表许可不自动适用于合并后的数据库，勿直接再发布混合表。

## 数据署名与许可

- rides.csv 和基于活跃区域编号生成的 splits.csv。原始提供方为 **Xiamen shared bicycle operators via the Digital China Innovation Competition**。Johnvon，[Shared bicycle data](https://doi.org/10.5281/zenodo.17415891)。由订单和围栏生成网格汇总及空间划分。沿用 [CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/) 和[原始使用协议](https://zenodo.org/records/17415891)。仅限非商业学术研究与教学，仅做区域聚合分析，禁止个体追踪、身份反推、定位家庭或住址及其他危害隐私的行为。遵守研究伦理、数据保护和原竞赛要求。转载须保留署名、许可和相同使用条件。
- population_support.csv。Bondarenko 等，2025，[WorldPop R2025A v1，中国 2020](https://hub.worldpop.org/geodata/summary?id=72922)，[DOI](https://doi.org/10.5258/SOTON/WP00839)，[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)。人口像元按重叠面积汇总，observed_density 为原始密度，baseline_density 仅填补缺失部分。空间块和编号用于联接。
- osm_features.csv。© [OpenStreetMap contributors](https://www.openstreetmap.org/copyright)，衍生数据库依 [ODbL 1.0](https://opendatacommons.org/licenses/odbl/1-0/) 提供。按 2020-12-20 历史快照独立汇总 31 × 33 个矩形网格的设施和道路，不含订单或人口。下载后用读取函数选择活跃区域。重建方法见 [查询和加工说明](../../docs/XIAMEN_FEATURES.md)。

## 字段字典

以下为联接后的字段。重建脚本还会在本地生成 regions_observed.csv 和 regions_baseline.csv，均由 Git 忽略。

|字段|统计口径|
|---|---|
|region_id|约 500 米网格编号，保留有骑行出发的区域，不进模型|
|ride_count|2020 年 12 月 21 至 25 日每天 06:00–10:00 累计出发次数，回归目标与分类标签来源|
|population_density|估计人口密度，人/平方千米|
|commercial_poi|商业设施记录数|
|residential_poi|历史地图住宅建筑对象数，不含住宅用地，不等同小区数|
|school_poi|学校记录数|
|metro_count|地铁站记录数|
|bus_count|公交站记录数|
|road_density|道路中心线长度/网格面积，km/km²|
|fence_count|电子围栏数，设置时间未核实，仅用于扩展对照|

设施均按网格统计。零表示未匹配到记录。population_support.csv 保存有效面积比例 coverage、已知区域人数 known_population 和空间块 block，仅供审计和重新填补。缺失网格的基线密度等于已知人数除以 0.25，加上未覆盖比例乘训练集完整网格密度中位数 19835.74。水域可能造成高估，建议对照不含人口的模型。交叉验证时从原始版按折重算中位数。支持表人数及比例已舍入，复算可能相差 0.01。

splits.csv 中 split 取 train、validation、test，分别 346、75、78 格。种子 20261226，按网格索引整除 4 构造 48 块，整块打乱后按累计区域数最接近 70% 和 85% 切分。878 对共边网格中 102 对跨集合。分类界值由 D 在训练集按 type 7 计算第 75 百分位。此前已对全样本做探索，勿再据测试表现选择特征。

按地理特征说明生成中间表后运行 code/preprocessing/build_candidate.R 重建，再运行 tests/xiamen.R 自测。

# 厦门 500 米网格环境特征试验

本试验保留五日早高峰内有出发记录的 499 个网格。分析目标为这批网格的观测出发量。不能推断全市所有网格、全天需求或设施的因果效果。试验结果不作为独立测试集的模型评估。

## 数据来源与复现

1. 按 results/figures/README.md 生成试验网格及围栏表。订单来源为 Johnvon 的 [Shared bicycle data](https://doi.org/10.5281/zenodo.17415891)，CC BY-NC 4.0。
2. 从 [WorldPop 中国 2020](https://hub.worldpop.org/geodata/summary?id=72922) 获取 R2025A v1 人口数栅格（Bondarenko 等，2025，CC BY 4.0），保存为 data/raw/worldpop_2020.tif。安装 terra 后从根目录执行 code/preprocessing/pilot_population.R。
3. 设施与道路来自 [© OpenStreetMap contributors](https://www.openstreetmap.org/copyright)，ODbL 1.0。用 Overpass API interpreter 执行 code/preprocessing 下的 poi.overpassql 和 roads.overpassql，分别将原始响应保存为 data/raw/xiamen_poi.psv 和 data/raw/xiamen_roads.osm。两条查询使用 UTC 2020-12-20 15:59:59 的地图快照，记录时间不代表开通或营业时间。若公开分发衍生数据库，应先核对署名、相同方式共享和其他来源的许可兼容性。

在项目根目录执行

~~~r
source("code/preprocessing/pilot_osm.R", encoding="UTF-8")
~~~

输出在 data/interim/pilot。pilot_environment_500.csv 是试验表，osm_summary.csv 汇总覆盖及 Spearman 相关，coverage_sensitivity.csv 比较有效人口覆盖面积门槛。原始数据和试验表均为本地文件。

## 字段解释

- region_id 沿用局部近似网格，ride_count 是五日总出发量，fence_count 是按四角均值落格的围栏数。
- coverage 为有效人口栅格面积比例，known_population 为该部分估计人数。population_density 仅在完整覆盖时用人数除以 0.25 平方千米。敏感性分析使用有效面积作分母，样本和估计口径同时变化，不按相关系数高低选门槛。
- 设施点按坐标落格，面和关系用 Overpass 外接框中心。commercial_poi 包含商店、餐饮、银行和市场；school_poi 为学校；metro_count 为明确标记 subway 的铁路站；bus_count 为 bus_stop 节点。同类同格同名合并，未命名按对象计，不跨格去重。零仅表示地图中无匹配记录。历史地图可能漏标或同时记录不同方向站台。
- residential_buildings 统计住宅楼、房屋、公寓对象，residential_areas 统计住宅用地对象。二者分开保留，不能直接等同于团队的 residential_poi。
- road_density 为查询所列道路中心线在格内的总公里数除以 0.25 平方千米，双向分离的线分别计数。没有根据通行权限筛选，不能解释为自行车可通行路网。
- 正式样本和字段白名单尚未确定。coverage、known_population 不直接作为模型解释变量。未更改正式接口。

## 复现新增的 11 张图

按上文准备人口、设施和路网文件。将 code/preprocessing/water.overpassql 提交到同一 Overpass 接口，将原始 XML 响应保存为 data/raw/xiamen_water.osm。水域边界同样来自 © OpenStreetMap contributors（ODbL），快照日期为 2020 年 12 月 20 日。线段经过网格只能说明相交，不能量化水域面积或确定缺失原因。

在 results/figures/README.md 中的基础步骤完成后，从项目根目录依次运行以下代码。

~~~r
for (script in c("pilot_population", "pilot_osm", "plot_population",
                 "plot_diagnostics", "plot_eda")) {
  source(file.path("code/preprocessing", paste0(script, ".R")), encoding = "UTF-8")
}
~~~

图表输出至 results/figures。相关热力图和散点矩阵统一使用人口覆盖完整的网格。ride_review.csv 列出须外骑行量，仅供复核，未删除记录。

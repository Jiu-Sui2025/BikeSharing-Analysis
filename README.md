# 城市共享单车需求预测与高需求区域识别

《统计分析与建模》课程期末项目。研究人口、商业与居住设施、学校、公共交通及道路等区域特征与共享单车骑行出发量之间的统计关系。项目包括描述性分析、区域骑行量回归预测和高需求区域分类，并综合两类预测结果生成巡查名单。骑行出发量反映已发生的骑行活动，无法直接估计缺车量或未满足需求。

## 当前进度

- 项目概览、数据预处理、描述性统计和回归页面已接入厦门真实数据。建模数据包含 499 个活跃网格，训练、验证和测试集分别为 346、75 和 78 个网格。
- 回归页面支持多元线性回归与泊松回归，展示预测值、MAE、RMSE、参数解释和诊断图。默认使用人口密度、公交站数量和道路密度拟合线性回归，测试集评价默认关闭。
- 分类和综合分析页面有明确的模拟标识。正式分类交付后，两类预测将按 `region_id` 联接，生成优先巡查名单和复核标记。

## 环境与启动

开发环境为 Windows、R、RStudio 和 Git。从 R 或 RStudio 的控制台安装依赖。

```r
install.packages(c("shiny", "bslib", "ggplot2"), repos = "https://cloud.r-project.org")
```

将工作目录切换到包含本 README 的仓库根目录，然后启动。

```r
shiny::runApp("code", launch.browser = TRUE)
```

Windows PowerShell 也可从仓库根目录运行以下命令。若 Rscript 未加入 PATH，把 `Rscript` 替换为实际路径，并使用 PowerShell 的调用运算符 `&`。

```powershell
$env:LC_ALL = '.UTF-8'
Rscript --vanilla -e 'shiny::runApp("code", launch.browser = TRUE)'
```

如果依赖安装在独立的本地包目录，可在 RStudio 控制台启动应用前用 `.libPaths()` 加入该目录，或在 PowerShell 把 `R_LIBS_USER` 设为该目录的绝对路径。

## 本地验收

从仓库根目录运行以下脚本，分别检查厦门数据和空间划分、回归模型和页面、整站原型的公共接口。

```powershell
$env:LC_ALL = '.UTF-8'
Rscript --vanilla tests/xiamen.R
Rscript --vanilla tests/regression.R
Rscript --vanilla tests/smoke.R
```

启动 Shiny 后，确认概览显示 499 个厦门活跃区域，描述统计的图表随字段选择更新，回归页的默认验证集 MAE 约为 254.44。分类和综合分析页应显示模拟标识。

如需重新生成模拟数据，请从仓库根目录运行 `Rscript --vanilla code/R/generate_demo.R`。

## 目录

```text
code/app.R         Shiny 入口
code/R/            数据适配、描述统计、回归建模、演示数据与巡查逻辑
code/modules/      六个独立的 Shiny 页面
code/preprocessing/ 厦门数据清洗、空间聚合、特征匹配与读取
code/www/          Shiny 静态资源
data/raw/          原始数据目录
data/processed/    统一建模数据与划分
data/demo/         模拟输入、划分与预制预测
results/figures/   图表结果
results/models/    模型结果
tests/             本地验收测试
docs/              字段、接口与协作规范
presentation/      答辩 PPT
```

## 分工

| 成员 | 工作 |
|---|---|
| A · 组长（约 30%） | 仓库管理、架构和接口、Shiny 入口、巡查名单、系统整合、联调验收与最终交付 |
| B · 数据（约 24%） | 数据核验与处理、描述统计与可视化、字段字典、共享划分、相关页面 |
| C · 回归（约 23%） | 回归训练、诊断、评价、优化、解释与相关页面 |
| D · 分类（约 23%） | 高需求标签、分类训练、阈值、评价、优化、解释与相关页面 |

每人负责本模块的实现、自测、修复及对应报告和 PPT 内容，组长负责整合。

## 数据与后续工作

厦门数据统计 2020 年 12 月 21 至 25 日每天 06:00 至 10:00 的骑行出发量。订单聚合到约 500 米网格，建模样本覆盖观察期内有出发记录的区域。人口、设施和道路特征按区域匹配。数据按来源分表发布，由读取函数按 `region_id` 联接。最终建模与提交数据合计控制在 10 MB 内。详见 [数据署名、许可与字段说明](data/processed/README.md) 和 [模拟数据说明](data/demo/README.md)。

下一阶段接入 D 的正式分类结果。回归和分类使用同一份空间划分，组长负责联接预测、验收综合页面并整合课程交付。课程交付包括报告、答辩 PPT、完整数据和源代码，以及不超过 5 分钟的项目视频。

- [B 部分使用指南](docs/B_GUIDE.md)
- [C 部分使用指南](docs/C_GUIDE.md)
- [数据字段与共享划分](docs/DATA_SPEC.md)
- [模块接口与调用示例](docs/API_SPEC.md)
- [Git 协作流程](docs/CONTRIBUTING.md)

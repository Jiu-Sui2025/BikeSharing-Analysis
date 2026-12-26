# 城市共享单车需求预测与高需求区域识别

《统计分析与建模》课程期末项目。研究人口、商业与居住设施、学校、公共交通及道路等区域特征与共享单车骑行出发量之间的统计关系。项目包括描述性分析、区域骑行量回归预测和高需求区域分类，并综合两类预测结果生成巡查名单。骑行出发量反映已发生的骑行活动，无法直接估计缺车量或未满足需求。

## 当前进度

第一阶段已搭建六页中文 Shiny 原型、共享数据接口和巡查名单逻辑。页面使用明确标记的模拟数据。回归和分类页使用预制预测结果，正式模型、评价与解释待组员交付。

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

本地验收时安装的依赖位于 Git 忽略的 `.R-library/`。使用该目录时，可在 PowerShell 运行 `$env:R_LIBS_USER = (Resolve-Path .R-library).Path`。其他组员按自己的 R 环境安装依赖。

本地验收脚本和重新生成模拟数据的命令均从仓库根目录运行。

```powershell
Rscript --vanilla tests/smoke.R
Rscript --vanilla code/R/generate_demo.R
```

## 目录

```text
code/app.R         Shiny 入口
code/R/            数据适配、描述统计、演示数据与巡查逻辑
code/modules/      六个独立的 Shiny 页面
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

B 部分已生成厦门 499 个活跃网格的本地联调版。读取数据、运行自测和重建图表请看 [B 部分使用指南](docs/B_GUIDE.md)。数据按来源分表提供，使用前请阅读[数据署名与许可](data/processed/README.md)。最终建模与提交数据合计控制在 10 MB 内。模拟数据见 [data/demo/README.md](data/demo/README.md)。

B 交付统一数据、字段字典和区域划分后，C、D 可并行训练，A 负责接入预测及最终验收。课程交付包括报告、答辩 PPT、完整数据和源代码，以及不超过 5 分钟的项目视频。

- [数据字段与共享划分](docs/DATA_SPEC.md)
- [模块接口与调用示例](docs/API_SPEC.md)
- [Git 协作流程](docs/CONTRIBUTING.md)

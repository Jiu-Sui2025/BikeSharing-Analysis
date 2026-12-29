# 城市共享单车需求预测与高需求区域识别

《统计分析与建模》课程期末项目。研究人口、商业与居住设施、学校、公共交通及道路等区域特征与共享单车骑行出发量之间的统计关系。项目包括描述性分析、区域骑行量回归预测和高需求区域分类。骑行出发量反映已发生的骑行活动，无法直接估计缺车量或未满足需求。

## 当前进度

- 项目概览、数据预处理、描述性统计、回归和分类页面共用厦门 v1 的 499 个活跃网格，训练、验证和测试集分别为 346、75 和 78 个网格。
- 回归页面支持多元线性回归与泊松回归，展示预测值、MAE、RMSE、参数解释和诊断图。默认使用人口密度、公交站数量和道路密度拟合线性回归，测试集评价默认关闭。
- 高需求区域识别页使用七特征逻辑回归，在验证集上选择概率阈值，可查看训练集和验证集的评价结果。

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

## 数据展示

「数据预处理」页说明订单聚合、特征匹配、人口覆盖和共享划分。「描述性统计与可视化」页可查看早高峰趋势及空间热度、切换字段与横轴刻度，并比较环境特征和出发量。相关分析使用人口覆盖完整的网格。展开两页的专题图可查看全部厦门探索性图表，原图位于 [results/figures](results/figures/README.md)。

## 本地验收

从仓库根目录运行以下脚本，检查厦门数据和空间划分、回归和分类模型、页面与巡查接口。

```powershell
$env:LC_ALL = '.UTF-8'
Rscript --vanilla tests/xiamen.R
Rscript --vanilla tests/regression.R
Rscript --vanilla tests/smoke.R
Rscript --vanilla tests/classification.R
Rscript --vanilla tests/classification_xiamen.R
Rscript --vanilla tests/classification_features.R
Rscript --vanilla tests/classification_plan.R
Rscript --vanilla tests/classification_evaluation.R
Rscript --vanilla tests/classification_handoff.R
Rscript --vanilla tests/classification_page.R
```

启动 Shiny 后，确认概览显示 499 个厦门活跃区域，描述统计的图表随字段选择更新，回归页的默认验证集 MAE 约为 254.44，分类页的验证集准确率为 84.0%。

应用入口显式加载所需的 R 脚本。`code/R/_disable_autoload.R` 防止 Shiny 启动时自动运行批处理脚本。如需重新生成模拟数据，请从仓库根目录运行 `Rscript --vanilla code/R/generate_demo.R`。

## 高需求区域识别

厦门 v1 的[固定分类方案](code/R/classification_plan.R)采用七特征逻辑回归。在 78 个独立测试网格上判对 64 个，准确率为 82.05%，F1 为 0.7586，AUC 为 0.9286。详见[测试集汇总表](results/models/classification_test.csv)和 [D 部分使用指南](docs/D_GUIDE.md)。

运行 `Rscript --vanilla code/R/classification_plan.R` 可复现训练集与验证集结果。常规自测只核对已保存的测试集汇总。单独复现最终评价时使用 `Rscript --vanilla code/R/evaluate_classification.R --evaluate-test`，这会重写上述汇总表。

[巡查联调示例](docs/D_GUIDE.md#巡查联调)使用 C 提交 `5a3ed6a` 的回归预测与 D 的固定分类结果。离线联接 78 个测试网格，两个模型对其中 11 个网格的判断有分歧。常规联调自测使用模拟预测，无需 C 分支文件。

打开“高需求区域识别”页，默认查看厦门 v1 的 75 个验证网格。切换到固定阈值 0.5 可以对比命中、误报和漏报。勾选“只看误报和漏报”只筛选明细，不改变评价指标。切换到 346 个训练网格时，阈值对比仍基于验证集。可在“拟合诊断”查看当前使用的完整概率阈值。

页面使用 `classification_model_ui(id)` 和 `classification_model_server(id, prepared)`，复用 [分类训练接口](docs/API_SPEC.md#回归与分类训练)，不开启测试集评价。旧版预制结果展示函数保留在 `code/modules/classification.R`，便于兼容原型调用。

## 目录

```text
code/app.R         Shiny 入口
code/R/            数据适配、描述统计、回归与分类建模、演示数据与巡查逻辑
code/modules/      Shiny 页面模块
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

下一阶段由组长验收五个厦门数据页面并整合课程交付。课程交付包括报告、答辩 PPT、完整数据和源代码，以及不超过 5 分钟的项目视频。

- [B 部分使用指南](docs/B_GUIDE.md)
- [C 部分使用指南](docs/C_GUIDE.md)
- [D 部分使用指南](docs/D_GUIDE.md)
- [数据字段与共享划分](docs/DATA_SPEC.md)
- [模块接口与调用示例](docs/API_SPEC.md)
- [Git 协作流程](docs/CONTRIBUTING.md)

# 厦门早高峰试验图表

原始数据提供方为 **Xiamen shared bicycle operators via the Digital China Innovation Competition**。仅用于非商业学术研究与教学中的区域聚合分析，遵守[原使用条件及各图层许可](../../data/processed/README.md)。数据来源为 Johnvon 发布的 [Shared bicycle data](https://doi.org/10.5281/zenodo.17415891)，采用 [CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/) 许可。使用数据及由其改编的图表时请保留署名、来源和许可链接，注明修改，仅限非商业用途。

本组对 2020 年 12 月 21 至 25 日每日 06:00 至 10:00 的开关锁记录进行配对，提取出发点，按半小时和近似网格聚合，重新绘制了起点分布、出发密度、尺度对比和时段趋势四张图。空白区域不能直接解释为零需求。

## 复现

在仓库根目录下，将上述数据集解压到 data/raw/Xiamen，保留其原始子目录。安装 R 包 readxl 后运行以下代码。

~~~r
source("code/preprocessing/run_pilot.R", encoding = "UTF-8")
source("code/preprocessing/plot_pilot.R", encoding = "UTF-8")
source("code/preprocessing/pilot_features.R", encoding = "UTF-8")
~~~

图表保存在 results/figures，围栏与天气分析表保存在 data/interim/pilot。

# 数据来源与重建

## 主数据｜CodeBench 2017-2

数据来自巴西亚马孙联邦大学的真实编程课程，使用 1.81 版中的 2017 年第二学期。每个观测单位为一名学生的一份作业。[官方说明和样例](https://codebench.icomp.ufam.edu.br/dataset/) · [2017-2 直接下载](https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2017_2_v1.81.tar.gz)

| 原始文件 | 项目用到的字段 |
| --- | --- |
| `assessments/<作业>.data` | 作业开放和截止时间，筛出 Homework。 |
| `users/<学生>/codemirror/<作业>_<题>.log` | 有实际编辑的时点，按同一份作业合并各题。 |
| `users/<学生>/grades/<作业>.log` | 作业最终总分、题目总数、正确题数和评分摘要。 |

仓库已附 [R 生成的分析表](./codebench_2017_2.csv)，可以直接读入。共 1,115 条记录，覆盖 5 个班、63 份作业、167 个班内学生编号。总分和题数均齐全。按下面的描述分组口径，集中组有 86 条，分散组有 676 条，两组条数均在配对前统计。

### 用 R 生成分析表

在仓库根目录运行。Windows 可使用系统自带的 `tar.exe` 解压。数据特征计算由 R 完成。

```text
Rscript -e "options(timeout=max(600, getOption('timeout'))); dir.create('build', showWarnings=FALSE); download.file('https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2017_2_v1.81.tar.gz', 'build/cb_dataset_2017_2_v1.81.tar.gz', mode='wb')"
Rscript scripts/prepare_codebench.R build/cb_dataset_2017_2_v1.81.tar.gz build/codebench_2017_2.csv build
```

正式分析使用作业开放至截止期间的编辑事件。一个 5 分钟时段有实际编辑就记一次，以有编辑的时段数作为投入代理。最后 24 小时占比衡量集中程度。分散组仅用于展示，可按至少两天有编辑且最后 24 小时占比至多 50% 描述，集中组可按最后 24 小时占比至少 80% 描述。主要比较保留连续占比，并报告同份作业内有多少投入重叠和可配对记录。

成绩是评分记录中的整份作业最终总分，满分 10 分。二项模型用做对题数和其余题数，空白题算未做对。若评分日志的题数缺失，CSV 留空，由二项模型另行报告排除数量。若日志的已知正确题数超过总题数，脚本会报错，需核对对应原始记录。组内交接使用汇总 CSV、R 脚本和官方入口。原始代码、逐键日志与学生背景字段由官方归档提供。

### 分析表字段

| 字段 | 含义 |
| --- | --- |
| `semester`、`class_id`、`assignment_id`、`student_id` | 学期及重新编号的班级、作业和学生键。同一学生键仅在其班级内表示同一学生。 |
| `active_bins`、`late_bins`、`late_share`、`active_days` | 编辑时段总数、最后 24 小时的编辑时段数及占比、发生编辑的自然日数。时段中至少一次编辑落在最后 24 小时才计入 `late_bins`。保留至少两个编辑时段的记录。 |
| `grade` | 评分日志中的最终作业总分，取值 0–10。 |
| `correct`、`total`、`incorrect`、`blank` | 做对题数、总题数、错误题数和空白题数。缺失字段在 CSV 中留空，正式二项分析用 `total - correct` 作未做对题数。 |

### 补充学期｜2017-1、2018-1、2018-2

补充分析选择与 2017-2 相邻的 2017-1 和 2018-1，以及下一学年的第二学期 2018-2。各学期使用同一 1.81 版、同一 R 预处理和相同的配对阈值。学生键按学期和班级区分。仓库随附的是重新编号后的学生作业汇总表。[CodeBench 1.81 目录](https://codebench.icomp.ufam.edu.br/dataset/) · [实际纳入量](../results/codebench_supplement/semester_coverage.csv)

| 学期 | 官方原始包 | 下载包的 SHA-256 |
| --- | --- | --- |
| 2017-1 | [1.81 下载](https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2017_1_v1.81.tar.gz) | `CF8A9233B6464F688C9781B95930D7DF4D19F47327DAB1AEDBA6BA55D4337D63` |
| 2017-2 | [1.81 下载](https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2017_2_v1.81.tar.gz) | `545EEF0E7B04820D127BDAC3B5EDFD9FDA16CBB4617DB6F07C495BD30E5CACBA` |
| 2018-1 | [1.81 下载](https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2018_1_v1.81.tar.gz) | `6141ECAD9E93B58C981A0E47397811AAE946F00B0B3DD9D2173D861280506790` |
| 2018-2 | [1.81 下载](https://codebench.icomp.ufam.edu.br/dataset/files/cb_dataset_2018_2_v1.81.tar.gz) | `AA358355A2189A7D5D658C8A8E602D60CF83E0C85CCD9B04DDA6154715630ABE` |

原始包可放在 `build/codebench-archives/`。下面从下载后的原始包重新生成三个补充学期的 CSV。第四个参数指定文件夹中使用的学期标签，省略时仍按原口径处理 2017-2。

```text
Rscript scripts/prepare_codebench.R build/codebench-archives/cb_dataset_2017_1_v1.81.tar.gz data/codebench_2017_1.csv build 2017-1
Rscript scripts/prepare_codebench.R build/codebench-archives/cb_dataset_2018_1_v1.81.tar.gz data/codebench_2018_1.csv build 2018-1
Rscript scripts/prepare_codebench.R build/codebench-archives/cb_dataset_2018_2_v1.81.tar.gz data/codebench_2018_2.csv build 2018-2
```

使用随附的四个 CSV 运行补充分析只需 `Rscript scripts/supplement_codebench.R`。

## 另外查过的数据

| 数据 | 能观察到的内容 | 适用范围 |
| --- | --- | --- |
| [Coursera 心理学课程公开汇总表](https://github.com/pcarvalh/Self-regulated-spacing-online-class) | 按学生和单元汇总的学习会话数、学习天数、活动时间跨度和测验成绩。 | 可在会话数相近时比较学习天数与测验成绩。 |
| [OULAD 英国开放大学](https://research.stem.open.ac.uk/ouanalyse/dataset/) | 逐日点击次数、作业截止、实际提交与分数。日期以开课日为基准。 | 可研究点击节奏，点击属于平台互动量。 |
| [EdNet KT1](https://github.com/riiid/ednet) | KT1 记录题目出现时点、答题和用时，可连接题库取得参考答案。 | 可比较相近练习量下的分散练习与后续表现，原数据没有统一作业截止。 |
| [CS1 2021 按键数据](https://doi.org/10.7910/DVN/BVOF7S) | 44 名学生、8 次作业，含编程过程、截止日期和作业成绩。 | 同样贴近编程作业，规模较小。 |
| [排列组合随机实验](https://doi.org/10.3389/fpsyg.2020.00811) | 安排不同练习间隔和延迟测验，并附[公开实验数据](https://osf.io/f6jqp/)。 | 适合参照集中与分散练习的实验设计。 |

备选资料由各自公开来源下载。汇报和报告给出处，保留来源与版本。

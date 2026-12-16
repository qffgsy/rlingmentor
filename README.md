# rlingmentor ｜ R 语言学研究工作台

用同一份数据在 R 函数和本地 Shiny 工作台之间切换。课程版 1.1.0 提供 16 项任务、7 份合成数据和可下载的 R 脚本。适合第一次接触语料分析、古汉语标注和语言实验的同学。

**[课堂脚本](course/start.R)　·　[课程实验](course/lab.md)　·　[数据模板](examples/SCHEMA.md)　·　[下载安装包](https://github.com/qffgsy/rlingmentor/releases/tag/v1.1.0)**

## 第一次运行

R 4.1 或更高版本，建议使用近期 R 和 RStudio。在 R 控制台运行以下代码。需要网络下载包。只用分析函数时可省去 shiny、ggplot2。

```r
install.packages(c("remotes", "shiny", "ggplot2"), repos = "https://cloud.r-project.org")
remotes::install_github("qffgsy/rlingmentor@v1.1.0", upgrade = "never")
library(rlingmentor)
run_workbench()
```

用 RStudio 练习时，打开[课堂脚本](course/start.R)，点击 GitHub 文件右上方的下载按钮。安装完成后，在 RStudio 打开脚本，点击 Source 即可运行。示例会核对词频排行、搭配、关键词、活用反查、标注一致性和前后测六项结果。要修改参数，建议逐段运行。

工作台只在本机 127.0.0.1 运行。停止时在 RStudio 按 Esc。在示例模式选择“窗口搭配”，把“之”的窗口从 2 改成 1，观察“书”的次数。点击“复现脚本 R”可保存当前调用。

**手动安装**　若网络无法从 GitHub 直接安装，先下载发布页中的 `rlingmentor_1.1.0.tar.gz`，再运行 `install.packages(file.choose(), repos = NULL, type = "source")`。Windows R 4.6 用户还可下载 `rlingmentor_1.1.0.zip` 并将 type 改为 `"win.binary"`。GitHub 自动生成的 Source code ZIP 是项目目录压缩包，不能当作 Windows 二进制包安装。工作台需要另外安装 shiny 和 ggplot2。

**解压运行**　在仓库根目录可依次运行 `source("scripts/install.R")`、`source("scripts/smoke_test.R")` 和 `shiny::runApp("app", host="127.0.0.1")`。批量演示用 `Rscript scripts/demo.R`，输出位于 output-demo。安装依赖前请确认网络可用。

## 用三行 R 得到第一张表

```r
library(rlingmentor)
d <- ling_example("tokens")
target_frequency(d, "之", scale = 10000)
```

示例 A 组 14 个词中出现 4 次，B 组 20 个词中出现 2 次。下一步用 `kwic_table(d, "之", window=2)` 查看原句。用自己的数据时，把第二行换成 `d <- read_ling_csv(file.choose())`。

## 任务与函数

| 工作台 | run_task 的任务名 | 独立 R 函数 |
|---|---|---|
| 分词表转换 | import | as_token_table |
| 目标词频 | freq | target_frequency |
| 词频排行 | rank | frequency_rank |
| 语境检索 | kwic | kwic_table |
| 窗口搭配 | colloc | collocations |
| 关键词比较 | keywords | keywords |
| 文档级关键词 | doc_keywords | document_keyness |
| 连续词组 | ngram | ngram_rank |
| 文档分布 | dispersion | document_rates、document_dispersion |
| 词汇多样性 | diversity | lexical_diversity |
| 词性分布 | pos | pos_distribution |
| 词类活用反查 | reverse | reverse_lookup、transition_table |
| 标注一致性 | agreement | align_annotations、annotation_agreement、nominal_alpha |
| 前后测 | prepost | prepost_analysis |
| 元音空间 | vowel | normalize_vowels、plot_vowels |
| 反应时 | rt | rt_summary、plot_rt |

```r
ling_tasks()
out <- run_task("agreement", raters = c("Lin", "Wu"), with_plot = TRUE)
out$table
out$tables$disagreements
out$plot
?document_keyness
```

省略数据参数时会载入合成示例。程序分析已分词或已标注的数据。词表差异需要回到原文核查，不能自动确定古汉语活用或把前后测变化归因为教学效果。查看[计算细节与局限](course/lab.md)。

## 复现与反馈

本版在 Windows 11、R 4.6.1 上通过 `R CMD check --no-manual`，并对 16 项任务进行浏览器操作和导出重算。其他操作系统尚未实测。若遇到问题，请在 [Issues](https://github.com/qffgsy/rlingmentor/issues) 提供最小合成示例、报错和 R 版本，避免提交同学的成绩、姓名或未获准公开的语料。

本仓库用于同学下载和运行课程实验。使用范围见 [LICENSE](LICENSE)。

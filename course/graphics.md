# rlingmentor 1.3.0 科研制图指南

| 工作台任务 | run_task 名称 | 函数 | 合成 CSV |
|---|---|---|---|
| 目标词频 | `freq` | `target_frequency()` | [tokens](../inst/extdata/tokens.csv) |
| 词频排行 | `rank` | `frequency_rank()` | [tokens](../inst/extdata/tokens.csv) |
| 语境检索 KWIC | `kwic` | `kwic_table()` | [tokens](../inst/extdata/tokens.csv) |
| 窗口搭配 | `colloc` | `collocations()` | [tokens](../inst/extdata/tokens.csv) |
| 关键词比较 | `keywords` | `keywords()` | [tokens](../inst/extdata/tokens.csv) |
| 文档级关键词 | `doc_keywords` | `document_keyness()` | [tokens](../inst/extdata/tokens.csv) |
| 连续词组 | `ngram` | `ngram_rank()` | [tokens](../inst/extdata/tokens.csv) |
| 文档分布 | `dispersion` | `document_dispersion()` | [tokens](../inst/extdata/tokens.csv) |
| 词汇多样性 | `diversity` | `lexical_diversity()` | [tokens](../inst/extdata/tokens.csv) |
| 词性分布 | `pos` | `pos_distribution()` | [tokens](../inst/extdata/tokens.csv) |
| 词类活用反查 | `reverse` | `reverse_lookup()` | [annotation](../inst/extdata/annotation.csv) |
| 标注一致性 | `agreement` | `annotation_agreement()` | [ratings](../inst/extdata/ratings.csv) |
| 前后测分析 | `prepost` | `prepost_analysis()` | [prepost](../inst/extdata/prepost.csv) |
| 元音空间 | `vowel` | `normalize_vowels()` | [vowels](../inst/extdata/vowels.csv) |
| 反应时 | `rt` | `rt_summary()` | [trials](../inst/extdata/trials.csv) |
| 分词表转换 | `import` | `as_token_table()` | [sentences](../inst/extdata/sentences.csv) |
| 双对数秩频图 | `zipf` | `plot_zipf()` | [corpus](../inst/extdata/corpus.csv) |
| 词云 | `cloud` | `plot_wordcloud()` | [corpus](../inst/extdata/corpus.csv) |
| 文档位置条带 | `positions` | `plot_positions()` | [tokens](../inst/extdata/tokens.csv) |
| 语境对齐图 | `concordance` | `plot_concordance()` | [tokens](../inst/extdata/tokens.csv) |
| 语域与文档频率 | `register` | `plot_document_distribution()` | [corpus](../inst/extdata/corpus.csv) |
| 语料历时趋势 | `trend` | `plot_period_trend()` | [periods](../inst/extdata/periods.csv) |
| 搭配网络 | `network` | `plot_collocation_network()` | [tokens](../inst/extdata/tokens.csv) |
| 左右搭配点图 | `colloc_dot` | `plot_collocation_dots()` | [tokens](../inst/extdata/tokens.csv) |
| 词性比例点图 | `pos_dot` | `plot_pos_dots()` | [tokens](../inst/extdata/tokens.csv) |
| 词类迁移矩阵 | `matrix` | `plot_transition_matrix()` | [annotation_v1](../inst/extdata/annotation_v1.csv) |
| 词类流图 | `flow` | `plot_transition_flow()` | [annotation](../inst/extdata/annotation.csv) |
| 说话人元音区间 | `vowel_summary` | `plot_vowel_summary()` | [vowels](../inst/extdata/vowels.csv) |
| F0 基频轨迹 | `f0` | `plot_f0()` | [pitch](../inst/extdata/pitch.csv) |
| 时长分布 | `duration` | `plot_duration()` | [durations](../inst/extdata/durations.csv) |
| 反应时试次分布 | `rt_dist` | `plot_rt_distribution()` | [trials](../inst/extdata/trials.csv) |
| 参与者正确率 | `accuracy` | `plot_accuracy()` | [trials](../inst/extdata/trials.csv) |
| 变体选择比例 | `variants` | `plot_variants()` | [variants](../inst/extdata/variants.csv) |
| Likert 量表分布 | `likert` | `plot_likert()` | [likert](../inst/extdata/likert.csv) |
| 句法依存树 | `tree` | `plot_dependency_tree()` | [syntax](../inst/extdata/syntax.csv) |
| 依存关系统计 | `dependency` | `plot_dependency_distribution()` | [syntax](../inst/extdata/syntax.csv) |
| 模型估计森林图 | `forest` | `plot_forest()` | [estimates](../inst/extdata/estimates.csv) |
| 预测均值与区间 | `predictions` | `plot_predictions()` | [predictions](../inst/extdata/predictions.csv) |
| 线性模型诊断 | `diagnostics` | `plot_diagnostics()` | [regression](../inst/extdata/regression.csv) |
| 方言与变体地图 | `map` | `plot_dialect_map()` | [regions](../inst/extdata/regions.csv) |
| 主成分分析 PCA | `pca` | `plot_pca()` | [features](../inst/extdata/features.csv) |
| 对应分析 CA | `ca` | `plot_correspondence()` | [features](../inst/extdata/features.csv) |
| 层次聚类与热图 | `cluster` | `plot_clusters()` | [features](../inst/extdata/features.csv) |

## 先跑一个可复现的例子

点击 [制图脚本](figures.R) 右上方的下载按钮，在 RStudio 打开并运行。脚本创建一个新目录，保留旧文件。也可以使用以下最短流程。

```r
library(rlingmentor)
g <- classic_figures()
print(g$vowels_z)
out <- run_task("trend", level = .95, reps = 1000, seed = 42, with_plot = TRUE)
out$tables$periods
out$plot
export_figure(out$plot, "period-trend.pdf", width = 175, height = 110)
```

函数接受已经分词、已测量或人工标注的表。输入列详见[字段说明](../examples/SCHEMA.md)。所有示例均为合成数据。基础统计表只依赖 R 随附包，绘图需要 ggplot2。工作台还需 shiny。

## 原图与扩展图

- `classic_figures()` 一次返回 frequency、pos、vowels、vowels_z、rt 和 transition。保留经典配色、点形、轴向和图例。用 `style="course"` 选择 1.1.0 的简洁版。原版五行标注专用 `annotation_v1`，新版反查用 `annotation`。
- `plot_rank()` 可以选择计数或频率。每组图示数量受限，表格包含全部结果。对称关键词图用 `plot_keyword_effects()`，正值偏向目标组，负值偏向参照组。显著性请查校正结果。
- `plot_zipf()` 使用最小并列秩，横纵轴都取对数。气泡面积反映同一秩上有多少词形。示例 corpus.csv 是为图形教学生成的偏斜分布，无法用它验证真实语料的规律。词云用频数控制字号，精确比较请用表格。
- 位置条带把文档中的第 i 个词映射到 (i − 0.5) / N。先按输入顺序确定句子，再按句内序号排序，零命中文档也保留。语境对齐图只显示给定行数，完整命中见表。可对照 [quanteda 位置图说明](https://quanteda.io/reference/textplot_xray.html)。
- 搭配点图分别显示左右计数。网络用同句内不同词形的无向词位对，每对位置只计一次，宽度表示次数。中心词模式保留邻词之间的边。选词与布局相互独立。把 target 设为 NULL 可以查看全表高频词子网。
- 语域图先计算每篇的目标词相对频率。箱线保留全部文档点，橙点和 t 区间以独立文档为单位。历时图按期重抽文档并求均值，用分位数给出逐期区间。单篇不估区间，缺失期断线，间隔由 step 指定。若同一作者多次出现或存在匹配设计，需另行设计重采样。参见 [R 的 bootstrap 区间说明](https://stat.ethz.ch/R-manual/R-devel/library/boot/html/boot.ci.html)。
- 矩阵行比例按常类归一化，格内数字是次数。流图要求每个词位只有一条起止记录，置信度筛选会去掉无分记录，检查 audit 表。句法图只收基本树，请先按 [Universal Dependencies 格式](https://universaldependencies.org/format.html) 处理多词范围 ID 与空节点。箭头从中心词指向依存词，长度为序号差的绝对值，根不参与距离统计。

## 语音、反应时与量表

- 元音双轴反向。普通图保留单次测量，区间图以说话人为单位。十字给出两轴分别计算的均值 t 区间，不能当作联合置信椭圆。
- F0 先在共同的归一化时间网格内求每位说话人的均值。半音使用 12 × log₂(F0 / 参考频率)。0 与空值按无声或缺测汇总，个体轨迹按缺口分段。均值带为逐点说话人 t 区间，不处理整条曲线的多重比较。参见 [Praat 的半音与频率换算](https://praat.org/manual/_semitonesToHertz_.html)。需要从音频提取声学参数时，请先完成独立测量。
- 时长图叠加试次、说话人及等权均值。反应时图分为保留试次的直方图与参与者条件均值。对数坐标不改变毫秒筛选界限。正确率分母保留错误试次，先按人求比例。样本没有变异时不画区间。接近边界时应另用适合设计的二项模型，描述性 t 区间可能超出可行界限。
- 变体选择用独立二项机会的 Wilson 区间，与 [R 的 prop.test](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/prop.test.html) 关闭连续性校正时核对。聚类试次需要分层模型。Likert 支持 3 到 9 级，奇数级量表在中间等级内部左右等分，缺答按题列出。

## 模型、地图与多变量

```r
d <- ling_example("regression")
fit <- lm(score ~ course * practice, data = d)
tab <- model_intervals(fit, reference = "A at practice 0")
plot_forest(tab[tab$term != "(Intercept)", ])
g <- expand.grid(practice = 0:6, course = c("A", "B"))
plot_predictions(prediction_intervals(fit, g, "practice", "course"))
```

- 对满秩单响应 lm 和 glm 计算估计表。二项和 Poisson GLM 使用 Wald 区间，其余使用残差自由度对应的 t 临界值。支持 log 或 logit 链接下的指数化。连续预测用曲线和均值置信带，分类预测设 `continuous=FALSE`。模型网格先在链接尺度求区间，再做逆变换。外部模型或边际均值可整理成 estimates、predictions 两种模板。工作台诊断拟合普通线性回归及可选交互，诊断不代替设计审查。参见 [R 的 GLM 预测文档](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/predict.glm.html)。
- 区域图只使用 WGS84 汇总中心。无底图时用中纬度校正经纬度比例，点面积表示发音人数。人数低于指定阈值的地区从图和结果表中排除。请在导入前聚合、匿名化并确认授权。原始数据检查页仍展示本机输入。自备合法底图时用 `plot_dialect_map(d, basemap = regions_sf, source = "来源与许可")`，对象须有已知 CRS。参见 [sf 坐标变换文档](https://r-spatial.github.io/sf/reference/st_transform.html)。
- `document_features(d, field="pos")` 把词表转换为文档计数矩阵。列数限制会改变入选特征的合计。PCA 默认先转篇内比例，再标准化特征。查看数据表中的 scores、loadings、variance、features，核对零方差列。参见 [R 的 prcomp 文档](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/prcomp.html)。
- 对应分析对计数矩阵的独立模型标准化残差做奇异值分解，行列均展示主坐标。请分别比较文档与文档、特征与特征。两类点的几何距离没有直接的相似性解释。参见 [ca 技术说明](https://cran.r-project.org/web/packages/ca/refman/ca.html)。
- 聚类用欧氏距离，可选择 Ward.D2、single、average 或 complete 连接。图中颜色只表示截树后的簇，不是空间或时间顺序。连接方法、尺度和特征抽取都可能改变结果。参见 [R 的 hclust 文档](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/hclust.html)。

## 复用示例模板

在合成示例模式下下载目标任务的 CSV，直接切换到本机 CSV 并重新导入，可复查同一份结果。以森林图为例，B vs A 的下限约为 −0.436，区间跨过零。请将下限保留为数值。如果沿用旧版工作台导出的模板时该数字前多了单引号，请重新下载 1.3.0 的模板。自己的标识、词形与证据等文本字段仍保留表格公式防护。为保持原始类型可另存 RDS。

## 交付图形和数据

```r
p <- plot_f0(ling_example("pitch"), unit = "semitones", reference = 150)
export_figure(p, "pitch.png", width = 160, height = 110, dpi = 300)
export_figure(p, "pitch.tiff", width = 160, height = 110, dpi = 600)
export_figure(p, "pitch.pdf")
export_figure(p, "pitch.svg")
check_figure_font("sans")
```

尺寸以毫米为单位。位图支持 72 至 1200 dpi，每张上限 6000 万像素。TIFF 使用 LZW。PDF 需要 Cairo，SVG 需要 svglite，字形检查使用 systemfonts。坐标轴和标题可设 family，单独的文字图层可能需另设字体。图层和字号可继续用 ggplot2 修改，保存时默认拒绝覆盖。复现时记录图源、种子、分析单位、筛选参数与软件版本。详见 [ggsave 文档](https://ggplot2.tidyverse.org/reference/ggsave.html)。

## 1.3.0 制图实验

先用原样式得到基准图，再从同一对象创建变体。主题参数 `theme` 取 `academic`、`journal`、`editorial`、`ink`、`song`、`japanese`、`nordic`、`ocean`、`botanical`、`midnight`、`geometry` 或 `rhythm`。用途 `purpose` 取 `scientific`、`presentation` 或 `artistic`。图层参数、显式连续色标或有科学含义的编码需要逐项核对。

```r
library(rlingmentor)
x <- run_task("network", target = "书", with_plot = TRUE)
p <- ling_style(x$plot, "ink", "artistic", base_size = 13,
                accent = "#A64036", background = "#F6F3EB")
print(p)
print(ling_visual_check(p, sample_text = "书 F2"))
print(ling_gallery(id = 10, render = TRUE))
# 选择可写的新文件名，已有同名文件时改名
# ling_export(p, "my_network", c("png","pdf"), width = 180, height = 125)
```

`ling_gallery()` 返回含代码与 CSV 实际路径的目录。`ling_palette()` 提供分类、顺序和发散色标。`ling_annotate()` 使用数据坐标。多面板请先逐图设计，再用 `ling_compose()` 组合。检查每个目标设备下的字体、分组顺序、刻度方向及标注。十项提示均需要人工核对。

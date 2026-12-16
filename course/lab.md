# 一节 R 课的语言学实验

配套 [课堂脚本](start.R) 和 [科研制图指南](graphics.md) 提供逐段练习及图形参数。

先用 `library(rlingmentor)` 载入包。若使用解压目录，可以在根目录改用 `source("scripts/core.R", encoding="UTF-8")` 和 `source("scripts/plots.R", encoding="UTF-8")`。本页数据全部为自拟示例，只说明方法。把每段代码放进 RStudio，先预测结果，再执行和修改。

## 1　“之”在两组里的频率相同吗

```r
d <- ling_example()
str(d)
head(as_token_table(ling_example("sentences")))
frequency_rank(d, top = 1)
target_frequency(d, "之", scale = 10000)
document_rates(d, "之")
document_dispersion(d, "之")
```

A 组 14 个词中有 4 个“之”，B 组 20 个词中有 2 个。每万词频率分别约为 2857 和 1000。B 组的词都只出现两次，前一名会保留全部并列项。共 4 篇中有 3 篇出现“之”，覆盖率为 75%。DP 为命中份额和篇幅份额之差的绝对值之和的一半。

**试一试**　加入 `exclude = "之"` 再看排行。其他词的分母不变。把 d 先筛到只剩目标词会错误地得到 100% 占比。

## 2　“书”和“之”相邻几次

```r
kwic_table(d, "之", window = 2)
collocations(d, "之", window = 2, min_n = 2)
collocations(d, "之", window = 1, direction = "left")
head(ngram_rank(d, n = 2))
lexical_diversity(d, window = 5)
```

双向两词窗口里“书”共现 4 次，左、右各 2 次。全语料合格的有向位置对 M 为 88，其中以“之”为中心的位置对 X 为 18，以“书”为邻词的位置对 Y 为 14。期望共现次数为 XY/M，MI 为 log₂(实测/期望)，本例是 0.482。logDice 为 14 + log₂(2 × 实测 / (X + Y))，本例是 12。分母按窗口内可用位置对定义，不能和用原始单词频数作边际的实现直接比值。不同位置的相同词形也可搭配。

**试一试**　把方向设成 right 并回看原句。n-gram 要求同句连续，允许重叠。MATTR 在每篇文档内滑动，可以跨同一文档的句界，样本不足窗口时为 NA。

## 3　把“词”和“篇”作为不同的观察单位

```r
k <- keywords(d, "A", "B", test = "fisher")
k[k$token == "之", ]
u <- document_keyness(d, "A", "B")
u[u$token == "之", ]
```

- 词级比较把“该词 / 其他词”与组别交叉成 2 × 2 表。signed_G2 是有方向的四格似然比统计量，零格贡献为零。检验可用近似 G² 或双侧 Fisher。log_ratio 是两组平滑比例之比取 log₂。每组平滑比例为 (n + s × q) / (N + s)，q 是两组合并比例，s 默认 1。平滑不改动检验计数。BH 校正在最低频次筛选前对全部词形进行。sparse 为真表示有期望数小于 5。
- 文档级比较先算每篇的每万词频率，再求组内等权均值。“之”在 A、B 两组分别为 2916.67 和 833.33。绝对均值差是双侧置换统计量。4 篇分成 2 加 2 只有 6 种分法，2 种达到观测差异，原始 p 为 1/3。若分法超过上限，则按给定种子随机重排组别，p 为 (达到或超过的次数 + 1) / (置换次数 + 1)。
- 文档需相互独立且组别可交换。若多篇出自同一作者、成对匹配或分层抽样，先另行设计分析。两种检验都无法弥补抽样偏差。

**试一试**　交换 A 和 B。比较方向反转，双侧 p 值保持不变。

## 4　从语境词类反查人工证据

```r
pos_distribution(d)
a <- ling_example("annotation")
h <- reverse_lookup(a, "NOUN", "VERB", window = 2)
h[c("doc_id", "left", "token", "right", "construction", "evidence")]
reverse_lookup(a, construction = "N_to_V", min_confidence = 0.9)
transition_table(a)
```

NOUN 到 VERB 有 3 条，其中 2 条构式标为 N_to_V。再要求置信度至少 0.9，就只剩“客 衣 帛”中的“衣”。上下文取自完整句子。热图颜色表示常类内的行比例，格内数字是次数。语境功能和构式要分开判断。保留争议项、版本与判断证据。

## 5　两位标注者究竟在哪些条目上有分歧

```r
r <- ling_example("ratings")
g <- annotation_agreement(r, c("Lin", "Wu"))
g$summary
g$confusion
g$disagreements
g$missing
nominal_alpha(r)
```

两人共同标完 12 条，其中 10 条一致。原始一致率为 83.33%，按各自类别比例得到的期望一致率为 35.42%。κ = (观察一致率 − 期望一致率) / (1 − 期望一致率)，本例为 0.742。缺失的第 13 条不计作分歧。若所有人都只用同一标签，κ 无定义。

全体三人的名义尺度 α 为 0.763。其观察分歧对同一单元的有序配对按 1/(有效标签数 − 1) 加权，期望分歧以可配对标签总体的无放回抽样为基础。两位标注者各有一张词表时，先运行 `align_annotations(a, b, field="pos_context")`，再将结果交给 `annotation_agreement()`。同位置词形不一致时先回查切分，不能仅按行号拼接。

## 6　同一人的两次测量如何比较

```r
p <- prepost_analysis(ling_example("prepost"))
p$excluded
p$summary
p$contrast
plot_prepost(p)
```

按 ID 配对，18 人中有 16 人两次都参加。A、B 两组完整样本各 8 人。后测减前测，平均变化分别为 6.00 和 2.25 分。组间增量差为 3.75 分，Welch 95% 区间约为 0.21 至 7.29 分。组间比较要求两组独立。配对 t 检验针对均值变化，检查差值分布和个体独立性。dz 用差值均值除以差值的样本标准差。符号检验只比较正负方向，忽略零差。未随机分组不能据此归因于教学方法。

## 7　语音、反应时和复现

```r
v <- ling_example("vowels")
plot_vowels(v, normalized = TRUE)
s <- rt_summary(ling_example("trials"), lower = 200, upper = 2000)
s$audit
plot_rt(s$by_participant)
z <- run_task("colloc", d, target = "之", window = 2, with_plot = TRUE)
names(z$tables)
z$plot
sessionInfo()
```

原始共振峰用 Hz，按说话人标准化后是标准差单位。RT 保留界内正确试次，96 次中排除 8 次错误和 2 次正确但超范围的观测。条件均值按人汇总。实际研究需预先规定筛选规则，重复测量可进一步考虑参与者和项目的层级结构。

界面中的“当前表 CSV”导出当前子表的完整结果。“全部表 RDS”可通过 `readRDS(file.choose())` 恢复参数、结果表和会话信息。复现脚本不内嵌上传的数据，运行时需重新选择原文件。分享前检查是否有标识符、证据原文或个人信息。

## 方法出处与进一步阅读

- [Rychlý 的 logDice 原文](https://www.sketchengine.eu/wp-content/uploads/2015/03/Lexicographer-Friendly_2008.pdf) 与 [Sketch Engine 的统计口径](https://www.sketchengine.eu/wp-content/uploads/ske-statistics.pdf) 说明关联度。上文单列了本包的位置对定义。
- [Lancaster 关键词与效应量说明](https://ucrel.lancs.ac.uk/llwizard.html) 供方法对照。本包采用完整四格表和合并比例平滑。
- [R 中的多重校正](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/p.adjust.html) 和 [t 检验](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/t.test.html) 说明参数和返回值。
- [Cohen κ 的定义](https://scikit-learn.org/stable/modules/generated/sklearn.metrics.cohen_kappa_score.html) 与 [Krippendorff 的 α 计算说明](https://www.asc.upenn.edu/sites/default/files/2021-03/Computing%20Krippendorff%27s%20Alpha-Reliability.pdf) 可用于手工复核。

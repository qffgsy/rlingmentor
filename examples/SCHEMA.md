# CSV 输入与缺失规则

20 份示例都是自拟教学材料。示例 ID 与分数不对应真实人员。CSV 使用 UTF-8，可带 BOM。空字段表示缺失，文本 NA 保留。先在 R 中检查 str(d)，避免电子表格把编号 001 改成 1。按字段名称匹配，不依赖列顺序。

| 模板 | 一行的含义 | 必需字段和检查 |
|---|---|---|
| sentences.csv | 一句已分词文本 | doc_id、sent_id、group、text。句键唯一，词之间用空白分隔 |
| tokens.csv | 一个词 | doc_id、sent_id、token_id、token、group。每篇只属一组，文档、句、句内正整数序号三列联合唯一。词性分析再加 pos |
| annotation.csv | 一个经人工标注的词 | 同词表，不要求 pos。另加 pos_base、pos_context、construction、evidence。可带 confidence（0 到 1）和 scheme_version |
| ratings.csv | 一位标注者对一项的判断 | unit_id、rater、label。前两列联合唯一。缺失标签不参与配对。至少两位标注者，未决项可明确标为 uncertain |
| prepost.csv | 一人一行，或一人在一个时点一行 | 宽表 participant_id、pre、post。长表 participant_id、time、score，time 取 pre 或 post。可带 group，每个 ID 只能属于一组。允许缺测，拒绝重复配对 |
| vowels.csv | 一次元音测量 | speaker_id、vowel、F1、F2。频率为正数 Hz。每位说话人至少两个元音类别且各共振峰有变异才可标准化 |
| trials.csv | 一个实验试次 | participant_id、item_id、condition、rt_ms、correct。时长为正数毫秒，正确性为 0 或 1 |
| annotation_v1.csv | 原版五行示例中的一个词 | 同 annotation，不含置信度，专供原版迁移矩阵复现 |
| corpus.csv | 一个合成词位 | 同 tokens 的核心五列。30 篇 4254 词次，仅用于教学分布，不代表自然语言 |
| periods.csv | 某期的一篇独立文档 | doc_id 唯一，period 为等间距整数期号，0 ≤ hits ≤ total，total 为正整数。缺失期留空档 |
| pitch.csv | 一次发音的一个采样点 | speaker_id、condition、item_id、time_norm 四列联合唯一。time_norm 在 0 到 1，F0 为 Hz。未发声记 0 或留空。使用共同采样网格 |
| durations.csv | 一次发音 | speaker_id、item_id、condition 联合唯一，duration_ms 为正数。重复项目须给出不同试次号 |
| variants.csv | 一个比较组 | group 唯一，hits 和 total 为非负整数，分母大于 0。区间需独立二项机会 |
| regions.csv | 一个聚合地区 | region 唯一，lon、lat 按 WGS84 经度在前，speakers 为说话人数，hits / total 为地区变体比例。避免个人坐标与可识别编号 |
| likert.csv | 一人对一题的回答 | respondent_id 与 item 联合唯一，response 为 1 到 K 的整数。K 支持 3 至 9。缺答需保留行并将回答留空 |
| syntax.csv | 依存树中的一个词 | doc_id、sent_id、token_id、token、head_id、relation。每句 token_id 从 1 连续计数，唯一根的 head_id 为 0、relation 为 root。先处理多词范围和空节点 |
| estimates.csv | 一个模型参数 | term 唯一，estimate、lower、upper、level、scale、reference。全表共用尺度、置信水平和参考说明。可选 null 为 0 或 1 |
| predictions.csv | 一个条件下的预测点 | group、x 联合唯一，estimate、lower、upper、level、scale。区间与估计同尺度 |
| regression.csv | 一次独立观测 | 示例为 id、practice、course、score。可改选两列数值与一个可选分组，拟合线性关系及交互 |
| features.csv | 一篇文档的特征向量 | doc_id 唯一，group 可选，其他列为非负数值。对应分析要求整数计数。不得有全零行。不要混入年代或编号等元数据 |

## 确定分析范围

原表应当先按研究方案处理标点、大小写、繁简字与词形。分析函数精确匹配，不自行合并。按句界截断的窗口使用排序后的有效词位，编号的空档不补词。MATTR 跨同一文档内的句子按首次出现顺序滑动，输入前按原文排列各句。

- 词频排行隐藏某词时仍用所有词作分母。无命中时目标词频返回 0，DP 为 NA。
- 反查时用完整句子，未决项目保留明确标签；如果只输入已标出的候选词，则不能据此还原原句或估计全语料发生率。confidence 缺失时仅在启用阈值的情况下排除。
- 一致性按单元配对，缺失记录单列。多标注者的 α 按名义尺度处理，至少两份有效标签才参与计算。
- 前后测只对完整配对计算均值和增量。缺失原因列在 excluded，单人组或差值无变异时不报告配对 t 统计推断。
- 界面单文件上限 5 MB。输入不发送到第三方。导出 CSV 中疑似公式的文本加单引号，精确交换数据建议使用 RDS。

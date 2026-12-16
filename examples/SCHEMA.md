# CSV 输入与缺失规则

七份示例都是自拟教学材料。示例 ID 与分数不对应真实人员。CSV 使用 UTF-8，可带 BOM。空字段表示缺失，文本 NA 保留。先在 R 中检查 str(d)，避免电子表格把编号 001 改成 1。按字段名称匹配，不依赖列顺序。

| 模板 | 一行的含义 | 必需字段和检查 |
|---|---|---|
| sentences.csv | 一句已分词文本 | doc_id、sent_id、group、text。句键唯一，词之间用空白分隔 |
| tokens.csv | 一个词 | doc_id、sent_id、token_id、token、group。每篇只属一组，文档、句、句内正整数序号三列联合唯一。词性分析再加 pos |
| annotation.csv | 一个经人工标注的词 | 同词表，不要求 pos。另加 pos_base、pos_context、construction、evidence。可带 confidence（0 到 1）和 scheme_version |
| ratings.csv | 一位标注者对一项的判断 | unit_id、rater、label。前两列联合唯一。缺失标签不参与配对。至少两位标注者，未决项可明确标为 uncertain |
| prepost.csv | 一人一行，或一人在一个时点一行 | 宽表 participant_id、pre、post。长表 participant_id、time、score，time 取 pre 或 post。可带 group，每个 ID 只能属于一组。允许缺测，拒绝重复配对 |
| vowels.csv | 一次元音测量 | speaker_id、vowel、F1、F2。频率为正数 Hz。每位说话人至少两个元音类别且各共振峰有变异才可标准化 |
| trials.csv | 一个实验试次 | participant_id、item_id、condition、rt_ms、correct。时长为正数毫秒，正确性为 0 或 1 |

## 确定分析范围

原表应当先按研究方案处理标点、大小写、繁简字与词形。分析函数精确匹配，不自行合并。按句界截断的窗口使用排序后的有效词位，编号的空档不补词。MATTR 跨同一文档内的句子按首次出现顺序滑动，输入前按原文排列各句。

- 词频排行隐藏某词时仍用所有词作分母。无命中时目标词频返回 0，DP 为 NA。
- 反查时用完整句子，未决项目保留明确标签；如果只输入已标出的候选词，则不能据此还原原句或估计全语料发生率。confidence 缺失时仅在启用阈值的情况下排除。
- 一致性按单元配对，缺失记录单列。多标注者的 α 按名义尺度处理，至少两份有效标签才参与计算。
- 前后测只对完整配对计算均值和增量。缺失原因列在 excluded，单人组或差值无变异时不报告配对 t 统计推断。
- 界面单文件上限 5 MB。输入不发送到第三方。导出 CSV 中疑似公式的文本加单引号，精确交换数据建议使用 RDS。

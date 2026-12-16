# rlingmentor 1.1.0 | RStudio 课堂实验
# 全部数据都是合成示例。先用原参数运行一次，核对通过后再改参数。
# 在 RStudio 用 Ctrl + Enter 运行选中行，或点 Source 运行全文。
# macOS 用 Command + Enter。脚本不要求切换工作目录。

# 第一次运行前，请去掉下面两条安装命令开头的注释符并执行。
# install.packages(c("remotes", "shiny", "ggplot2"), repos = "https://cloud.r-project.org")
# remotes::install_github("qffgsy/rlingmentor@v1.1.0", upgrade = "never")

# 0. 准备词表 ----
library(rlingmentor)
print(ling_tasks())
d <- ling_example("tokens")
check_tokens(d)
print(head(d))
print(head(as_token_table(ling_example("sentences"))))
# 换成自己的文件时，可用 d <- read_ling_csv(file.choose())。
# 以下核对只适用于原示例。

# 1. 词频排行 | 为什么只取第一名还会返回多行 ----
print(target_frequency(d, "之", scale = 10000))
first <- frequency_rank(d, top = 1)
print(first)
# 试一试，加上 exclude = "之"，观察 rank 和整组分母 N。

# 2. 窗口搭配 | 怎样回到原句检查共现 ----
print(kwic_table(d, "之", window = 2))
pairs2 <- collocations(d, "之", window = 2, min_n = 2)
print(pairs2)
# 试一试，加上 direction = "left"，再把窗口缩到 1。

# 3. 关键词 | 换成篇章做比较，结果会相同吗 ----
words <- keywords(d, "A", "B", test = "fisher")
docs <- document_keyness(d, "A", "B")
print(words[words$token == "之", ])
print(docs[docs$token == "之", ])
# 试一试，对调 A 和 B。观察哪些数变号，哪些数保持不变。

# 4. 词类活用 | 哪一条“衣”的标注符合条件 ----
a <- ling_example("annotation")
hit <- reverse_lookup(a, construction = "N_to_V", min_confidence = 0.9, window = 2)
print(hit[c("doc_id", "left", "token", "right", "evidence")])
print(transition_table(a))
# 试一试，去掉置信度限制。阅读证据，再判断该例是否确实符合构式。

# 5. 标注一致性 | 缺标和分歧怎样分开处理 ----
r <- ling_example("ratings")
g <- annotation_agreement(r, c("Lin", "Wu"))
print(g$summary)
print(g$confusion)
print(g$disagreements)
print(g$missing)
print(nominal_alpha(r))
# 两人的 Cohen κ 和全体标注者的名义尺度 α 使用的配对信息不同。

# 6. 前后测 | A 和 B 哪一组的平均增量更大 ----
p <- prepost_analysis(ling_example("prepost"))
print(p$excluded)
print(p$summary)
print(p$contrast)
# 先核对哪些学生有完整配对。两组增量之差看 contrast 中的 difference。

# 核对本次练习 | 改了数据或参数后可以跳过这一节 ----
checks <- c(
  "词频并列" = sum(first$group == "B") == 10 && all(first$rank == 1),
  "左右搭配" = any(pairs2$token == "书" & pairs2$left == 2 & pairs2$right == 2),
  "关键词校正" = nrow(words) == 14 && all(words$p_adj > 0.05),
  "活用反查" = nrow(hit) == 1 && hit$token == "衣",
  "标注一致性" = g$summary$paired == 12 && round(g$summary$kappa, 3) == 0.742,
  "两组增量差" = all(p$summary$paired == 8) && p$contrast$difference == 3.75
)
print(checks)
if (!isTRUE(all(checks))) {
  warning("有结果与原示例不同，请核对改动、数据和包版本。")
} else {
  message("六项核对均已通过。试着完成最后一道练习。")
}

# 拓展 | 连续词组、分布、词汇多样性和词性 ----
print(head(ngram_rank(d, n = 2)))
print(document_rates(d, "之"))
print(document_dispersion(d, "之"))
print(lexical_diversity(d, window = 5))
print(pos_distribution(d))

# 拓展 | 反应时与元音空间 ----
s <- rt_summary(ling_example("trials"), 200, 2000)
print(s$audit)
v <- ling_example("vowels")
print(head(normalize_vowels(v)))
if (interactive() && requireNamespace("ggplot2", quietly = TRUE)) {
  print(plot_prepost(p))
  print(plot_vowels(v))
  print(plot_rt(s$by_participant))
}

# 末页练习 | 以“书”为中心，“之”在左右各出现几次 ----
# 先写下预测，再运行下面三行。选一条原句和同伴说明判断依据。
out <- run_task("colloc", d, target = "书", window = 1)
print(out$table)
print(kwic_table(d, "书", window = 1))

# 可选 | 单独选中下一行，去掉注释符运行。按 Esc 返回 RStudio。
# run_workbench()

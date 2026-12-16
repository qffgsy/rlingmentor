# rlingmentor 1.2.1 ｜ 科研绘图实验
# 在 RStudio 中打开，点击 Source。示例均为合成数据。
# 首次安装时请单独运行下列命令。
# install.packages(c("remotes","ggplot2","shiny","ragg","svglite","systemfonts","ggrepel"))
# remotes::install_github("qffgsy/rlingmentor@v1.2.1",upgrade="never")
library(rlingmentor)
stopifnot(packageVersion("rlingmentor") >= "1.2.1")
print(ling_tasks())

# 1. 原版六图 ------------------------------------------------------------
classic <- classic_figures()
print(names(classic))
# 在 Plots 窗格查看 print(classic$vowels_z)。用 classic_figures(style = "course")
# 得到 1.1.0 的简洁样式。替换自己的数据可写 classic_figures(d, a, v, r)。
folder <- tempfile("rlingmentor-figures-",tmpdir=getwd())
stopifnot(dir.create(folder))
save_plot <- function(p,name) export_figure(p,file.path(folder,paste0(name,".png")))
for(nm in names(classic)) save_plot(classic[[nm]],nm)

# 2. 按研究问题取图和数据 -----------------------------------------------
d <- ling_example("tokens")
network <- run_task("network",d,target="之",window=2,min_n=1,seed=42,with_plot=TRUE)
print(network$tables$edges)
print(network$tables$nodes)
save_plot(network$plot,"network")
# 看看把窗口改成 1 后，哪些边消失，再核对原句。
print(kwic_table(d,"之",window=2))
save_plot(plot_period_trend(ling_example("periods"),step=1),"trend")
save_plot(plot_transition_flow(ling_example("annotation")),"flow")
save_plot(plot_dependency_tree(ling_example("syntax"),sentence=1),"tree")

# 3. 用指定参考频率画半音轨迹 -------------------------------------------
pitch <- ling_example("pitch")
p <- plot_f0(pitch,unit="semitones",reference=150,view="mean")
save_plot(p,"semitones")
if (capabilities("cairo")) export_figure(p,file.path(folder,"semitones.pdf"))
if (requireNamespace("svglite",quietly=TRUE)) export_figure(p,file.path(folder,"semitones.svg"))
if (capabilities("tiff")) export_figure(p,file.path(folder,"semitones.tiff"),dpi=300)
if (requireNamespace("systemfonts",quietly=TRUE)) print(check_figure_font("sans"))

# 4. 同一模型分别画系数和预测均值 ---------------------------------------
reg <- ling_example("regression")
fit <- lm(score ~ course * practice, data=reg)
effects <- model_intervals(fit,reference="A at practice 0",level=.95)
print(effects)
# 截距是基线分数。本图只展示组差、练习斜率与交互。
save_plot(plot_forest(effects[effects$term!="(Intercept)",]),"effects")
grid <- expand.grid(practice=0:6,course=c("A","B"))
pred <- prediction_intervals(fit,grid,x="practice",group="course")
save_plot(plot_predictions(pred),"means")

# 5. 解释方差与惯量的区别 ------------------------------------------------
x <- ling_example("features")
pc <- run_task("pca",x,with_plot=TRUE)
print(pc$tables$variance)
print(pc$tables$loadings)
save_plot(pc$plot,"pca")
save_plot(plot_correspondence(x),"ca")
save_plot(plot_clusters(x,k=3,view="heatmap"),"cluster")
# 换已分词语料时，可先 x <- document_features(d, field="pos") 构建计数矩阵。

# 6. 保存本次参数与软件版本 ---------------------------------------------
write.csv(network$tables$edges,file.path(folder,"network-edges.csv"),row.names=FALSE,fileEncoding="UTF-8")
saveRDS(network[c("parameters","tables")],file.path(folder,"network.rds"))
writeLines(capture.output(sessionInfo()),file.path(folder,"sessionInfo.txt"))
if (interactive()) print(p)
message("结果目录 ",normalizePath(folder,winslash="/"))
# 打开工作台后，在“制图与导出”选择版面尺寸与格式。
# run_workbench()

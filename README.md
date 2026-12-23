# rlingmentor ｜ R 语言学研究与科研制图

用一份数据练习 R，也能把同样的分析带回自己的研究。1.3.0 提供 **43 项工作台任务、原有 36 个绘图函数和 20 份合成示例**。41 项任务可直接出图。分词表转换和 KWIC 以表格返回，需要对齐文字时可选语境对齐图。

[1.3.0 更新](NEWS.md)　·　[课堂脚本](course/start.R)　·　[制图脚本](course/figures.R)　·　[43 项任务索引](course/graphics.md)　·　[字段模板](examples/SCHEMA.md)

![工作台实际绘图示例，按同句词位对统计的搭配网络与以说话人为单位的基频轨迹](course/preview.png)

上图取自本包合成数据。左图的线宽表示同句窗口内共现的次数，右图的粗线表示说话人等权均值。

## 这一版怎样选用

本地发行版以同一份 R 源码包支持两种用法。学生从跟做包的 `先打开我.html` 和 `rlingmentor课堂讲义.md` 进入，AI 读技能目录内的 `SKILL.md`。全包现有 80 个公开函数。原有 72 个入口继续可用，`ling_theme()` 保留旧参数。新增的 8 个入口支持主题色、图层设计、组图、标注、导出、图库、视觉检查和文字需求解析。

## 从 GitHub 安装

```r
# 首次使用 remotes 时，先运行 install.packages("remotes")
remotes::install_github("qffgsy/rlingmentor@v1.3.0", upgrade="never")
library(rlingmentor)
run_task("prepost")$tables$contrast
```

[学生跟做包](https://github.com/qffgsy/rlingmentor/releases/download/v1.3.0/rlingmentor-student-v1.3.0.zip) · [AI 技能包](https://github.com/qffgsy/rlingmentor/releases/download/v1.3.0/r-linguistics-mentor-skill-v1.3.0.zip) · [完整源码与测试](https://github.com/qffgsy/rlingmentor/releases/download/v1.3.0/rlingmentor-complete-v1.3.0.zip) · [离线图库](https://github.com/qffgsy/rlingmentor/releases/download/v1.3.0/rlingmentor-gallery-v1.3.0.html) · [R 源码安装包](https://github.com/qffgsy/rlingmentor/releases/download/v1.3.0/rlingmentor_1.3.0.tar.gz)

## 离线安装与工作台

建议用近期 R 和 RStudio，最低声明版本为 R 4.1。先打开 R 控制台运行以下命令。只用计算函数时可以省去工作台与绘图依赖。

```r
# 在解压后的文件夹中选择 rlingmentor_1.3.0.tar.gz。只需安装一次。
install.packages(file.choose(), repos = NULL, type = "source")
# 开工作台需要另外备好以下两包。有网络且缺包时再执行。
# install.packages(c("ggplot2", "shiny"))
library(rlingmentor)
run_workbench()
```

工作台只在本机运行。在 RStudio 按 Esc 即可停止。下载 [课堂脚本](course/start.R) 运行六项重点分析并自动核对数值，或在 [制图脚本](course/figures.R) 中逐段修改图形。可选安装 `patchwork` 组合多个面板、`svglite` 导出 SVG、`systemfonts` 检查字形、`ggrepel` 调整标签、`sf` 使用自备的合规底图。

## 原版六图

```r
library(rlingmentor)
g <- classic_figures()
names(g)
print(g$vowels_z)
export_figure(g$vowels_z, "vowels_z.png")
```

默认保留 1.0.0 的经典主题、柱宽、蓝色、元音点形与原始五行标注热图。用 `classic_figures(style = "course")` 切换到 1.1.0 样式。工作台在“原版六图”中选择元音空间，勾选按说话人标准化即可生成第六张图。词类迁移矩阵使用原版五行示例，词类活用反查使用扩展的十三行示例。两者都能换成自己的标注表。

## 三种方式复现搭配网络

```r
d <- ling_example("tokens")
plot_collocation_network(d, target = "之", window = 2, seed = 42)
out <- run_task("network", d, target = "之", window = 2, seed = 42, with_plot = TRUE)
out$tables$edges
out$plot
```

也可以打开工作台选择“搭配网络”，将窗口设为 2，切换到“R 代码与练习”下载脚本。图上连线表示共现。用 `kwic_table(d, "之")` 回到原句，核实词义和切分。

## 同一张图换一种讲法

```r
b <- ling_brief("用宋代美学在课堂展示搭配网络")
x <- run_task("network", target = "书", with_plot = TRUE)
p <- ling_style(x$plot, theme = b$theme, purpose = b$purpose)
print(p + ggplot2::labs(title = "“书”与哪些词一起出现？"))
ling_visual_check(p, question = "哪些邻词与中心词共现？")
ling_gallery("song")[, c("id", "title", "kind")]
print(ling_gallery(id = 9, render = TRUE))
```

本地 `ling_brief()` 按可检查的词组规则列出建议。核对数据列和研究目的后再运行。`ling_style()` 可关闭标记重设以保留自定义图层。搭配网络、元音空间、区间图等须保留数据编码。12 种视觉主题各有两幅作品和普通版对照，另有 2 张图库专用合成表。使用工作台的“数据美学”和“作品库”可以切换主题或拿到代码及原始表。脚本中的 `ling_export()` 支持批量保存，默认拒绝覆盖同名文件。

## 更多功能

- [语料、标注与实验课](course/lab.md) 涵盖词频排行、搭配、关键词、活用反查、一致性和前后测。
- [科研制图指南](course/graphics.md) 包含 43 项任务索引、图层含义、输入要求、置信区间和方法限制。
- 安装后用 `ling_tasks()` 查询任务名。用 `?plot_f0`、`?plot_pca` 或 `?export_figure` 查看 R 帮助。
- 工作台可下载 PNG、TIFF、PDF、SVG、CSV、RDS 和参数化脚本。矢量格式需要对应设备。导出前检查字体、授权、匿名化和版面尺寸。

## 手动安装与本地运行

**版本核对**　运行 `packageVersion("rlingmentor")` 应看到 `1.3.0`。请用本次发行包内的 tar.gz。项目 ZIP 包含课程资源，不适合作为 Windows 二进制 R 包安装。

**解压运行**　在仓库根目录可依次运行 `source("scripts/install.R")`、`source("scripts/smoke_test.R")` 和 `shiny::runApp("app", host="127.0.0.1")`。批量演示用 `Rscript scripts/demo.R`，输出位于 output-demo。安装依赖前请确认网络可用。

## 复现与反馈

本版在 Windows 11、R 4.6.1 上通过 `R CMD check`，并对 43 项任务进行浏览器操作和导出重算。其他操作系统尚未实测。若遇到问题，请在 [Issues](https://github.com/qffgsy/rlingmentor/issues) 提供最小合成示例、报错和 R 版本，避免提交同学的成绩、姓名或未获准公开的语料。

本仓库用于同学下载和运行课程实验。使用范围见 [LICENSE](LICENSE)。

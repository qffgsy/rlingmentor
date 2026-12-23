# Shared UI for both the installed package and local source tree.
designs <- .theme_records()
atlas <- ling_gallery()
style_items <- c("沿用任务原图"="original",
 stats::setNames(designs$key,paste(designs$label,"·",designs$name)))
purpose_items <- c("科研发表"="scientific","课堂汇报"="presentation","数据艺术"="artistic")
gallery_items <- stats::setNames(as.character(atlas$id),
  sprintf("%02d   %s  /  %s",atlas$id,atlas$kind,atlas$title))
review_titles <- c("科学准确性","图形选择","色彩协调","视觉层级","构图平衡",
                    "字体排版","标注质量","信息密度","可访问性","设计完成度")
review_prompts <- c("回到原表，核对分母、单位、方向、缺失与区间。","这种图是否直接回答当前问题？",
 "突出色是否仅传达一种含义？检查渐变与标签底色。","缩小图形后，最先看到的是关键比较吗？",
 "看实际版心下的边缘、分面和图例。","逐字查看中文、拉丁字母、单位与音标。",
 "检查文字相交、截断、重复和指引线。","看缩印后的小点，保留完整数据表。",
 "查看灰度效果和色觉模拟。检查标记是否另有形状或文字支持。","与原图比较，修改后再次导出并查看。")
studio_ui <- function() tabPanel("数据美学",value="design",
  h2("为当前结果选择视觉设计"),
  p("更改下方选项会同步更新分析结果、导出图和复现脚本。切回“沿用任务原图”可还原经典样式。"),
  tags$div(class="print-controls",
    pick("design_theme","视觉主题",style_items,"original"),
    pick("design_purpose","图形用途",purpose_items,"scientific")),
  conditionalPanel("input.design_theme != 'original'",
    tags$div(class="print-controls",
      textInput("ink_accent","强调色，可留空","",placeholder="#A64036"),
      textInput("ink_paper","底色，可留空","",placeholder="#F6F3EB")),
    checkboxInput("custom_pt","自定义基本字号",FALSE),
    conditionalPanel("input.custom_pt",numericInput("design_size","基本字号（pt）",12,min=6,max=30,step=.5)),
    checkboxInput("restyle_marks","调整图形标记，保留专用数据尺度",TRUE),
    uiOutput("stripes")),
  uiOutput("design_view"),
  tags$details(tags$summary("根据一句话获取建议"),
    p(class="note","本地规则只读输入的需求，不会上传、执行文字或代替 AI。应用配色不切换研究任务。"),
    textInput("brief","描述你想表达的内容和场合","帮我绘制一幅具有宋代美学的古汉语词类活用关系图。"),
    uiOutput("plan"),
    div(class="actions",actionButton("use_look","应用主题与用途"),
      actionButton("use_task","切换到建议任务"),actionButton("use_art","看相关作品"))),
  tags$details(tags$summary("十项图形复核"),
    note("指标只能提示风险。请在导出尺寸下查看图片，并逐项核对。"),
    uiOutput("review")))
gallery_ui <- function() tabPanel("作品库",value="atelier",
  h2("同一份数据，两种画法"),
  note("这里使用内置教学数据，和左侧的分析数据相互独立。下载或修改示例时请保留数据来源。"),
  pick("plate","选择作品",gallery_items,"9"),
  radioButtons("variant","版本",c("设计稿"="styled","普通图"="plain"),inline=TRUE),
  uiOutput("plate_summary"),uiOutput("plate_view"),uiOutput("plate_text"),
  div(class="actions",downloadButton("plate_png","保存本图 PNG"),
    downloadButton("plate_code","完整代码 R"),downloadButton("plate_csv","原始数据 CSV")),
  tags$details(tags$summary("展开可修改的完整代码"),verbatimTextOutput("drawing")))
plate_code <- function(q,v) {
  data_init <- if (q$dataset %in% c("lexicon","clock"))
    sprintf('d <- read.csv(ling_gallery(id=%d)$csv, fileEncoding="UTF-8")',q$id) else
    sprintf('d <- ling_example("%s")',q$dataset)
  c("# rlingmentor 1.3.0  |  合成教学数据。请先载入课程包。","library(rlingmentor)",
    "library(ggplot2)",data_init,readLines(q$source,encoding="UTF-8",warn=FALSE),
    paste0("p <- draw(d, styled=",if (v=="styled") "TRUE" else "FALSE",")"),
    "print(p)",sprintf('# ling_export(p, "plate-%02d.png", width=%s, height=%s)',q$id,q$width,q$height))
}

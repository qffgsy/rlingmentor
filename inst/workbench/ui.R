# Bind Shiny helpers in this app's private environment only.
for (key in c("tags","tagList","HTML","div","h1","h2","h3","p","span","br",
              "fluidPage","radioButtons","selectInput","checkboxInput","sliderInput",
              "textInput","numericInput","fileInput","actionButton","downloadButton",
              "downloadHandler","conditionalPanel","uiOutput","tableOutput","plotOutput",
              "textOutput","verbatimTextOutput","tabsetPanel","tabPanel","renderText",
              "renderTable","renderPrint","renderUI","renderPlot","renderImage","imageOutput","reactive","reactiveVal",
              "observeEvent","req","validate","need","isolate")) {
  assign(key, getExportedValue("shiny", key))
}
source(.resources("workbench", "lessons.R"), encoding = "UTF-8", local = TRUE)
catalogue <- ling_tasks()
titles <- vapply(lessons, function(q) q[1], "")
source(.resources("workbench","graphics.R"),encoding="UTF-8",local=TRUE)
section <- function(x) stats::setNames(x,titles[x])
choices <- list(
  "原版六图"=section(c("freq","pos","matrix","vowel","rt")),
  "语料与词汇"=section(c("import","rank","zipf","cloud","kwic","concordance","positions",
                       "colloc","colloc_dot","network","keywords","doc_keywords","ngram",
                       "dispersion","diversity","register","trend","pos_dot")),
  "标注与句法"=section(c("reverse","flow","agreement","tree","dependency")),
  "语音与实验"=section(c("vowel_summary","f0","duration","rt_dist","accuracy","prepost")),
  "社会语言学与量表"=section(c("variants","map","likert")),
  "模型与多变量"=section(c("forest","predictions","diagnostics","pca","ca","cluster")))
stopifnot(setequal(unname(unlist(choices)),catalogue$task),length(titles)==nrow(catalogue))
pick <- function(id, title, items, value = NULL)
  selectInput(id, title, choices = items, selected = value, selectize = FALSE)
note <- function(...) p(class = "note", ...)
sheet <- function(id) div(class = "sheet", tableOutput(id))
source(.resources("workbench","design.R"),encoding="UTF-8",local=TRUE)
source(.resources("workbench","studio.R"),encoding="UTF-8",local=TRUE)
ui <- fluidPage(
  tags$head(tags$meta(charset = "UTF-8"),
    tags$style(HTML(paste(readLines(.resources("workbench","style.css"), encoding = "UTF-8"),
                          collapse = "\n")))),
  tags$header(h1(span("rlingmentor"),"语言学研究工作台"), tags$small("本地 R 计算　 /　双模式版 1.3.0")),
  tags$main(
    tags$aside(
      pick("task", "研究任务", choices,"freq"),
      conditionalPanel("['freq','pos','vowel','rt','matrix','reverse'].includes(input.task)",
        pick("style_mode","绘图样式",c("原版 1.0.0"="classic","简洁版 1.1.0"="course"),"classic")),
      radioButtons("origin","数据来源", c("合成示例" = "demo", "本机 CSV" = "file"), inline = TRUE),
      conditionalPanel("input.origin == 'file'",
        fileInput("file","选择 UTF-8 CSV（最多 5 MB）",accept = ".csv",
                  buttonLabel = "浏览", placeholder = "选择文件")),
      uiOutput("schema"), downloadButton("template","下载示例 CSV"),
      tags$hr(), uiOutput("params"), tags$hr(),
      checkboxInput("learn","显示随堂练习", TRUE),
      note("可随时切回合成示例。切换研究任务时，请留意当前数据来源。")
    ),
    tags$section(tabsetPanel(id = "panel",
      tabPanel("分析结果", value = "results",
        uiOutput("overview"), uiOutput("style_status"), uiOutput("graph"), uiOutput("tblpick"),
        uiOutput("count"), sheet("result"),
        div(class = "actions",downloadButton("csv","当前表 CSV"),uiOutput("png_link", inline = TRUE),
            downloadButton("bundle","全部表 RDS"),downloadButton("script","复现脚本 R")),
        note("预览最多 100 行。CSV 对疑似公式的文本加单引号，RDS 保留全部表、参数和原始类型。")),
      studio_ui(), gallery_ui(),
      tabPanel("制图与导出", value="publish",
        h2("按出版尺寸导出"),
        uiOutput("export_hint"),
        tags$div(class="print-controls",
          numericInput("mm_w","宽度（毫米）",160,min=40,max=500,step=5),
          numericInput("mm_h","高度（毫米）",110,min=40,max=500,step=5),
          pick("dpi","位图分辨率",c("150 dpi"=150,"300 dpi"=300,"600 dpi"=600),300),
          textInput("font","坐标与标题字体","")),
        note("留空保留图形默认字体。图内单独绘制的文字还取决于设备的字形支持。"),
        textInput("glyphs","检查样本文字","之學語音ʃŋɕɯˈ"),uiOutput("font_note"),
        uiOutput("export_buttons"),
        h3("保存完整绘图代码"),verbatimTextOutput("export_code"),
        note("SVG 需要 svglite，PDF 使用 Cairo。请在投稿尺寸下核对中文、音标、图例和区间。")),
      tabPanel("R 代码与练习", value = "code",
        h2("在 RStudio 复现"),verbatimTextOutput("code"),
        uiOutput("explain"),
        conditionalPanel("input.learn", h3("随堂练习"),uiOutput("question"),
          actionButton("check","检查答案",class = "btn-primary"), textOutput("feedback"))),
      tabPanel("数据检查", value = "data", h2("输入数据"),uiOutput("origin_text"),
        sheet("preview"),h3("字段与类型"),verbatimTextOutput("structure"),
        note("ID 按文本读取。空单元格视为缺失，字面量 NA 保留为文本。不要上传未经许可的可识别数据。"))
    ))
  ), title = "rlingmentor · 语言学研究工作台")
source(.resources("workbench", "server.R"), encoding = "UTF-8", local = TRUE)

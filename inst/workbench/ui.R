# Bind Shiny helpers in this app's private environment only.
for (key in c("tags","tagList","HTML","div","h1","h2","h3","p","span","br",
              "fluidPage","radioButtons","selectInput","checkboxInput","sliderInput",
              "textInput","numericInput","fileInput","actionButton","downloadButton",
              "downloadHandler","conditionalPanel","uiOutput","tableOutput","plotOutput",
              "textOutput","verbatimTextOutput","tabsetPanel","tabPanel","renderText",
              "renderTable","renderPrint","renderUI","renderPlot","reactive","reactiveVal",
              "observeEvent","req","validate","need","isolate")) {
  assign(key, getExportedValue("shiny", key))
}
source(.resources("workbench", "lessons.R"), encoding = "UTF-8", local = TRUE)
catalogue <- ling_tasks()
titles <- vapply(lessons, function(q) q[1], "")
choices <- stats::setNames(names(titles), titles)
pick <- function(id, title, items, value = NULL)
  selectInput(id, title, choices = items, selected = value, selectize = FALSE)
note <- function(...) p(class = "note", ...)
sheet <- function(id) div(class = "sheet", tableOutput(id))
ui <- fluidPage(
  tags$head(tags$meta(charset = "UTF-8"),
    tags$style(HTML(paste(readLines(.resources("workbench","style.css"), encoding = "UTF-8"),
                          collapse = "\n")))),
  tags$header(h1(span("rlingmentor"),"语言学研究工作台"), tags$small("本地 R 计算　 /　课程版 1.1.0")),
  tags$main(
    tags$aside(
      pick("task", "研究任务", choices),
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
        uiOutput("overview"), uiOutput("graph"), uiOutput("tblpick"),
        uiOutput("count"), sheet("result"),
        div(class = "actions",downloadButton("csv","当前表 CSV"),uiOutput("png_link", inline = TRUE),
            downloadButton("bundle","全部表 RDS"),downloadButton("script","复现脚本 R")),
        note("预览最多 100 行。CSV 对疑似公式的文本加单引号，RDS 保留全部表、参数和原始类型。")),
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

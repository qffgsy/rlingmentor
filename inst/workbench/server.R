# UI values are passed as typed parameters, never evaluated as code.
safe_csv <- function(x, path) {
  # Escape formula-like spreadsheet cells only in the convenience CSV.
  for (j in seq_along(x)) if (is.character(x[[j]])) {
    bad <- grepl("^[[:space:]]*[=+@-]", x[[j]])
    x[[j]][bad] <- paste0("'", x[[j]][bad])
  }
  names(x) <- sub("^([[:space:]]*[=+@-])", "'\\1", names(x))
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(239,187,191)), con)
  rows <- utils::capture.output(utils::write.csv(x, row.names = FALSE, na = ""))
  writeLines(enc2utf8(rows), con, useBytes = TRUE)
}
server <- function(input, output, session) {
  task <- reactive(req(input$task))
  sample_name <- reactive(catalogue$example[match(task(), catalogue$task)])
  demo <- reactive(identical(input$origin, "demo"))
  d <- reactive({
    if (demo()) return(ling_example(sample_name()))
    validate(need(!is.null(input$file), "请先选择符合左侧字段要求的 CSV 文件。"))
    validate(need(input$file$size <= 5 * 1024^2, "文件超过 5 MB，请使用本地 R 函数。"))
    tryCatch(read_ling_csv(input$file$datapath),
             error = function(e) validate(need(FALSE, paste("请检查 UTF-8 CSV。", conditionMessage(e)))))
  })
  output$schema <- renderUI({
    fields <- schemas[[sample_name()]]
    if (task() == "pos") fields <- paste0(fields, ", pos")
    tagList(note("输入字段"),note(fields))
  })
  output$template <- downloadHandler(filename = function() paste0(sample_name(), ".csv"),
    content = function(file) safe_csv(ling_example(sample_name()), file))

  output$params <- renderUI({
    t <- task()
    goal <- function() textInput("word", "目标词（精确匹配）", "之")
    minimum <- function() numericInput("min_n","最低次数",1,1,step = 1)
    units <- function() pick("scale", "频率单位",
                             c("每千词" = 1000, "每万词" = 10000, "每百万词" = 1000000),10000)
    filter_by <- function(field, title, selected = "") {
      options <- unique(as.character(d()[[field]]))
      options <- options[!is.na(options) & nzchar(options)]
      pick(field, title, c("全部" = "", stats::setNames(options, options)),
           if (demo() && selected %in% options) selected else "")
    }
    switch(t,
      freq = tagList(goal(), units()),
      rank = tagList(checkboxInput("by_group", "按组分别排名", TRUE),
        numericInput("top","保留前几名（含并列）",10,1,step = 1), minimum(), units(),
        textInput("exclude","隐藏词（以逗号分隔）","")),
      kwic = tagList(goal(),sliderInput("window", "每侧词数", 0, 10, 2)),
      colloc = tagList(goal(), sliderInput("span", "每侧词数", 1, 10, 2),
        pick("direction","方向",c("双向"="both","只看左侧"="left","只看右侧"="right")),
        minimum(),pick("metric","排序与作图",c("logDice","MI","次数"="n"))),
      doc_keywords = ,
      keywords = {
        groups <- unique(as.character(d()$group))
        validate(need(length(groups) >= 2, "group 列至少应有两个组。"))
        tagList(pick("focus","目标组",groups, groups[1]),pick("ref","参照组",groups,groups[2]),
          if (t=="keywords") pick("test","双侧检验",c("Fisher 精确检验"="fisher","G² 似然比"="G2")),
          minimum(),if (t=="doc_keywords") tagList(
            numericInput("perms","置换次数上限",999,min=1,max=9999,step=1),
            numericInput("seed","随机种子",42,min=0,step=1)) else numericInput("smooth","合并频率平滑权重",1,min = 0.01,step = 0.1))
      },
      ngram = tagList(sliderInput("size","词组长度",2,6,2), minimum()),
      dispersion = goal(),
      diversity = numericInput("mattr","移动窗口（词）",5,1,step = 1),
      pos = note("使用 pos 列。每个词对应一个标签。"),
      reverse = tagList(filter_by("pos_base", "词典常类","NOUN"),
        filter_by("pos_context","语境词类","VERB"),filter_by("construction","构式"),
        filter_by("group", "语料组"), textInput("form","词形（留空不限）",""),
        sliderInput("context_size","每侧词数",0,10,3),
        if ("confidence" %in% names(d())) tagList(checkboxInput("use_conf","筛选置信度",FALSE),
          conditionalPanel("input.use_conf", sliderInput("cut","最低置信度",0,1,.8,step=.05)))),
      agreement = {
        who <- unique(as.character(d()$rater))
        validate(need(length(who) >= 2, "rater 列至少应有两位标注者。"))
        tagList(pick("ra","标注者 A",who,who[1]),pick("rb","标注者 B",who,who[2]))
      },
      prepost = pick("conf_level","均值变化的置信水平",c("90%"=.90,"95%"=.95,"99%"=.99),.95),
      vowel = checkboxInput("norm","按说话人标准化 F1 和 F2",FALSE),
      rt = sliderInput("range","保留范围（毫秒）",100,3000,c(200,2000),step=50),
      import = note("text 列内用空格分开词，每行对应一句。"))
  })

  parameters <- reactive({
    num <- function(x) as.numeric(req(x))
    text <- function(x) {req(!is.null(x)); if (nzchar(x)) x else NULL}
    flag <- function(x) {req(!is.null(x)); isTRUE(x)}
    target <- function() {req(!is.null(input$word)); input$word}
    switch(task(),
      freq = list(target=target(),scale=num(input$scale)),
      rank = list(by_group=flag(input$by_group),top=num(input$top),min_n=num(input$min_n),
        scale=num(input$scale),exclude=trimws(strsplit(if(is.null(input$exclude)) "" else
                                                        input$exclude, "[,，]")[[1]])),
      kwic = list(target=target(), window=num(input$window)),
      colloc = list(target=target(),window=num(input$span),direction=req(input$direction),
                    min_n=num(input$min_n),sort_by=req(input$metric)),
      doc_keywords = list(target=req(input$focus),reference=req(input$ref),min_n=num(input$min_n),
                          permutations=num(input$perms),seed=num(input$seed)),
      keywords = list(target=req(input$focus),reference=req(input$ref),min_n=num(input$min_n),
                      smooth=num(input$smooth),test=req(input$test)),
      ngram = list(n=num(input$size),min_n=num(input$min_n)),
      dispersion = list(target=target()),
      diversity = list(window=num(input$mattr)),
      reverse = list(base=text(input$pos_base),context=text(input$pos_context),
        construction=text(input$construction),token=text(input$form),group=text(input$group),
        min_confidence=if ("confidence" %in% names(d()) && isTRUE(input$use_conf)) num(input$cut),
        window=num(input$context_size)),
      agreement = list(raters=c(req(input$ra),req(input$rb))),
      prepost = list(conf_level=num(input$conf_level)),
      vowel = list(normalized=flag(input$norm)),
      rt = list(lower=num(input$range)[1],upper=num(input$range)[2]),
      list())
  })
  res <- reactive({
    x <- d()
    args <- parameters()
    tryCatch(do.call(run_task, c(list(task=task(),d=x,with_plot=TRUE),args),quote=TRUE),
             error = function(e) validate(need(FALSE,paste("请检查字段和参数。",conditionMessage(e)))))
  })
  status <- reactive(paste(if (demo()) "合成示例" else "本机 CSV", " · ",nrow(d())," 行输入",sep = ""))
  output$origin_text <- renderUI(note(status()))
  output$overview <- renderUI({
    r <- res()
    x <- r$table
    extra <- switch(task(),
      reverse = paste0("命中 ",nrow(x)," 条。下图为全表，筛选结果见命中表。"),
      agreement = sprintf("配对 %d 条，分歧 %d 条，缺失 %d 条。一致率 %.1f%%，κ = %.3f",
        x$paired, x$paired-x$agreements, x$missing, 100*x$observed, x$kappa),
      prepost = paste0("完整配对 ",sum(x$paired)," 人，排除 ",sum(x$excluded)," 人。橙线表示组均值。"),
      rt = with(r$tables$audit, sprintf("错误 %d 次，正确但超范围 %d 次，保留 %d 次。",incorrect,correct_outside,retained)),
      dispersion = sprintf("%d 篇中覆盖 %.1f%%，DP = %.3f",x$documents,100*x$coverage,x$DP),
      doc_keywords = if(nrow(x)) sprintf("每万词均值差为目标组减参照组。%s，共 %d 次。",
        if (x$method[1]=="exact") "枚举全部分组" else "随机置换",x$permutations[1]),
      keywords = if(nrow(x)) paste0(x$target[1]," 对 ",x$reference[1],"，词表共 ",x$family_size[1]," 项。",
        if(any(x$sparse)) "部分期望频数小于 5。" else ""),
      diversity = paste0(sum(x$windows == 0)," 篇不足一个窗口。"),
      if(nrow(x)) paste0("结果共 ",nrow(x)," 行。"))
    tagList(h2(titles[[task()]]), note(status()), p(class="summary",extra),
      if (!nrow(x)) p("没有符合条件的记录。请检查目标词、窗口或筛选条件。"),
      p(class="leadtext",lessons[[task()]][2]),
      if (task() %in% c("rank","ngram","keywords","doc_keywords","diversity","dispersion","colloc") &&
          !is.null(r$plot)) note("图中每组最多显示 15 项，按指标绝对值选取。完整数据见表。"))
  })
  output$graph <- renderUI(if (!is.null(res()$plot)) plotOutput("plot",height="330px"))
  output$plot <- renderPlot({print(req(res()$plot))},res=100)
  output$png_link <- renderUI(if (!is.null(res()$plot)) downloadButton("png","图形 PNG"))
  output$tblpick <- renderUI({
    keys <- names(res()$tables)
    if (length(keys)>1) pick("tabkey","查看表格",stats::setNames(keys,table_titles[keys]))
  })
  table_key <- reactive({
    keys <- names(res()$tables)
    if (!is.null(input$tabkey) && input$tabkey %in% keys) input$tabkey else keys[1]
  })
  current <- reactive(res()$tables[[table_key()]])
  output$count <- renderUI(note(paste0("当前表 ",nrow(current())," 行，显示前 100 行。宽表可横向滚动。")))
  output$result <- renderTable({
    show <- utils::head(current(),100L)
    if (nrow(show)) for (j in seq_along(show)) if (is.numeric(show[[j]])) {
      v <- show[[j]]
      show[[j]] <- ifelse(is.na(v), "NA", ifelse(v != 0 & abs(v) < 1e-4,
        formatC(v,digits=3,format="e"),format(round(v,5),trim=TRUE,scientific=FALSE)))
    }
    show
  },striped=TRUE,na="NA")
  output$preview <- renderTable(utils::head(d(),10L),digits=3,na="NA")
  output$structure <- renderPrint(utils::str(d()))
  output$csv <- downloadHandler(filename=function() paste0(task(),"-",table_key(),".csv"),
                                 content=function(file) safe_csv(current(),file))
  output$bundle <- downloadHandler(filename=function() paste0(task(),"-tables.rds"),
    content=function(file) saveRDS(c(res()[c("task","parameters","tables")],
      list(source=status(),session=utils::sessionInfo())),file))
  output$png <- downloadHandler(filename=function() paste0(task(),".png"),content=function(file) {
    ggplot2::ggsave(file,req(res()$plot),device="png",width=190,height=125,units="mm",dpi=300,bg="white")
  })
  code <- reactive({
    r <- res()
    fmt <- function(x) paste(deparse(x,width.cutoff=100),collapse="\n")
    init <- if (isNamespace(environment(run_task))) "library(rlingmentor)" else
      'source("scripts/core.R", encoding = "UTF-8")\nsource("scripts/plots.R", encoding = "UTF-8")'
    load <- if (demo()) paste0("d <- ling_example(",fmt(sample_name()),")") else "d <- read_ling_csv(file.choose())"
    args <- vapply(names(r$parameters),function(nm)
      paste0(nm," = ",fmt(r$parameters[[nm]])),"")
    paste(c(init,load,paste0("# ",catalogue$function_name[match(task(),catalogue$task)],"()"),
            paste0("out <- run_task(",fmt(task()),", d,\n  ",
                   paste(c(args,"with_plot = TRUE"),collapse=",\n  "),")"),
            "names(out$tables)","out$table","if (!is.null(out$plot)) print(out$plot)",
            "sessionInfo()"),collapse="\n")
  })
  output$code <- renderText(code())
  output$script <- downloadHandler(filename=function() paste0(task(),"-replay.R"),
    content=function(file) writeLines(enc2utf8(code()),file,useBytes=TRUE))
  output$explain <- renderUI(p(lessons[[task()]][2]))
  output$question <- renderUI({
    q <- lessons[[task()]]
    radioButtons("answer",q[3],q[4:5],selected=character(0))
  })
  feedback <- reactiveVal("")
  observeEvent(task(),feedback(""))
  observeEvent(input$answer,feedback(""),ignoreInit=TRUE)
  observeEvent(input$check,{
    q <- lessons[[task()]]
    if (is.null(input$answer) || !input$answer %in% q[4:5]) feedback("请先选择一个答案。")
    else feedback(paste(if (input$answer==q[6]) "正确。" else "再想想。",q[7]))
  })
  output$feedback <- renderText(feedback())
}

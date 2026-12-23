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
    if (task() %in% c("pos","pos_dot")) fields <- paste0(fields, ", pos")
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
        pick("rank_metric","条形长度",c("归一化频率"="rate","原始次数"="n")),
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
      import = note("text 列内用空格分开词，每行对应一句。"),
      graphics_fields(t,d))
  })

  parameters <- reactive({
    num <- function(x) as.numeric(req(x))
    text <- function(x) {req(!is.null(x)); if (nzchar(x)) x else NULL}
    flag <- function(x) {req(!is.null(x)); isTRUE(x)}
    target <- function() {req(!is.null(input$word)); input$word}
    switch(task(),
      freq = list(target=target(),scale=num(input$scale)),
      rank = list(by_group=flag(input$by_group),top=num(input$top),min_n=num(input$min_n),
        metric=req(input$rank_metric),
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
      if (task() %in% c("pos","import")) list() else graphics_args(task(),input,d))
  })
  computed <- reactive({
    x <- d()
    args <- parameters()
    if (task() %in% c("freq","pos","vowel","reverse","rt","matrix")) args$style <- req(input$style_mode)
    tryCatch(do.call(run_task, c(list(task=task(),d=x,with_plot=TRUE),args),quote=TRUE),
             error = function(e) validate(need(FALSE,paste("请检查字段和参数。",conditionMessage(e)))))
  })
  look <- reactive({
    key <- input$design_theme
    if (is.null(key) || key=="original") return(NULL)
    colour <- function(z) {
      if (!length(z) || !nzchar(trimws(z))) return(NULL)
      z <- trimws(z)
      validate(need(grepl("^#[0-9a-fA-F]{6}$",z),"请将颜色写成 # 加六位十六进制数，或留空。"))
      z
    }
    size <- if (isTRUE(input$custom_pt)) req(input$design_size)
    if (!is.null(size)) validate(need(is.finite(size) && size>=6 && size<=30,"请设置 6 至 30 pt 的字号。"))
    list(theme=.pick(key,designs$key),purpose=.pick(req(input$design_purpose),unname(purpose_items)),
         accent=colour(input$ink_accent),background=colour(input$ink_paper),
         base_size=size,marks=isTRUE(input$restyle_marks))
  })
  res <- reactive({
    answer <- computed()
    if (is.null(answer$plot)) return(answer)
    spec <- look()
    if (!is.null(spec)) answer$plot <- do.call(ling_style,c(list(plot=answer$plot),spec))
    answer
  })
  output$style_status <- renderUI({
    if (is.null(res()$plot) || is.null(look())) return(NULL)
    note(paste("正在使用",designs$label[match(look()$theme,designs$key)],"。在数据美学页调整或还原。"))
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
      prepost = paste0("完整配对 ",sum(x$paired)," 人，排除 ",sum(x$excluded)," 人。粗线表示组均值。"),
      rt = with(r$tables$audit, sprintf("错误 %d 次，正确但超范围 %d 次，保留 %d 次。",incorrect,correct_outside,retained)),
      dispersion = sprintf("%d 篇中覆盖 %.1f%%，DP = %.3f",x$documents,100*x$coverage,x$DP),
      doc_keywords = if(nrow(x)) sprintf("每万词均值差为目标组减参照组。%s，共 %d 次。",
        if (x$method[1]=="exact") "枚举全部分组" else "随机置换",x$permutations[1]),
      keywords = if(nrow(x)) paste0(x$target[1]," 对 ",x$reference[1],"，词表共 ",x$family_size[1]," 项。",
        if(any(x$sparse)) "部分期望频数小于 5。" else ""),
      diversity = paste0(sum(x$windows == 0)," 篇不足一个窗口。"),
      map = sprintf("显示 %d 个地区，隐藏 %d 个低于门槛的地区。",r$tables$audit$shown,r$tables$audit$suppressed),
      network = sprintf("%d 个节点，%d 条无向边。",nrow(r$tables$nodes),nrow(x)),
      f0 = sprintf("保留 %d 个有声测量点，排除 %d 个无声或缺失点。",r$tables$audit$voiced,r$tables$audit$unvoiced),
      flow = sprintf("保留 %d 条标注，排除 %d 条。",r$tables$audit$retained,r$tables$audit$excluded),
      pca = sprintf("前两轴共解释 %.1f%% 的方差。",100*r$tables$variance$cumulative[2]),
      ca = sprintf("前两轴共解释 %.1f%% 的惯量。",100*r$tables$inertia$cumulative[2]),
      trend = sprintf("%d 个时期，%d 篇文档。",nrow(x),nrow(r$tables$documents)),
      if(nrow(x)) paste0("结果共 ",nrow(x)," 行。"))
    tagList(h2(titles[[task()]]), note(status()), p(class="summary",extra),
      if (!nrow(x)) p("没有符合条件的记录。请检查目标词、窗口或筛选条件。"),
      p(class="leadtext",lessons[[task()]][2]),
      if (task() %in% c("rank","ngram","keywords","doc_keywords","diversity","dispersion","colloc") &&
          !is.null(r$plot)) note("图中每组最多显示 15 项，按指标绝对值选取。完整数据见表。"))
  })
  output$graph <- renderUI(if (!is.null(res()$plot)) imageOutput("plot",height=if(task() %in% c("network","map","pca","ca","tree","cluster","cloud"))"460px" else "375px"))
  output$plot <- renderImage({
    p <- req(res()$plot)
    file <- tempfile(fileext=".png")
    export_figure(p,file)
    list(src=file,contentType="image/png",alt=titles[[task()]],
         style="width:100%;height:100%;object-fit:contain")
  },deleteFile=TRUE)
  output$png_link <- renderUI(if (!is.null(res()$plot)) downloadButton("png","图形 PNG"))
  output$tblpick <- renderUI({
    keys <- names(res()$tables)
    if (length(keys)>1) {
      text <- table_titles[keys]
      text[is.na(text)] <- keys[is.na(text)]
      pick("tabkey","查看表格",stats::setNames(keys,text))
    }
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
      list(source=status(),session=utils::sessionInfo(),design=if(!is.null(res()$plot)) look())),file))
  output$png <- downloadHandler(filename=function() paste0(task(),".png"),content=function(file) {
    export_figure(req(res()$plot),file,format="png",overwrite=TRUE)
  })
  code <- reactive({
    r <- res()
    fmt <- function(x) paste(deparse(x,width.cutoff=100),collapse="\n")
    init <- if (isNamespace(environment(run_task))) "library(rlingmentor)" else
      'source("scripts/core.R", encoding = "UTF-8")\nsource("scripts/plots.R", encoding = "UTF-8")'
    load <- if (demo()) paste0("d <- ling_example(",fmt(sample_name()),")") else "d <- read_ling_csv(file.choose())"
    args <- vapply(names(r$parameters),function(nm)
      paste0(nm," = ",fmt(r$parameters[[nm]])),"")
    style_code <- if (!is.null(r$plot) && !is.null(look())) {
      spec <- look()
      paste0("out$plot <- ling_style(out$plot, ",
        paste(vapply(names(spec),function(k) paste0(k," = ",fmt(spec[[k]])),""),collapse=", "),")")
    }
    paste(c(init,load,paste0("# ",catalogue$function_name[match(task(),catalogue$task)],"()"),
            paste0("out <- run_task(",fmt(task()),", d,\n  ",
                   paste(c(args,"with_plot = TRUE"),collapse=",\n  "),")"),
            style_code,"names(out$tables)","out$table","if (!is.null(out$plot)) print(out$plot)",
            "sessionInfo()"),collapse="\n")
  })
  dimensions <- reactive({
    w <- req(input$mm_w); h <- req(input$mm_h); dpi <- as.numeric(req(input$dpi))
    validate(need(is.finite(w) && w>=40 && w<=500 && is.finite(h) && h>=40 && h<=500,
                  "尺寸应为 40 至 500 毫米。"))
    f <- trimws(input$font)
    list(width=w,height=h,dpi=dpi,family=if (length(f) && nzchar(f)) f else NULL)
  })
  studio_server(input,output,session,res,look,dimensions)
  output$export_hint <- renderUI({
    r <- res()
    if (is.null(r$plot)) return(note("当前任务只有表格或暂无可绘制结果。"))
    x <- dimensions()
    tagList(p(class="summary",titles[[task()]]),
          note(sprintf("预计位图尺寸 %d × %d 像素。实际像素取决于设备取整。",
            round(x$width/25.4*x$dpi),round(x$height/25.4*x$dpi))))
  })
  output$font_note <- renderUI({
    family <- dimensions()$family
    if (!requireNamespace("systemfonts",quietly=TRUE)) return(note("安装 systemfonts 可检查字形。"))
    if (is.null(family)) family <- "sans"
    if (!family %in% c("sans","serif","mono") && !tolower(family) %in%
          tolower(systemfonts::system_fonts()$family))
      return(note("本机字体列表中未找到此字体。请检查名称，设备可能回退到其他字体。"))
    g <- tryCatch(check_figure_font(family,req(input$glyphs)),error=function(e) NULL)
    if(is.null(g)) return(note("无法读取字体信息。"))
    missing <- g$character[!g$available]
    note(if(length(missing))paste0("所选字体中未找到 ",paste(missing,collapse=" "),"。请检查设备回退。")
         else "所选字体包含这些样本字形。最终效果以导出文件为准。")
  })
  output$export_buttons <- renderUI({
    req(!is.null(res()$plot))
    x <- dimensions()
    small <- x$width*x$height*(x$dpi/25.4)^2<=6e7
    tagList(if (!small) note("位图超过 6000 万像素。请降低尺寸或分辨率。"),
      div(class="actions",
         if(small) downloadButton("print_png","PNG"),
         if(small) downloadButton("print_tiff","TIFF"),
         if(capabilities("cairo")) downloadButton("print_pdf","PDF"),
         if(requireNamespace("svglite",quietly=TRUE)) downloadButton("print_svg","SVG"),
         downloadButton("print_script","制图脚本 R")))
  })
  for (format in c("png","tiff","pdf","svg")) local({
    ext <- format
    output[[paste0("print_",ext)]] <- downloadHandler(
      filename=function()paste0(task(),".",ext),
      content=function(file) {
        p <- req(res()$plot)
        do.call(export_figure,c(list(plot=p,file=file,format=ext,overwrite=TRUE),dimensions()))
      })
  })
  save_code <- reactive({
    req(!is.null(res()$plot))
    x <- dimensions()
    f <- if (is.null(x$family)) "NULL" else paste(deparse(x$family),collapse="")
    paste0(code(),"\n\n# Change the suffix for a different device, or select a new path.\n",
       "export_figure(out$plot, \"",task(),".png\", width = ",x$width,", height = ",
       x$height,", dpi = ",x$dpi,", family = ",f,")")
  })
  output$export_code <- renderText(save_code())
  output$print_script <- downloadHandler(filename=function()paste0(task(),"-figure.R"),
    content=function(file)writeLines(enc2utf8(save_code()),file,useBytes=TRUE))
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
  observeEvent(input$answer,feedback(""),ignoreInit=TRUE,priority=20)
  observeEvent(input$check,{
    q <- lessons[[task()]]
    if (is.null(input$answer) || !input$answer %in% q[4:5]) feedback("请先选择一个答案。")
    else feedback(paste(if (input$answer==q[6]) "正确。" else "再想想。",q[7]))
  })
  output$feedback <- renderText(feedback())
}

studio_server <- function(input,output,session,res,look,dimensions) {
  output$stripes <- renderUI({
    spec <- look()
    if (is.null(spec)) return(NULL)
    z <- do.call(.visual_spec,spec[setdiff(names(spec),"marks")])
    tagList(div(class="swatches",lapply(z$palette,function(cl)
      span(style=sprintf("border-top:12px solid %s",cl),cl))),
      note("颜色为主题建议。原图中具有固定含义的标签、类别或连续量表可能保留原色。"))
  })
  output$design_view <- renderUI({
    p <- res()$plot
    if (is.null(p)) return(note("当前任务暂无图形，仍可查看表格或浏览作品库。"))
    imageOutput("styled_view",height="470px")
  })
  preview_image <- function(p,w,h,label) {
    f <- tempfile(fileext=".png")
    ling_export(p,f,width=w,height=h,dpi=155)
    list(src=f,contentType="image/png",alt=label,style="width:100%;height:100%;object-fit:contain")
  }
  output$styled_view <- renderImage({
    p <- req(res()$plot)
    preview_image(p,160,110,"分析结果的主题预览")
  },deleteFile=TRUE)
  output$review <- renderUI({
    p <- req(res()$plot)
    dim <- dimensions()
    z <- ling_visual_check(p,width=dim$width,height=dim$height)
    tagList(lapply(seq_along(review_titles),function(i)
      tags$div(class="review-row",tags$b(review_titles[i]),span(
        if (z$status[i]=="attention") "优先核对" else "待目检"),
        tags$p(review_prompts[i]),tags$small(z$evidence[i]))))
  })
  plan <- reactive(ling_brief(req(trimws(input$brief))))
  output$plan <- renderUI({
    b <- plan()
    tagList(p(class="summary",paste(designs$label[match(b$theme,designs$key)],
      names(purpose_items)[match(b$purpose,purpose_items)],sep=" · ")),
      p(paste0(b$design[2],"。",b$design[3],"。")),
      if (is.na(b$task)) note("暂未识别研究任务，保留当前任务。可补充观察单位与想比较的指标。")
      else p(paste0("建议任务为",titles[[b$task]],"。",b$guard,"。")),
      note("切换任务会重新检查当前数据的字段。作品使用独立的合成示例。"))
  })
  observeEvent(input$use_look,{
    b <- plan()
    shiny::updateSelectInput(session,"design_theme",selected=b$theme)
    shiny::updateSelectInput(session,"design_purpose",selected=b$purpose)
    shiny::updateTextInput(session,"ink_accent",value="")
    shiny::updateTextInput(session,"ink_paper",value="")
    shiny::updateCheckboxInput(session,"custom_pt",value=FALSE)
  })
  observeEvent(input$use_task,{
    b <- plan()
    if (is.na(b$task)) shiny::showNotification("请补充要研究的语言现象或选择左侧任务。")
    else shiny::updateSelectInput(session,"task",selected=b$task)
  })
  observeEvent(input$use_art,{
    b <- plan()
    shiny::updateSelectInput(session,"plate",selected=as.character(b$gallery[1L]))
    shiny::updateTabsetPanel(session,"panel",selected="atelier")
  })
  record <- reactive(ling_gallery(id=req(input$plate)))
  output$plate_summary <- renderUI({
    q <- record()
    tagList(p(class="summary",paste(designs$label[match(q$theme,designs$key)],q$kind,sep="  /  ")),
      p(q$design))
  })
  output$plate_view <- renderUI({
    q <- record()
    if (q$id==4L && input$variant=="styled" && !requireNamespace("patchwork",quietly=TRUE))
      return(note("三面板拼图需要 patchwork，可先浏览普通图或随附的离线图库。"))
    imageOutput("art_image",height=if(q$height/q$width>.8) "560px" else "450px")
  })
  art <- reactive({
    tryCatch(ling_gallery(id=record()$id,variant=req(input$variant),render=TRUE),
             error=function(e) validate(need(FALSE,conditionMessage(e))))
  })
  output$art_image <- renderImage({
    q <- record()
    preview_image(art(),q$width,q$height,q$title)
  },deleteFile=TRUE)
  output$plate_text <- renderUI({
    q <- record()
    tagList(h3("为什么这样画"),p(q$colour),p(q$code),
       h3("换一个条件试试"),p(q$exercise),note(q$risk))
  })
  output$plate_png <- downloadHandler(filename=function()sprintf("plate-%02d-%s.png",record()$id,input$variant),
    content=function(f) {
      q <- record()
      export_figure(art(),f,width=q$width,height=q$height,format="png",overwrite=TRUE)
    })
  output$plate_code <- downloadHandler(filename=function()sprintf("plate-%02d.R",record()$id),
    content=function(f)writeLines(enc2utf8(plate_code(record(),input$variant)),f,useBytes=TRUE))
  output$plate_csv <- downloadHandler(filename=function() basename(record()$csv),
    content=function(f)stopifnot(file.copy(record()$csv,f,overwrite=TRUE)))
  output$drawing <- renderText(paste(plate_code(record(),input$variant),collapse="\n"))
}

if (!exists("classic_figures",mode="function")) library(rlingmentor)
if(requireNamespace("ggplot2",quietly=TRUE)) {
  old <- classic_figures()
  alt <- classic_figures(style="course")
  stopifnot(identical(names(old),c("frequency","pos","vowels","vowels_z","rt","transition")),
            identical(names(old),names(alt)),ling_theme()$text$size==11,
            ling_theme(style="course")$text$size==12)
  build <- function(plot) ggplot2::ggplot_build(plot)$data
  for (i in names(old)) {
    o <- build(old[[i]])
    n <- build(alt[[i]])
    stopifnot(length(o)==length(n))
    for (j in seq_along(o)) {
      a <- o[[j]]
      b <- n[[j]]
      cols <- intersect(c("x","y","ymin","ymax","label"),names(a))
      stopifnot(isTRUE(all.equal(a[cols],b[cols],check.attributes=FALSE)))
    }
  }
  vowel <- build(old$vowels)[[1]]
  original <- ling_example("vowels")
  stopifnot(length(unique(vowel$shape))==3,
            all(vowel$x== -original$F2),all(vowel$y== -original$F1),
            identical(unique(build(old$frequency)[[1]]$fill),"#0072B2"),
            sum(build(old$transition)[[2]]$label)==5)
  more <- original
  more$vowel <- rep(letters[1:8],length.out=nrow(more))
  stopifnot(!anyNA(build(plot_vowels(more))[[1]]$shape))
  a <- ling_tasks()
  for(i in seq_len(nrow(a))) {
    if (!startsWith(a$function_name[i],"plot_")) next
    f <- get(a$function_name[i],mode="function")
    d <- ling_example(a$example[i])
    p <- f(d)
    stopifnot(inherits(p,"ggplot"),length(build(p))>0)
  }
  views <- list(f0=c("mean","items"),dependency=c("length","direction"),
    diagnostics=c("qq","leverage"),pca=c("loadings","scree"),
    ca=c("documents","features","scree"),cluster="heatmap")
  for (id in names(views)) for (v in views[[id]])
    stopifnot(length(build(run_task(id,with_plot=TRUE,view=v)$plot))>0)
  if (capabilities("png")) {
    file <- tempfile(fileext=".png")
    export_figure(old$vowels,file,width=90,height=75,dpi=150)
    stopifnot(file.info(file)$size>1000,
              inherits(try(export_figure(old$pos,file),silent=TRUE),"try-error"))
  }
  if (capabilities("cairo")) {
    file <- tempfile(fileext=".pdf")
    export_figure(old$rt,file)
    stopifnot(file.info(file)$size>1000)
  }
  if (requireNamespace("svglite",quietly=TRUE)) {
    file <- tempfile(fileext=".svg")
    export_figure(old$rt,file)
    stopifnot(any(grepl("<text",readLines(file,warn=FALSE),fixed=TRUE)))
  }
  message("Legacy coordinates, alternate panels and figure device checks passed.")
}

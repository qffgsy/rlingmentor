if (!exists("ling_style",mode="function")) library(rlingmentor)
reject <- function(expr) stopifnot(inherits(try(force(expr),silent=TRUE),"try-error"))
index <- ling_gallery()
keys <- unique(index$theme)
stopifnot(nrow(index)==24L,length(keys)==12L,all(table(index$theme)==2L),
  length(unique(index$kind))==24, all(file.exists(index$csv)), all(file.exists(index$source)))
for (id in ling_tasks()$task) stopifnot(ling_brief(id)$task==id)
stopifnot(ling_brief("Song Dynasty network")$theme=="song",
  is.na(ling_brief("...")$task),ling_brief("network",task="rank")$task=="rank",
  identical(ling_palette("Song Dynasty"),ling_palette("song")),
  identical(ling_palette("Ocean",3,reverse=TRUE),rev(ling_palette("ocean",3))),
  identical(ling_palette("song",3,accent="#A64036")[2],"#A64036"),
  length(ling_palette("rhythm",56,"sequential"))==56,
  length(ling_palette("ink",n=8,type="diverging"))==8)
reject(ling_gallery(id="../2"))
reject(ling_gallery(theme="ocean",id=10))
reject(ling_gallery(render=TRUE))
reject(ling_brief("x",mode="unknown"))
reject(ling_brief("x",task="bad"))
reject(ling_palette("ink",13L))
reject(ling_palette("ocean",0))
reject(ling_palette("not there"))
reject(ling_palette("song",accent="not-a-colour"))
reject(ling_gallery(id=c(1,2)))
if (requireNamespace("ggplot2",quietly=TRUE)) {
  p <- run_task("network",with_plot=TRUE)$plot
  before <- ggplot2::ggplot_build(p)$data
  for (i in keys) {
    t <- ling_theme(theme=i)
    x <- ling_style(p,i)
    stopifnot(inherits(x,"ggplot"),inherits(t,"theme"),
              isTRUE(all.equal(before[[1]]$linewidth,ggplot2::ggplot_build(x)$data[[1]]$linewidth)))
    stopifnot(nrow(ling_visual_check(x))==10L,all(ling_visual_check(x)$status %in% c("attention","review")))
  }
  stopifnot(identical(before,ggplot2::ggplot_build(p)$data),
            identical(p$layers,ling_style(p,"ink",marks=FALSE)$layers))
  q <- ling_style(p,"ink",purpose="artistic",accent="#A64036",background="#F6F3EB",base_size=13)
  stopifnot(q$theme$text$size==13, q$theme$plot.background$fill=="#F6F3EB",
            "#A64036" %in% ggplot2::ggplot_build(q)$data[[2L]]$fill,
            ling_theme(theme="ocean",purpose="presentation")$text$size>ling_theme("ocean")$text$size)
  v <- run_task("vowel",with_plot=TRUE)$plot
  xy <- ggplot2::ggplot_build(ling_style(v,"midnight"))$data[[1L]]
  stopifnot(identical(xy$x,-ling_example("vowels")$F2),identical(xy$y,-ling_example("vowels")$F1))
  stopifnot(all(xy$colour %in% ling_palette("midnight")))
  override <- suppressMessages(v+ggplot2::scale_colour_manual(values=c("red","green","blue")))
  stopifnot(all(ggplot2::ggplot_build(ling_style(override,"midnight"))$data[[1L]]$colour %in%
            c("red","green","blue")))
  b <- run_task("rank",with_plot=TRUE)$plot
  stopifnot(all(ggplot2::ggplot_build(ling_style(b,"midnight"))$data[[1]]$fill==
                ling_palette("midnight",1)))
  for (id in c("register","prepost","duration","f0")) {
    d <- ling_style(run_task(id,with_plot=TRUE)$plot,"botanical")
    stopifnot(!grepl("Blue:|Orange|Grey:",d$labels$caption))
  }
  ann <- ling_annotate(q,c("a","b"),x=c(.4,.2),y=-.1,kind="label")
  built <- ggplot2::ggplot_build(ann)
  stopifnot(length(built$data)==3L,identical(built$data[[3]]$label,c("a","b")))
  low <- ling_style(p,"academic",foreground="#eeeeee",background="white")
  stopifnot(ling_visual_check(low)$status[9L]=="attention")
  reject(ling_style(p,"song",purpose="bad"))
  reject(ling_theme(theme="ink",style="course"))
  reject(ling_style(p,"ink",base_size=0))
  reject(ling_annotate(p,"a",1:2,1))
  reject(ling_annotate(p,"",1,1))
  reject(ling_compose(p,p,layout="AAA"))
  reject(ling_compose(p,p,layout="AA\nBA"))
  reject(ling_compose(p,p,widths=-1))
  if (requireNamespace("patchwork",quietly=TRUE)) {
    z <- ling_compose(p,q,ann,layout="AAB\n AAC",widths=c(1,1,2))
    stopifnot(inherits(z,"patchwork"),nrow(ling_visual_check(z))==30)
  }
  for (id in c(1,9,10,16,18,24)) {
    raw <- ling_gallery(id=id,render=TRUE,variant="plain")
    rendered <- ling_gallery(id=id,render=TRUE)
    stopifnot(length(ggplot2::ggplot_build(raw)$data)>0L,
      length(ggplot2::ggplot_build(rendered)$data)>0L)
  }
  cycle <- ggplot2::ggplot_build(ling_gallery(id=21,render=TRUE))$data[[3L]]
  clock <- read.csv(ling_gallery(id=21)$csv)
  lengths <- sqrt((cycle$xend-cycle$x)^2+(cycle$yend-cycle$y)^2)
  stopifnot(nrow(cycle)==24L,max(abs(lengths-clock$sessions))<1e-7,
            max(abs(sqrt(cycle$x^2+cycle$y^2)-15))<1e-7)
  grid <- ggplot2::ggplot_build(ling_gallery(id=24,render=TRUE))$data
  lexicon <- read.csv(ling_gallery(id=24)$csv)
  stopifnot(nrow(grid[[1]])==sum(lexicon$hits==0),
            nrow(grid[[2]])==sum(lexicon$hits>0),
            !anyNA(grid[[3]]$x))
  if (capabilities("png")) {
    path <- tempfile()
    a <- ling_export(q,path,"png",dpi=96)
    stopifnot(file.size(a)>1000)
    orig <- tools::md5sum(a)
    reject(ling_export(q,path,c("png","pdf")))
    reject(ling_export(q,path,"jpg"))
    reject(ling_export(q,path,c("png","tiff"),width=600,height=600,dpi=1200,overwrite=TRUE))
    stopifnot(identical(orig,tools::md5sum(a)),!file.exists(paste0(path,".tiff")))
  }
}
message("Design, brief, gallery, layout, checks and non-destructive export passed.")

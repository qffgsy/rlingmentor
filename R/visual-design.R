# Style records are data, never executable user input. No global theme changes.
.design_data <- function(name) {
  utils::read.csv(.resources("design",name), fileEncoding="UTF-8", na.strings="",
                  check.names=FALSE, stringsAsFactors=FALSE, comment.char="")
}
.theme_records <- function() .design_data("themes.csv")
.theme_key <- function(x, registry=.theme_records()) {
  .word(x)
  clean <- function(y) gsub("[- _]+", "", tolower(trimws(y)))
  j <- match(clean(x), clean(c(registry$key,registry$name,registry$label)))
  if (is.na(j)) stop("Unknown theme. Choose: ",paste(registry$key,collapse=", "))
  registry$key[(j-1L)%%nrow(registry)+1L]
}
.need_plot <- function() {
  if (!requireNamespace("ggplot2",quietly=TRUE) ||
      utils::packageVersion("ggplot2") < "3.4.0")
    stop("Install ggplot2 >= 3.4.0 to draw figures")
}
.as_colour <- function(x) {
  .word(x)
  rgb <- tryCatch(grDevices::col2rgb(x,alpha=TRUE),error=function(e) NULL)
  if (is.null(rgb) || rgb[4L,1L] != 255 || grepl("^[0-9]+$",x))
    stop("Use an opaque colour, e.g. #A64036")
  grDevices::rgb(rgb[1L,1L],rgb[2L,1L],rgb[3L,1L],maxColorValue=255)
}
.mix <- function(a,b,weight=.5) {
  m <- grDevices::col2rgb(a)*(1-weight)+grDevices::col2rgb(b)*weight
  grDevices::rgb(round(m[1L,]),round(m[2L,]),round(m[3L,]),maxColorValue=255)
}
.light <- function(x) {
  srgb <- grDevices::col2rgb(x)/255
  z <- ifelse(srgb<=.04045,srgb/12.92,((srgb+.055)/1.055)^2.4)
  as.numeric(c(.2126,.7152,.0722)%*%z)
}
.contrast <- function(a,b) {
  p <- .light(a)+.05
  q <- .light(b)+.05
  pmax(p,q)/pmin(p,q)
}
.best_ink <- function(bg) ifelse(.contrast("white",bg)>=.contrast("#101522",bg),
                                  "#FFFFFF","#101522")
.title_font <- function(key,fallback) {
  if (key %in% c("serif","sans","mono")) return(key)
  # A family found by systemfonts need not be registered in the older
  # Windows graphics device. Avoid changing windowsFonts() globally.
  device <- names(grDevices::dev.cur())
  if (device %in% c("pdf","postscript") ||
      (.Platform$OS.type=="windows" &&
       (device %in% c("windows","png","bmp","jpeg","tiff","RStudioGD") ||
        (interactive() && device=="null device")))) return(fallback)
  if (!requireNamespace("systemfonts",quietly=TRUE)) return(fallback)
  candidates <- if (key=="kai") c("LXGW WenKai","KaiTi","STKaiti","Kaiti SC") else
    c("Source Han Serif CN","Noto Serif CJK SC","Songti SC","STSong","SimSun")
  installed <- tryCatch(systemfonts::system_fonts()$family,error=function(e) character())
  c(candidates[candidates %in% installed],fallback)[1L]
}
.visual_spec <- function(theme, purpose="scientific", base_size=NULL, family=NULL,
                         accent=NULL, background=NULL, foreground=NULL, legend=NULL,
                         palette=NULL) {
  registry <- .theme_records()
  key <- .theme_key(theme,registry)
  s <- as.list(registry[match(key,registry$key),,drop=FALSE])
  .word(purpose)
  s$purpose <- .pick(tolower(purpose),c("scientific","presentation","artistic"))
  if (!is.null(family)) {
    .word(family)
    s$heading <- s$body <- family
  } else s$heading <- .title_font(s$heading,s$body)
  if (!is.null(legend)) s$legend <- .pick(legend,c("bottom","top","right","left","none"))
  if (!is.null(background)) {
    s$background <- .as_colour(background)
    if (is.null(foreground) && .contrast(s$text,s$background)<4.5)
      s$text <- .best_ink(s$background)
  }
  if (!is.null(foreground)) s$text <- .as_colour(foreground)
  colors <- c(s$primary,s$accent,s$third,s$fourth,s$fifth,s$sixth)
  if (!is.null(palette)) {
    if (!is.character(palette) || length(palette)<2L || length(palette)>30L)
      stop("Provide 2 to 30 colours")
    colors <- unname(vapply(palette,.as_colour,""))
  }
  if (!is.null(accent)) colors[2] <- .as_colour(accent)
  s$primary <- colors[1L]
  s$accent <- colors[2L]
  s$palette <- colors
  if (s$purpose=="presentation") {
    s$size <- s$size*1.18
    s$stroke <- s$stroke*1.28
    s$alpha <- max(s$alpha,.86)
    s$pad <- s$pad*.8
    s$ratio <- min(s$ratio,1.52)
  }
  if (s$purpose=="artistic") {
    s$ratio <- s$ratio*1.12
    s$pad <- s$pad*1.12
    if (s$grid=="both") s$grid <- "soft"
    if (s$axis=="frame") s$axis <- "quiet"
  }
  if (!is.null(base_size)) {
    .num(base_size,4,72,FALSE)
    s$size <- base_size
  }
  s$muted <- .mix(s$text,s$background,.20)
  s$grid_col <- .mix(s$background,s$text,if (s$grid=="soft") .085 else .155)
  s
}
# Do not silently interpolate qualitative palettes past their useful capacity.
ling_palette <- function(theme="academic", n=6L, type="qualitative",
                         accent=NULL, background=NULL, reverse=FALSE) {
  .num(n,1,256)
  .flag(reverse)
  type <- .pick(type,c("qualitative","sequential","diverging"))
  s <- .visual_spec(theme,accent=accent,background=background)
  colors <- switch(type,
    qualitative={
      if (n>12L) stop("For >12 categories use facets or a continuous scale")
      c(s$palette,vapply(s$palette,.mix,"",b=s$background,weight=.32))[seq_len(n)]
    },
    sequential=grDevices::colorRampPalette(c(.mix(s$background,s$primary,.09),s$primary),
                                             space="Lab")(n),
    diverging=grDevices::colorRampPalette(c(s$primary,s$background,s$accent),
                                            space="Lab")(n))
  if (reverse) rev(unname(colors)) else unname(colors)
}
.make_theme <- function(s) {
  .need_plot()
  blank <- ggplot2::element_blank()
  rect <- function(fill,col=NA,w=.35)
    ggplot2::element_rect(fill=fill,colour=col,linewidth=w)
  line <- function(col,w=.34,type=1)
    ggplot2::element_line(colour=col,linewidth=w,linetype=type)
  txt <- ggplot2::element_text
  m <- ggplot2::margin
  g <- if (s$grid=="none") blank else
    line(s$grid_col,if (s$key=="geometry") .4 else .29,
         if (s$key %in% c("song","midnight")) 3 else 1)
  xline <- if (s$axis %in% c("base","quiet"))
    line(if (s$axis=="quiet") .mix(s$text,s$background,.62) else s$muted,
         if (s$key=="editorial") .75 else .32) else blank
  yline <- if (s$axis=="quiet") xline else blank
  ticks <- if (s$axis=="frame" || s$key %in% c("academic","ocean","japanese"))
    line(s$muted,.30) else blank
  title_col <- if (s$key %in% c("ocean","rhythm","botanical","song")) s$primary else s$text
  if (.contrast(title_col,s$background)<4.5) title_col <- s$text
  strip <- s$key %in% c("geometry","journal","ocean","nordic")
  z <- s$size
  ggplot2::theme_minimal(base_size=z,base_family=s$body) +
    ggplot2::theme(
      text=txt(colour=s$text,lineheight=1.05),
      axis.text=txt(colour=s$muted,size=z*.84),
      axis.title=txt(colour=s$text,size=z*.92),
      axis.title.x=txt(margin=m(t=z*.62)),axis.title.y=txt(margin=m(r=z*.62)),
      axis.ticks=ticks,axis.ticks.length=grid::unit(z*.22,"pt"),
      axis.line.x=xline,axis.line.y=yline,
      panel.grid.major.x=if(s$grid %in% c("both","x")) g else blank,
      panel.grid.major.y=if(s$grid %in% c("both","y","soft")) g else blank,
      panel.grid.minor=blank,panel.spacing=grid::unit(z*1.15,"pt"),
      panel.border=if (s$axis=="frame") rect(NA,s$muted,s$stroke*.77) else blank,
      panel.background=rect(s$background),plot.background=rect(s$background),
      plot.title.position="plot",plot.caption.position="plot",
      plot.title=txt(family=s$heading,size=z*s$ratio,face=s$face,hjust=s$align,
                     colour=title_col,margin=m(b=z*.43),lineheight=1.05),
      plot.subtitle=txt(colour=s$muted,size=z*.96,hjust=s$align,margin=m(b=z*1.1)),
      plot.caption=txt(colour=s$muted,size=z*.78,hjust=if(s$key=="journal") 1 else s$align,
                       margin=m(t=z*.9),lineheight=1.12),
      plot.tag=txt(family=s$heading,colour=s$accent,face="bold",size=z*1.14),
      plot.margin=m(s$pad,s$pad*1.14,s$pad*.87,s$pad*1.1),
      legend.position=s$legend,legend.title=txt(size=z*.86,face="bold",colour=s$text),
      legend.text=txt(size=z*.82,colour=s$text),
      legend.background=rect(s$background),legend.key=rect(s$background),
      legend.key.size=grid::unit(z*1.18,"pt"),legend.box.spacing=grid::unit(z*.48,"pt"),
      strip.text=txt(size=z*.93,colour=s$text,face=if(strip) "bold" else "plain",
                     margin=m(t=z*.36,b=z*.36)),
      strip.background=if(strip) rect(.mix(s$background,s$primary,.09)) else blank)
}

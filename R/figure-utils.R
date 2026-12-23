# Study graphics use independent units whenever those units are available.
.blue <- "#0072B2"
.orange <- "#C84A00"
.dark <- "#18354C"
.ochre <- c("#0072B2","#D55E00","#008569","#9D4B86","#5B5997","#995D07",
            "#3989A8","#353535","#AC8245")
.palette <- function(x) rep(.ochre,length.out=length(unique(x)))
.fig <- function() ling_theme(11) + ggplot2::theme(
  plot.title=ggplot2::element_text(face="bold",size=12,colour=.dark),
  plot.subtitle=ggplot2::element_text(size=10,colour=.dark),
  plot.caption=ggplot2::element_text(size=9,colour="#415468",hjust=0),
  legend.position="bottom", strip.background=ggplot2::element_blank(),
  strip.text=ggplot2::element_text(face="bold"),plot.margin=ggplot2::margin(10,14,9,9))
.blank_map <- function() ggplot2::theme(axis.title=ggplot2::element_blank(),
  axis.line=ggplot2::element_blank(),axis.ticks=ggplot2::element_blank(),
  axis.text=ggplot2::element_blank())
.pick <- function(x,choices) {
  .word(x)
  if (!x %in% choices) stop("Expected one of ", paste(choices,collapse=", "))
  x
}
.nums <- function(d, cols, low=-Inf, high=Inf, integers=FALSE) {
  require_cols(d,cols)
  d <- .clean(d)
  for (name in cols) {
    x <- suppressWarnings(as.numeric(d[[name]]))
    if (any(!is.finite(x) | x<low | x>high) || (integers && any(x!=floor(x))))
      stop("Invalid values in ",name)
    d[[name]] <- x
  }
  d
}
.one <- function(x,what) {
  if (length(unique(x))!=1L) stop("Supply one shared ",what)
  x[1L]
}
.unique_key <- function(d,cols) {
  require_cols(d,cols)
  if (anyDuplicated(d[cols])) stop("Duplicate observation key: ",paste(cols,collapse=", "))
}
.checklevel <- function(level) .num(level,.5,.999,FALSE)
.percent <- function(x) paste0(round(100*x,1),"%")
.rand <- function(seed,expr) {
  .num(seed,0,.Machine$integer.max)
  had <- exists(".Random.seed",globalenv(),inherits=FALSE)
  if (had) old <- get(".Random.seed",globalenv(),inherits=FALSE)
  on.exit(if (had) assign(".Random.seed",old,envir=globalenv()) else
    if (exists(".Random.seed",globalenv(),inherits=FALSE)) rm(".Random.seed",envir=globalenv()))
  set.seed(seed)
  force(expr)
}
.by <- function(d,keys,fun) {
  if (!nrow(d)) stop("No observations for this plot")
  index <- .id(d[[keys[1L]]])
  for (v in keys[-1L]) index <- .pair_id(index,d[[v]])
  parts <- split(seq_len(nrow(d)),index)
  .clean(do.call(rbind,lapply(parts,function(i) {
    r <- fun(d[i,,drop=FALSE])
    cbind(d[rep(i[1],nrow(r)),keys,drop=FALSE],r)
  })))
}
# Equal-weight means with t intervals for independent units.
.unit_ci <- function(v,level=.95) {
  .checklevel(level)
  m <- mean(v)
  n <- length(v)
  half <- if(n>=2) stats::qt((1+level)/2,n-1)*stats::sd(v)/sqrt(n) else NA_real_
  data.frame(n=n,estimate=m,lower=m-half,upper=m+half,level=level)
}
# Wilson score interval without continuity correction.
.score_ci <- function(k,n,level) {
  .checklevel(level)
  if (any(n<1 | k<0 | k>n)) stop("Require 0 <= hits <= total and positive total")
  z <- stats::qnorm((1+level)/2)
  p <- k/n
  den <- 1+z^2/n
  mid <- (p+z^2/(2*n))/den
  half <- z*sqrt(p*(1-p)/n+z^2/(4*n^2))/den
  data.frame(rate=p,lower=ifelse(k==0,0,pmax(0,mid-half)),
             upper=ifelse(k==n,1,pmin(1,mid+half)),level=level)
}
# All output devices use physical dimensions in mm. Vector devices keep text.
export_figure <- function(plot, file, width=160, height=110, dpi=300,
                          format=NULL, family=NULL, overwrite=FALSE) {
  .word(file)
  .flag(overwrite)
  .num(width,30,600,FALSE)
  .num(height,30,600,FALSE)
  .num(dpi,72,1200)
  if (!inherits(plot,"ggplot")) stop("Supply a ggplot figure")
  if (is.null(format)) format <- tolower(tools::file_ext(file))
  format <- .pick(tolower(format), c("png","pdf","svg","tif","tiff"))
  if (file.exists(file) && !overwrite) stop("File exists. Use another path or overwrite=TRUE.")
  if (!dir.exists(dirname(file))) stop("Output directory is missing")
  if (!is.null(family)) {
    .word(family)
    plot <- plot + ggplot2::theme(text=ggplot2::element_text(family=family))
  }
  if (format %in% c("png","tif","tiff") && (width*dpi/25.4)*(height*dpi/25.4)>6e7)
    stop("Image exceeds 60 megapixels. Lower the DPI or dimensions.")
  if (format=="svg" && !requireNamespace("svglite",quietly=TRUE))
    stop("Install svglite for editable SVG text")
  if (format=="pdf" && !capabilities("cairo")) stop("This R build lacks Cairo PDF")
  device <- switch(format, png="png",pdf=grDevices::cairo_pdf,svg=svglite::svglite,
    tif=, tiff="tiff")
  bg <- "white"
  if (!inherits(plot,"patchwork")) {
    candidate <- plot$theme$plot.background$fill
    if (length(candidate)==1L && !is.na(candidate)) bg <- candidate
  }
  if (format %in% c("tif","tiff"))
    ggplot2::ggsave(file,plot,device=device,width=width,height=height,units="mm",
                    dpi=dpi,bg=bg,compression="lzw")
  else ggplot2::ggsave(file,plot,device=device,width=width,height=height,units="mm",
                       dpi=dpi,bg=bg)
  invisible(normalizePath(file,winslash="/",mustWork=TRUE))
}

# Explicit glyph checks, including CJK and IPA, without redistributing fonts.
check_figure_font <- function(family="sans", text="\u4e4b\u5b78\u8a9e\u97f3\u0283\u014b\u0255\u026f\u02c8") {
  .word(family)
  .word(text)
  if (!requireNamespace("systemfonts",quietly=TRUE)) stop("Install systemfonts first")
  ch <- unique(strsplit(enc2utf8(text),"",fixed=TRUE)[[1]])
  g <- systemfonts::glyph_info(ch,family=family)
  data.frame(character=ch,code=sprintf("U+%04X",utf8ToInt(paste0(ch,collapse=""))),
             family=family,available=g$index!=0)
}

.labels <- function(mapping,size=3.2) {
  if (requireNamespace("ggrepel", quietly=TRUE))
    ggrepel::geom_text_repel(mapping,size=size,seed=42,show.legend=FALSE,
        max.overlaps=25,max.iter=3000,min.segment.length=0,segment.colour="#97A9B9",
        segment.size=.25,box.padding=.26)
  else ggplot2::geom_text(mapping,size=size,vjust=-1,
                     check_overlap=TRUE,show.legend=FALSE)
}

# Tag only scales created for nominal encodings by this package.
# A user-provided scale (including one added afterwards) always takes priority.
.course_scale <- function(scale, role) {
  scale$ling_scheme <- role
  scale
}
.study_discrete <- function(plot,p,s) {
  aes <- unique(unlist(lapply(plot$layers,function(z) .mapped(plot,z))))
  built <- NULL
  for (a in intersect(aes,c("colour","fill"))) {
    sc <- plot$scales$get_scales(a)
    role <- if (is.null(sc)) "auto" else sc$ling_scheme
    if (is.null(role)) next
    guide <- if (is.null(sc)) "legend" else sc$guide
    keys <- switch(role,sign=c(.ink,.accent),effect=c(.blue,.orange),
      left=c("Left","Right"),ca=c("Document","Feature"), cloud=.ochre[1:5],NULL)
    if (!is.null(keys)) {
      if (length(keys)>length(s$palette)) next
      pal <- stats::setNames(s$palette[seq_along(keys)],keys)
      if (role %in% c("sign","effect","cloud")) guide <- "none"
    } else {
      if (is.null(built)) built <- ggplot2::ggplot_build(plot)
      trained <- built$plot$scales$get_scales(a)
      if (is.null(trained) || !trained$is_discrete() ||
          inherits(trained,"ScaleDiscreteIdentity")) next
      n <- length(trained$get_limits())
      if (!n || n>length(s$palette)) next
      pal <- s$palette
    }
    z <- if (a=="colour") ggplot2::scale_colour_manual(values=pal,guide=guide) else
      ggplot2::scale_fill_manual(values=pal,guide=guide)
    if (role!="auto") z <- .course_scale(z,role)
    p <- suppressMessages(p+z)
  }
  p
}
# Shape and position still identify the highlighted statistic in monochrome.
.study_caption <- function(p) {
  text <- p$labels$caption
  if (is.null(text) || !is.character(text) || length(text)!=1L || is.na(text)) return(p)
  updated <- sub("^Orange line shows paired group means$", "Thick line shows paired group means",text)
  updated <- sub("^Orange line: cumulative share[.]$", "Line shows cumulative share.",updated)
  updated <- sub("^One point per document[.] Orange: mean and ",
                 "One point per document. Offset mean and ",updated)
  updated <- sub("^Grey: tokens[.] Blue: speakers[.] Orange: speaker mean and ",
                 "Small dots: tokens. Offset dots: speakers.\nRightmost: speaker mean and ",updated)
  updated <- sub("^Blue: equal-speaker mean[.] Grey: ",
                 "Thick line: equal-speaker mean. Thin lines: ",updated)
  updated <- sub("^Blue: equal-speaker mean[.] Band: ",
                 "Line: equal-speaker mean. Band: ",updated)
  if (!identical(text,updated)) p <- p+ggplot2::labs(caption=updated)
  p
}

# Copy each Layer rather than changing shared ggproto environments by reference.
.assert_panel <- function(plot) {
  .need_plot()
  if (!inherits(plot,"ggplot") || inherits(plot,"patchwork"))
    stop("Supply a single ggplot. Style or annotate panels before composition.")
}
.mapped <- function(plot, layer) unique(c(if (isTRUE(layer$inherit.aes)) names(plot$mapping),
                                           names(layer$mapping)))
.decorate <- function(layer,plot,s,network,marks) {
  if (!marks) return(layer)
  geom <- class(layer$geom)[1L]
  params <- layer$aes_params
  mapped <- .mapped(plot,layer)
  free <- function(a) !a %in% mapped && length(params[[a]])<=1L
  is_text <- inherits(layer$geom,"GeomText") || inherits(layer$geom,"GeomLabel") ||
    geom %in% c("GeomTextRepel","GeomLabelRepel")
  if (is_text) {
    if (free("family")) params$family <- s$body
    if (free("size") && !is.null(params$size))
      params$size <- params$size*max(.85,min(s$size/11,1.30))
    if (network && geom=="GeomLabel") {
      params$colour <- .best_ink(s$primary)
      if (s$key %in% c("editorial","geometry","midnight")) params$fontface <- "bold"
    } else if (free("colour") && !"fill" %in% mapped &&
               (is.null(params$colour) || !params$colour %in% c("white","#FFFFFF"))) {
      params$colour <- if (isTRUE(params$colour %in% c(.orange,.accent))) s$accent else s$text
    }
    if (geom=="GeomLabel" && free("fill") && is.null(params$fill))
      params$fill <- s$background
    return(ggplot2::ggproto(NULL,layer,aes_params=params))
  }
  point <- inherits(layer$geom,"GeomPoint")
  stroke <- geom %in% c("GeomLine","GeomPath","GeomSmooth","GeomSegment","GeomCurve",
                        "GeomPointrange","GeomLinerange","GeomErrorbar","GeomStep")
  if (point || stroke) {
    if (free("colour") && (is.null(params$colour) || !is.na(params$colour))) {
      col <- params$colour
      params$colour <- if (is.null(col)) s$primary else if (col %in%
        c(.orange,.accent,"#D55E00")) s$accent else if (col %in%
        c("grey45","#8597B1","#97A9B9","#5985A4","#8297A8","#758C9F","#8D9CA8"))
        .mix(s$text,s$background,.23) else if (col=="#C4D4E1") .mix(s$text,s$background,.73) else
        if(col %in% c(.dark,"black","#000000")) s$text else s$primary
    }
    if (free("alpha")) params$alpha <- if (is.null(params$alpha)) s$alpha else
      min(1,params$alpha*s$alpha/.88)
    if (point) {
      if (free("shape") && !"fill" %in% mapped && is.null(params$shape)) {
        params$shape <- s$shape
        if (s$shape %in% 21:25 && is.null(params$fill)) params$fill <- s$background
      }
      if (free("size")) params$size <- if (is.null(params$size)) 2+s$stroke else
        params$size*max(.9,min(1.35,s$size/11))
    }
    if (stroke && free("linewidth") && !"size" %in% mapped)
      params$linewidth <- if (is.null(params$linewidth)) s$stroke else
        params$linewidth*sqrt(s$stroke/.52)
  }
  if (geom %in% c("GeomCol","GeomBar","GeomArea","GeomViolin","GeomBoxplot","GeomRibbon") &&
      free("fill") && (is.null(params$fill) || !is.na(params$fill)))
    params$fill <- if (geom %in% c("GeomRibbon","GeomBoxplot","GeomViolin"))
      .mix(s$background,s$primary,.23) else s$primary
  if (geom=="GeomBoxplot" && free("colour") && !isTRUE(is.na(params$colour))) params$colour <- s$muted
  if (geom=="GeomRect" && free("fill") && identical(params$fill,.dark)) params$fill <- s$text
  if (geom %in% c("GeomVline","GeomHline","GeomAbline") && free("colour"))
    params$colour <- s$muted
  ggplot2::ggproto(NULL,layer,aes_params=params)
}
# Protect blank axes for diagrams, deliberately rotated labels and specialised scales.
.retain_axes <- function(t, original) {
  keep <- list()
  for (prefix in c("axis.title","axis.line","axis.ticks","axis.text","panel.grid")) {
    if (inherits(original[[prefix]],"element_blank")) {
      keep[[prefix]] <- ggplot2::element_blank()
      for (xy in c("x","y")) {
        k <- if(prefix=="panel.grid") paste0("panel.grid.major.",xy) else paste0(prefix,".",xy)
        keep[[k]] <- ggplot2::element_blank()
      }
    }
  }
  for (xy in c("x","y")) {
    k <- paste0("axis.text.",xy)
    z <- original[[k]]
    if (inherits(z,"element_blank")) keep[[k]] <- z
    else if (!is.null(z) && !is.null(z$angle) && !identical(z$angle,0))
      keep[[k]] <- ggplot2::element_text(angle=z$angle,hjust=z$hjust,vjust=z$vjust)
  }
  if (length(keep)) t+do.call(ggplot2::theme,keep) else t
}
ling_style <- function(plot, theme="academic", purpose="scientific", base_size=NULL,
                       family=NULL, accent=NULL, background=NULL, foreground=NULL,
                       palette=NULL, legend=NULL, marks=TRUE) {
  .assert_panel(plot)
  .flag(marks)
  s <- .visual_spec(theme,purpose,base_size,family,accent,background,foreground,legend,palette)
  network <- any(vapply(plot$layers,function(layer)
    inherits(layer$geom,"GeomLabel") && all(c("token","degree","role") %in% names(layer$data)) &&
      "fill" %in% names(layer$mapping),logical(1)))
  p <- plot + .retain_axes(.make_theme(s),plot$theme)
  p$layers <- lapply(plot$layers,.decorate,plot=plot,s=s,network=network && marks,marks=marks)
  if (marks && network) {
    p <- suppressMessages(p+ggplot2::scale_fill_manual(values=c(Target=s$accent,Term=s$primary)))
    # Separate text colours when one group needs dark ink and the other light ink.
    for (i in seq_along(p$layers)) {
      z <- p$layers[[i]]
      if (inherits(z$geom,"GeomLabel") && "role" %in% names(z$data)) {
        a <- z$aes_params
        a$colour <- .best_ink(ifelse(z$data$role=="Target",s$accent,s$primary))
        p$layers[[i]] <- ggplot2::ggproto(NULL,z,aes_params=a)
      }
    }
  }
  if (marks && !network) p <- .study_discrete(plot,p,s)
  if (marks) p <- .study_caption(p)
  fill <- plot$scales$get_scales("fill")
  if (s$legend %in% c("top","bottom") && inherits(fill,"ScaleContinuous") &&
      !inherits(fill,"ScaleBinned") && identical(fill$guide,"colourbar"))
    p <- p + ggplot2::theme(legend.key.width=grid::unit(s$size*2.12,"pt"))
  attr(p,"ling_design") <- s
  p
}

ling_annotate <- function(plot, label, x, y, kind="text", colour=NULL, size=3.6,
                          hjust=.5, vjust=.5, family=NULL, fontface="plain") {
  .assert_panel(plot)
  kind <- .pick(kind,c("text","label"))
  fontface <- .pick(fontface,c("plain","bold","italic","bold.italic"))
  if (!is.character(label) || !length(label) || any(.blank(label)) || length(label)>500)
    stop("Supply 1 to 500 plain text labels")
  for (v in list(x,y)) {
    if (!length(v) || !length(v) %in% c(1L,length(label)) ||
        !(is.numeric(v) || is.character(v) || inherits(v,"Date")) ||
        any(.blank(v)) || (is.numeric(v) && any(!is.finite(v))))
      stop("Supply one position or one finite position per label")
  }
  .num(size,.5,35,FALSE)
  .num(hjust,-3,4,FALSE)
  .num(vjust,-3,4,FALSE)
  s <- attr(plot,"ling_design")
  if (is.null(s)) s <- .visual_spec("academic")
  if (is.null(family)) family <- s$body
  .word(family)
  if (is.null(colour)) colour <- s$accent
  colour <- .as_colour(colour)
  args <- list(geom=kind,x=x,y=y,label=label,size=size,colour=colour,hjust=hjust,
               vjust=vjust, family=family, fontface=fontface,parse=FALSE)
  if (kind=="label") args$fill <- s$background
  plot + do.call(ggplot2::annotate,args)
}

ling_compose <- function(..., layout=NULL, tags=TRUE, widths=NULL, heights=NULL,
                         title=NULL, caption=NULL, guides="keep") {
  plots <- list(...)
  if (length(plots)==1L && is.list(plots[[1]]) && !inherits(plots[[1]],"ggplot"))
    plots <- plots[[1]]
  if (length(plots)<2L || length(plots)>26L ||
      !all(vapply(plots,inherits,logical(1),"ggplot"))) stop("Supply 2 to 26 ggplots")
  .flag(tags)
  guides <- .pick(guides,c("keep","collect","auto"))
  if (!is.null(title)) .word(title)
  if (!is.null(caption)) .word(caption)
  if (is.null(layout)) layout <- paste0(LETTERS[seq_along(plots)],collapse="")
  .word(layout)
  lines <- trimws(strsplit(layout,"\n",fixed=TRUE)[[1L]])
  lines <- lines[nzchar(lines)]
  if (!length(lines) || length(lines)>100L || max(nchar(lines))>100L ||
      length(unique(nchar(lines)))!=1L || any(grepl("[^A-Z#]",lines)))
    stop("Use an equal-width grid of capital letters and # for gaps")
  cells <- do.call(rbind,strsplit(lines,"",fixed=TRUE))
  ids <- LETTERS[seq_along(plots)]
  if (!setequal(setdiff(as.vector(cells),"#"),ids))
    stop("Each plot must occupy one letter, starting with A")
  for (id in ids) {
    xy <- which(cells==id,arr.ind=TRUE)
    if (any(cells[min(xy[,1]):max(xy[,1]),min(xy[,2]):max(xy[,2])]!=id))
      stop("Each letter must fill a rectangle")
  }
  check_weight <- function(x,n) {
    if (!is.null(x) && (!is.numeric(x) || length(x)!=n || any(!is.finite(x) | x<=0)))
      stop("Supply one positive weight per column or row")
  }
  check_weight(widths,ncol(cells))
  check_weight(heights,nrow(cells))
  if (!requireNamespace("patchwork",quietly=TRUE) ||
      utils::packageVersion("patchwork")<"1.1.2") stop("Install patchwork >= 1.1.2 for composition")
  patchwork::wrap_plots(unname(plots),design=paste(lines,collapse="\n"),
      widths=widths,heights=heights,guides=guides) +
    patchwork::plot_annotation(tag_levels=if(tags)"A" else NULL,
                               title=title,caption=caption)
}

# Stage every requested device in the destination filesystem before committing.
ling_export <- function(plot, file, formats=NULL, width=180, height=120, dpi=300,
                        family=NULL, overwrite=FALSE) {
  .word(file)
  .flag(overwrite)
  if (!inherits(plot,"ggplot")) stop("Supply a ggplot or a patchwork")
  .need_plot()
  valid <- c("png","pdf","svg","tif","tiff")
  ext <- tolower(tools::file_ext(file))
  if (is.null(formats)) {
    formats <- .pick(ext,valid)
    files <- file
  } else {
    if (!is.character(formats) || !length(formats) || anyNA(formats) ||
        !all(tolower(formats) %in% valid) || anyDuplicated(tolower(formats)))
      stop("Supply distinct png, pdf, svg, tif or tiff formats")
    formats <- tolower(formats)
    stem <- if (ext %in% valid) tools::file_path_sans_ext(file) else file
    files <- paste(stem,formats,sep=".")
  }
  if (any(!dir.exists(dirname(files))) || any(dir.exists(files))) stop("Invalid destination")
  existed <- file.exists(files)
  if (any(existed) && !overwrite) stop("Output exists. Choose another name or set overwrite=TRUE.")
  stage <- vapply(formats,function(x) tempfile(".ling-",dirname(file),paste0(".",x)),"")
  back <- vapply(files,function(x) tempfile(".ling-backup-",dirname(x)),"")
  moved <- done <- rep(FALSE,length(files))
  ok <- FALSE
  on.exit({
    if (!ok) {
      if (any(done)) file.remove(files[done])
      for (j in which(moved)) if (!file.rename(back[j],files[j]))
        warning("Recover the original manually from ",back[j])
    } else if (any(moved)) file.remove(back[moved])
    if (any(file.exists(stage))) file.remove(stage[file.exists(stage)])
  })
  for (j in seq_along(files)) {
    export_figure(plot,stage[j],width,height,dpi,formats[j],family)
    if (!file.exists(stage[j]) || file.size(stage[j])<1) stop("Empty output for ",formats[j])
  }
  for (j in seq_along(files)) {
    if (existed[j]) {
      moved[j] <- file.rename(files[j],back[j])
      if (!moved[j]) stop("Cannot replace ",files[j])
    }
    if (file.exists(files[j])) stop("Destination changed during export")
    done[j] <- file.rename(stage[j],files[j])
    if (!done[j]) stop("Cannot write ",files[j])
  }
  ok <- TRUE
  invisible(stats::setNames(normalizePath(files,winslash="/",mustWork=TRUE),formats))
}
# Automated diagnostics deliberately separate evidence from editorial judgement.
ling_visual_check <- function(plot, width=180, height=120, purpose=NULL,
                              question=NULL, sample_text=NULL) {
  .need_plot()
  if (!inherits(plot,"ggplot")) stop("Supply a ggplot or composition")
  .num(width,30,600,FALSE)
  .num(height,30,600,FALSE)
  if (!is.null(question)) .word(question)
  if (!is.null(sample_text)) .word(sample_text)
  if (inherits(plot,"patchwork")) {
    # Patchwork exposes its panels via [[.patchwork, not a regular list.
    checks <- lapply(seq_len(length(plot)),function(i) {
      child <- plot[[i]]
      if (is.null(child) || !inherits(child,"ggplot")) return(NULL)
      sub <- ling_visual_check(child,width,height,purpose,question,sample_text)
      sub$panel <- paste(i,sub$panel,sep=".")
      sub
    })
    out <- do.call(rbind,checks)
    if (is.null(out)) stop("Check panels individually")
    out$inspect[out$dimension=="balance"] <- "Check each allocated panel at final size, tags and shared guides."
    return(out)
  }
  s <- attr(plot,"ling_design")
  if (is.null(purpose)) purpose <- if (is.null(s)) "scientific" else s$purpose
  .word(purpose)
  purpose <- .pick(tolower(purpose),c("scientific","presentation","artistic"))
  warnings <- character()
  built <- withCallingHandlers(ggplot2::ggplot_build(plot),warning=function(w) {
    warnings <<- c(warnings,conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  parts <- built$data
  kinds <- vapply(plot$layers,function(z) sub("^Geom","",class(z$geom)[1L]),"")
  n <- sum(vapply(parts,nrow,integer(1)))
  labels <- parts[grepl("Text|Label",kinds)]
  nl <- sum(vapply(labels,nrow,integer(1)))
  duplicate_labels <- sum(vapply(labels,function(x) {
    keys <- intersect(names(x),c("PANEL","x","y"))
    if(length(keys)<2L) 0 else sum(duplicated(x[keys]))
  },numeric(1)))
  missing <- sum(vapply(parts,function(x) {
    c0 <- intersect(c("x","y","xend","yend"),names(x))
    if (length(c0)) sum(!stats::complete.cases(x[c0])) else 0
  },numeric(1)))
  getval <- function(x,alt) if (!length(x) || is.na(x[1])) alt else x[1]
  t <- plot$theme
  bg <- getval(t$plot.background$fill,"white")
  fg <- getval(t$text$colour,"black")
  size <- getval(t$text$size,NA_real_)
  font <- getval(t$text$family,"sans")
  if (!nzchar(font)) font <- "sans"
  glyph <- "No glyph audit"
  glyph_risk <- FALSE
  if (!is.null(sample_text) && requireNamespace("systemfonts",quietly=TRUE)) {
    z <- tryCatch(check_figure_font(font,sample_text),error=function(e) NULL)
    if (!is.null(z)) {
      glyph <- sprintf("%d/%d sample glyphs in selected match",sum(z$available),nrow(z))
      glyph_risk <- any(!z$available)
    }
  }
  ratio <- tryCatch(.contrast(fg,bg)[1],error=function(e) NA_real_)
  inks <- unique(unlist(lapply(parts,function(x) {
    unlist(lapply(x[intersect(names(x),c("colour","fill"))],as.character),use.names=FALSE)
  })))
  inks <- inks[!is.na(inks) & !inks %in% c("transparent","NA")]
  vars <- unique(unlist(lapply(plot$layers,function(l) .mapped(plot,l))))
  multi <- any(c("shape","linetype","label") %in% vars)
  title <- plot$labels$title
  head_n <- if(is.character(title)) max(c(0,nchar(strsplit(title,"\n",fixed=TRUE)[[1]],type="width"))) else 0
  panels <- nrow(built$layout$layout)
  dense <- nl/(width*height/100)
  hint <- if (is.null(s)) "custom / unspecified" else s$key
  issue <- c(length(warnings)>0 || missing>0, !length(kinds),length(inks)>12L,
             head_n>width/2 || (!head_n && purpose=="presentation"),
             panels>1 && (width*height/panels)<3000,
             glyph_risk || (!is.na(size) && size<if(purpose=="presentation") 11 else 7),
             duplicate_labels>0,dense>.35,is.na(ratio) || ratio<4.5 ||
             (length(inks)>2L && !multi),FALSE)
  out <- data.frame(
    panel="main",
    dimension=c("accuracy","choice","colour","hierarchy","balance","typography",
                "labels","density","accessibility","intent"),
    status=ifelse(issue,"attention","review"),
    evidence=c(
      sprintf("%d missing positions, %d build warnings. %s",missing,length(warnings),
              paste(unique(warnings),collapse=" | ")),
      paste(c(kinds,question),collapse=" / "),
      sprintf("%d rendered colour values, including ramps",length(inks)),
      sprintf("Longest title line approx. %d columns",head_n),
      sprintf("%g x %g mm, %d panels",width,height,panels),
      sprintf("%s, %s pt. %s",font,round(size,1),glyph),
      sprintf("%d labels, %d coincident centres",nl,duplicate_labels),
      sprintf("%d layer rows, %.2f labels per square cm",n,dense),
      sprintf("Nominal text/background %.2f:1. Shape, line or label mapping: %s",ratio,multi),
      paste(hint,purpose,sep=" / ")),
    inspect=c(
      "Verify denominators, units, uncertainty, axis direction and dropped records against the input.",
      "Could position or a paired display answer the question more directly?",
      "Check semantic colours, accents, alpha and continuous scales against the actual background.",
      "At reading distance, which comparison comes first?",
      "Inspect margins, facets, guides and balance at the requested dimensions.",
      "Inspect actual Chinese, Latin and IPA glyphs in every output device.",
      "Check clipped or overlapping labels, repeated units and leader lines after rendering.",
      "Inspect small marks after downscaling. Keep the full table accessible.",
      "Inspect grayscale and colour-vision simulations. Check contrast inside labels separately.",
      "Compare with the baseline, revise, re-render and record what remains uncertain."),
    stringsAsFactors=FALSE)
  attr(out,"visual_acceptance") <- "Not inspected by this function"
  out
}

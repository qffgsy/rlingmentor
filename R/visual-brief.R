# A local bilingual cue sheet, not a model. Never pass user text to eval/parse.
ling_brief <- function(request, task=NULL, theme=NULL, purpose=NULL, mode=NULL) {
  .word(request)
  if (nchar(request)>16000L) stop("Use a short research or design brief")
  cues <- .design_data("intents.csv")
  rules <- .design_data("tasks.csv")
  gallery <- .design_data("gallery.csv")
  registry <- .theme_records()
  tasks <- ling_tasks()
  hits <- function(patterns) vapply(patterns,grepl,logical(1),x=request,ignore.case=TRUE,perl=TRUE)
  choose <- function(kind,override,fallback) {
    rows <- cues[cues$kind==kind,,drop=FALSE]
    if (!is.null(override)) {
      if (kind=="theme") return(.theme_key(override))
      return(.pick(override,rows$key))
    }
    found <- rows$key[hits(rows$pattern)]
    if (kind=="theme") {
      exact <- registry$key[hits(paste0("\\b",registry$name,"\\b"))]
      found <- c(exact,found)
    }
    c(found,fallback)[1L]
  }
  mode <- choose("mode",mode,cues$key[cues$kind=="mode"][4L])
  purpose <- choose("purpose",if(!is.null(purpose)) tolower(purpose) else NULL,"scientific")
  selected <- rules$task[hits(rules$pattern)]
  exact <- rules$task[hits(paste0("(?<![A-Za-z0-9_])",rules$task,"(?![A-Za-z0-9_])"))]
  selected <- unique(c(exact,selected))
  if (!is.null(task)) selected <- unique(c(.pick(task,tasks$task),selected))
  id <- if (length(selected)) selected[1L] else NA_character_
  suggested <- if (identical(id,"vowel") && purpose=="artistic") "botanical" else
    switch(purpose,scientific="academic",presentation="editorial",artistic="rhythm")
  theme <- choose("theme",theme,suggested)
  design <- cues$why[match(c(mode,theme,purpose),cues$key)]
  i <- match(id,tasks$task)
  example <- tasks$example[i]
  spec <- .visual_spec(theme,purpose)
  by_task <- which(gallery$task==id)
  by_style <- which(gallery$theme==theme)
  match_id <- unique(c(intersect(by_style,by_task),by_task,by_style))
  if (!grepl("clock|cyclic|24 ?h|\u5468\u671f|\u5c0f\u65f6",request,ignore.case=TRUE) &&
      theme!="geometry") match_id <- match_id[gallery$id[match_id]!=21L]
  fields <- if (!is.na(example)) names(ling_example(example)) else character()
  list(mode=mode,task=id,candidates=selected,function_name=tasks$function_name[i],
       reference_data=example,example_columns=fields,theme=theme,purpose=purpose,
       design=design,palette=spec$palette,base_size=spec$size,grid=spec$grid,
       legend=spec$legend,marker=spec$shape,
       guard=if (is.na(id)) "Confirm research unit, fields and target before choosing a method."
             else rules$check[match(id,rules$task)],
       gallery=gallery$id[match_id], needs_data=TRUE)
}

# The only executable recipes are numbered files in this installed package.
# Gallery CSVs and free-text requests never supply a file name or executable text.
ling_gallery <- function(theme=NULL, id=NULL, render=FALSE, variant="styled",
                         purpose=NULL) {
  .flag(render)
  variant <- .pick(variant,c("styled","plain"))
  if (!is.null(purpose)) {
    .word(purpose)
    purpose <- .pick(tolower(purpose),c("scientific","presentation","artistic"))
  }
  catalogue <- .design_data("gallery.csv")
  if (!is.null(theme)) {
    key <- .theme_key(theme)
    catalogue <- catalogue[catalogue$theme==key,,drop=FALSE]
  }
  if (!is.null(id)) {
    if (is.character(id) && length(id)==1L && !is.na(id) && grepl("^[0-9]{1,2}$",id))
      id <- as.integer(id)
    .num(id,1,24)
    catalogue <- catalogue[catalogue$id==id,,drop=FALSE]
    if (!nrow(catalogue)) stop("The gallery id and theme do not match")
  }
  catalogue$source <- file.path(.resources("atelier"),sprintf("%02d.R",catalogue$id))
  catalogue$csv <- vapply(catalogue$dataset,function(x)
    .resources(if(x %in% c("lexicon","clock")) "atelier" else "extdata",paste0(x,".csv")),"")
  row.names(catalogue) <- NULL
  if (!render) return(catalogue)
  if (is.null(id) || nrow(catalogue)!=1L) stop("Select one gallery id to draw")
  .need_plot()
  if (is.null(purpose)) purpose <- catalogue$purpose
  d <- if (catalogue$dataset %in% c("lexicon","clock"))
    utils::read.csv(catalogue$csv,fileEncoding="UTF-8",stringsAsFactors=FALSE) else
    ling_example(catalogue$dataset)
  work <- new.env(parent=environment(ling_gallery))
  # Expose the same public grammar as library(ggplot2), without attaching it.
  for (nm in getNamespaceExports("ggplot2"))
    assign(nm,getExportedValue("ggplot2",nm),envir=work)
  source(catalogue$source,local=work,encoding="UTF-8",keep.source=FALSE)
  p <- work$draw(d,theme=catalogue$theme,purpose=purpose,styled=variant=="styled")
  if (variant=="styled" && !inherits(p,"patchwork"))
    attr(p,"ling_design") <- .visual_spec(catalogue$theme,purpose)
  p
}

# The catalogue is shared by the batch runner, the UI and executable examples.
ling_tasks <- function() {
  core <- data.frame(
    task = c("freq", "rank", "kwic", "colloc", "keywords", "doc_keywords", "ngram", "dispersion",
             "diversity", "pos", "reverse", "agreement", "prepost", "vowel", "rt", "import"),
    function_name = c("target_frequency", "frequency_rank", "kwic_table", "collocations",
                      "keywords", "document_keyness", "ngram_rank", "document_dispersion", "lexical_diversity",
                      "pos_distribution", "reverse_lookup", "annotation_agreement",
                      "prepost_analysis", "normalize_vowels", "rt_summary", "as_token_table"),
    example = c(rep("tokens", 10), "annotation", "ratings", "prepost", "vowels",
                "trials", "sentences"))
  extra <- data.frame(task=c("zipf", "cloud", "positions", "concordance", "register",
      "trend", "network", "colloc_dot", "pos_dot", "matrix",
      "flow", "vowel_summary", "f0", "duration", "rt_dist",
      "accuracy", "variants", "likert", "tree", "dependency",
      "forest", "predictions", "diagnostics", "map", "pca",
      "ca", "cluster"),
    function_name=c("plot_zipf", "plot_wordcloud", "plot_positions", "plot_concordance", "plot_document_distribution",
      "plot_period_trend", "plot_collocation_network", "plot_collocation_dots", "plot_pos_dots", "plot_transition_matrix",
      "plot_transition_flow", "plot_vowel_summary", "plot_f0", "plot_duration", "plot_rt_distribution",
      "plot_accuracy", "plot_variants", "plot_likert", "plot_dependency_tree", "plot_dependency_distribution",
      "plot_forest", "plot_predictions", "plot_diagnostics", "plot_dialect_map", "plot_pca",
      "plot_correspondence", "plot_clusters"),
    example=c("corpus", "corpus", "tokens", "tokens", "corpus",
      "periods", "tokens", "tokens", "tokens", "annotation_v1",
      "annotation", "vowels", "pitch", "durations", "trials",
      "trials", "variants", "likert", "syntax", "syntax",
      "estimates", "predictions", "regression", "regions", "features",
      "features", "features"))
  rbind(core, extra)
}

run_task <- function(task, d = NULL, ..., with_plot = FALSE) {
  .word(task)
  .flag(with_plot)
  catalogue <- ling_tasks()
  idx <- match(task, catalogue$task)
  if (is.na(idx)) stop("Unknown task. See ling_tasks()")
  example <- catalogue$example[idx]
  if (is.null(d)) d <- ling_example(example)
  args <- list(...)
  if (length(args) && (is.null(names(args)) || any(!nzchar(names(args))) ||
                       anyDuplicated(names(args)))) stop("Name each argument exactly once")
  if (with_plot && !requireNamespace("ggplot2", quietly = TRUE))
    stop("Install ggplot2 for plotting")
  fn <- catalogue$function_name[idx]
  ns <- environment(run_task)
  if (exists(paste0(".make_",task),envir=ns,inherits=FALSE)) {
    prep <- get(paste0(".make_",task),envir=ns,inherits=FALSE)
    opts <- as.list(formals(prep))[-1L]
    bad <- setdiff(names(args),names(opts))
    if (length(bad)) stop("Unknown option: ",paste(bad,collapse=", "))
    opts[names(args)] <- args
    tabs <- do.call(prep,c(list(d),opts),quote=TRUE)
    graph <- if (with_plot) get(paste0(".draw_",task),envir=ns,inherits=FALSE)(tabs)
    return(list(task=task,parameters=opts,table=tabs[[1L]],tables=tabs,plot=graph))
  }
  rank_metric <- "rate"
  if (task == "rank" && "metric" %in% names(args)) {
    rank_metric <- .pick(args$metric,c("n","rate"))
    args$metric <- NULL
  }
  style <- "classic"
  styled <- task %in% c("freq","pos","rt","vowel","reverse")
  if (styled && "style" %in% names(args)) {
    style <- args$style
    .classic(style)
    args$style <- NULL
  }
  fun <- get(fn, envir = environment(run_task), inherits = FALSE)
  allowed <- if (task == "vowel") "normalized" else names(formals(fun))[-1L]
  if (!all(names(args) %in% allowed))
    stop("Unknown option: ", paste(setdiff(names(args), allowed), collapse = ", "))
  if (task != "vowel" && "token" %in% names(d)) d$token <- as.character(d$token)
  # Documented classroom defaults are recorded in the result.
  fill <- function(k, v) if (!k %in% names(args)) args[[k]] <<- v
  if (task %in% c("freq", "kwic", "colloc", "dispersion")) fill("target", "\u4e4b")
  if (task %in% c("keywords", "doc_keywords")) {
    fill("target", "A")
    fill("reference", "B")
    if (task == "keywords") fill("test", "fisher")
  }
  if (task == "agreement") fill("raters", utils::head(unique(as.character(d$rater)), 2L))
  if (task == "diversity") fill("window", 5L)
  if (task == "vowel") fill("normalized", FALSE)
  if (task == "reverse") fill("window", 3L)
  if (task == "vowel") {
    .flag(args$normalized)
    check_vowels(d)
    ans <- if (args$normalized) normalize_vowels(d) else d
  } else {
    ans <- do.call(fun, c(list(d), args), quote = TRUE)
  }
  tabs <- switch(task,
    agreement = c(ans, list(alpha = nominal_alpha(d))),
    prepost = ans,
    rt = list(by_participant = ans$by_participant, audit = ans$audit, filtered = ans$filtered),
    reverse = list(matches = ans, transitions_all = transition_table(d)),
    dispersion = list(summary = ans, documents = document_rates(d, args$target)),
    list(result = ans))
  fig <- NULL
  if (with_plot) {
    has <- nrow(tabs[[1]]) > 0L
    fig <- switch(task,
      freq = plot_frequency(ans, style=style),
      rank = if (has) plot_rank(ans, rank_metric),
      colloc = if (has) plot_rank(ans, if (is.null(args$sort_by)) "logDice" else args$sort_by),
      keywords = if (has) plot_keyword_effects(ans),
      doc_keywords = if (has) plot_keyword_effects(ans),
      ngram = if (has) plot_rank(ans, "n", "ngram"),
      dispersion = plot_rank(tabs$documents, "rate", "doc_id"),
      diversity = if (any(is.finite(ans$MATTR))) plot_rank(ans, "MATTR", "doc_id"),
      pos = plot_pos(ans, style=style),
      reverse = plot_transition(tabs$transitions_all, style=style),
      agreement = if (nrow(ans$confusion)) plot_agreement(ans),
      prepost = if (nrow(ans$pairs)) plot_prepost(ans),
      vowel = plot_vowels(d, args$normalized, style=style),
      rt = if (has) plot_rt(ans$by_participant, style=style),
      NULL)
  }
  if (task=="rank") args$metric <- rank_metric
  if (styled) args$style <- style
  list(task = task, parameters = args, table = tabs[[1]], tables = tabs, plot = fig)
}

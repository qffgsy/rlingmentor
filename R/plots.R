# ggplot2 is optional until a plot or the workbench is requested.
if (isNamespace(environment())) utils::globalVariables(c(
  "group", "rate", "proportion", "pos", "xplot", "yplot", "vowel", "condition",
  "rt_ms", "participant_id", "context", "base", "n", "category", "value",
  "label_a", "label_b", "time", "score", "highlight", "col_text",
  "axis", "band", "CA1", "CA2", "cluster", "colour", "cook", "count", "cumulative", "direction",
  "distance", "doc_id", "duration_ms", "effect", "end", "estimate", "estimated", "F1_high",
  "F1_low", "F1_mean", "F2_high", "F2_low", "F2_mean", "feature", "fitted", "head_id", "id", "key",
  "keyword", "label", "lat", "left", "level", "leverage", "line_id", "lon", "lower", "ms", "name",
  "normal", "PC1", "PC2", "period", "point_size", "region", "relation", "residual", "right", "role",
  "segment", "share", "side", "speakers", "start", "term", "time_norm", "token", "token_id", "type",
  "types", "upper", "weight", "x", "xend", "y", "y0", "y1", "yend"))
.ink <- "#214E89"
.accent <- "#AC461F"

# Retain the original rendering path. The 1.1.0 minimal theme remains selectable.
ling_theme <- function(base_size = 11, family = "sans", style = "classic",
                       theme = NULL, purpose = "scientific", accent = NULL,
                       background = NULL, foreground = NULL, legend = NULL) {
  if (is.character(base_size) && missing(style) && is.null(theme)) {
    theme <- base_size
    base_size <- NULL
  }
  if (!is.null(theme) && !missing(style)) stop("Supply theme or style, not both")
  key <- if (is.null(theme)) style else theme
  .word(key)
  if (key %in% c("classic","course")) {
    if (any(!vapply(list(accent,background,foreground,legend),is.null,logical(1))) ||
        !identical(purpose,"scientific")) stop("Choose a new theme for visual overrides")
    size <- if (missing(base_size) || is.null(base_size)) {
      if (key=="classic") 11 else 12
    } else base_size
    .num(size, 0.01, Inf, FALSE)
    if (.classic(key)) return(.classic_ling_theme(size, family))
    return(.course_ling_theme(size, family))
  }
  .make_theme(.visual_spec(key,purpose,if (missing(base_size)) NULL else base_size,
                         if (missing(family)) NULL else family,accent,background,foreground,legend))
}
.classic <- function(style) {
  .word(style)
  if (!style %in% c("classic", "course")) stop("style: classic or course")
  identical(style,"classic")
}
plot_frequency <- function(f, style = "classic") {
  if (.classic(style)) .classic_plot_frequency(f) else .course_plot_frequency(f)
}
plot_pos <- function(p, style = "classic") {
  if (.classic(style)) .classic_plot_pos(p) else .course_plot_pos(p)
}
plot_rt <- function(m, style = "classic") {
  if (.classic(style)) .classic_plot_rt(m) else .course_plot_rt(m)
}
plot_vowels <- function(d, normalized = FALSE, style = "classic") {
  .flag(normalized)
  if (!.classic(style)) return(.course_plot_vowels(d, normalized))
  p <- .classic_plot_vowels(d, normalized)
  # ggplot2's default shape scale drops categories after six.
  k <- length(unique(d$vowel))
  if (k > 6L) p <- p + ggplot2::scale_shape_manual(
    values = rep(c(16,17,15,3,7,8,0,1,2,4,5,6,9,10,12,13,14,18),length.out=k))
  p
}
plot_transition <- function(z, style = "classic", fill_by = "proportion") {
  if (!.classic(style)) p <- .course_plot_transition(z) else p <- .classic_plot_transition(z)
  if (identical(fill_by, "proportion")) return(p)
  if (!identical(fill_by, "n")) stop("fill_by: proportion or n")
  z$col_text <- ifelse(z$n > max(z$n) * .55, "white", "#132843")
  ggplot2::ggplot(z, ggplot2::aes(context, base, fill = n)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label=n,colour=col_text)) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient(low="#F0F5FD",high="#17447B",limits=c(0,max(1,z$n))) +
    ggplot2::labs(x="Contextual category", y="Base category", fill="Tokens") +
    ling_theme(style=style)
}
classic_figures <- function(d = ling_example("tokens"), a = ling_example("annotation_v1"),
                            v = ling_example("vowels"), r = ling_example("trials"),
                            target = "\u4e4b", style = "classic") {
  list(frequency = plot_frequency(target_frequency(d, target), style),
       pos = plot_pos(pos_distribution(d), style),
       vowels = plot_vowels(v, FALSE, style), vowels_z = plot_vowels(v, TRUE, style),
       rt = plot_rt(rt_summary(r)$by_participant, style),
       transition = plot_transition(transition_table(a), style))
}

# Compatibility functions for the six 1.0.0 figures.
.classic_ling_theme <- function(base_size=11, family="sans") ggplot2::theme_classic(base_size=base_size,base_family=family)+ggplot2::theme(legend.position="bottom",plot.title.position="plot")
.classic_plot_frequency <- function(f) {
  ggplot2::ggplot(f,ggplot2::aes(x=group,y=rate))+ggplot2::geom_col(fill="#0072B2",width=.65)+ggplot2::labs(x="Corpus group",y=paste0("Occurrences per ",format(f$scale[1],scientific=FALSE,trim=TRUE)," tokens"),title=paste("Target:",f$target[1]))+.classic_ling_theme()
}
.classic_plot_pos <- function(p) {
  ggplot2::ggplot(p,ggplot2::aes(x=group,y=proportion,fill=pos))+ggplot2::geom_col(position="stack")+ggplot2::scale_y_continuous(labels=function(x)paste0(round(100*x),"%"),breaks=seq(0,1,.25))+.course_scale(ggplot2::scale_fill_viridis_d(option="D",end=.9),"nominal")+ggplot2::labs(x="Corpus group",y="Token proportion",fill="POS")+.classic_ling_theme()
}
.classic_plot_vowels <- function(d,normalized=FALSE) {
  check_vowels(d)
  if(normalized) { d <- normalize_vowels(d); d$xplot<-d$F2z; d$yplot<-d$F1z; unit<-"speaker z-score" } else { d$xplot<-d$F2; d$yplot<-d$F1; unit<-"Hz" }
  ggplot2::ggplot(d,ggplot2::aes(x=xplot,y=yplot,colour=vowel,shape=vowel))+ggplot2::geom_point(alpha=.65,size=2)+ggplot2::scale_x_reverse()+ggplot2::scale_y_reverse()+.course_scale(ggplot2::scale_colour_viridis_d(end=.9),"nominal")+ggplot2::labs(x=paste0("F2 (",unit,")"),y=paste0("F1 (",unit,")"),colour="Vowel",shape="Vowel")+.classic_ling_theme()
}
.classic_plot_rt <- function(m) {
  if(!nrow(m)) stop("No retained trials")
  ggplot2::ggplot(m,ggplot2::aes(x=condition,y=rt_ms,group=participant_id))+ggplot2::geom_line(alpha=.25,colour="grey45")+ggplot2::geom_point(colour="#0072B2",size=2)+ggplot2::labs(x="Condition",y="Participant mean RT (ms)",caption="One point per participant \u00d7 condition")+.classic_ling_theme()
}
.classic_plot_transition <- function(z) {
  ggplot2::ggplot(z,ggplot2::aes(x=context,y=base,fill=proportion))+ggplot2::geom_tile(colour="white")+ggplot2::geom_text(ggplot2::aes(label=n),colour="white",check_overlap=TRUE)+ggplot2::scale_fill_gradient(low="#657B88",high="#00446A",limits=c(0,1))+ggplot2::labs(x="Contextual category",y="Base category",fill="Row share",caption="Labels: raw token counts")+.classic_ling_theme()
}

.course_ling_theme <- function(base_size = 12, family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = family) +
    ggplot2::theme(legend.position = "bottom", plot.title.position = "plot",
                   panel.grid.minor = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold"),
                   axis.text = ggplot2::element_text(colour = "#25364B"),
                   plot.title = ggplot2::element_text(face = "bold", size = base_size + 1))
}
.course_plot_frequency <- function(f) {
  ggplot2::ggplot(f, ggplot2::aes(group, rate)) +
    ggplot2::geom_col(fill = .ink, width = .55) +
    ggplot2::labs(x = "Corpus group", y = paste("Occurrences per", f$scale[1], "tokens"),
                  title = paste("Target", f$target[1])) + .course_ling_theme()
}
.course_plot_pos <- function(p) {
  ggplot2::ggplot(p, ggplot2::aes(group, proportion, fill = pos)) +
    ggplot2::geom_col(width = .6) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"),
                                breaks = seq(0, 1, .25)) +
    .course_scale(ggplot2::scale_fill_viridis_d(option = "D", end = .9),"nominal") +
    ggplot2::labs(x = "Corpus group", y = "Token proportion", fill = "POS") + .course_ling_theme()
}
.course_plot_vowels <- function(d, normalized = FALSE) {
  check_vowels(d)
  .flag(normalized)
  if (normalized) {
    d <- normalize_vowels(d)
    d$xplot <- d$F2z
    d$yplot <- d$F1z
    unit <- "speaker z-score"
  } else {
    d$xplot <- d$F2
    d$yplot <- d$F1
    unit <- "Hz"
  }
  ggplot2::ggplot(d, ggplot2::aes(xplot, yplot, colour = vowel)) +
    ggplot2::geom_point(alpha = .78, size = 2.7) +
    ggplot2::scale_x_reverse() + ggplot2::scale_y_reverse() +
    .course_scale(ggplot2::scale_colour_viridis_d(end = .8),"nominal") +
    ggplot2::labs(x = paste0("F2 (", unit, ")"), y = paste0("F1 (", unit, ")"),
                  colour = "Vowel") + .course_ling_theme()
}
.course_plot_rt <- function(m) {
  if (!nrow(m)) stop("No retained trials")
  ggplot2::ggplot(m, ggplot2::aes(condition, rt_ms, group = participant_id)) +
    ggplot2::geom_line(data = m[duplicated(m$participant_id) |
      duplicated(m$participant_id, fromLast = TRUE), ], alpha = .4, colour = "grey45") +
    ggplot2::geom_point(colour = .ink, size = 2.6) +
    ggplot2::labs(x = "Condition", y = "Participant mean RT (ms)",
                  caption = "One point per participant x condition") + .course_ling_theme()
}
.course_plot_transition <- function(z) {
  z$col_text <- ifelse(z$proportion > .55, "white", "#132843")
  ggplot2::ggplot(z, ggplot2::aes(context, base, fill = proportion)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = n, colour = col_text)) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient(low = "#F0F5FD", high = "#17447B", limits = c(0, 1)) +
    ggplot2::labs(x = "Contextual category", y = "Base category", fill = "Row share",
                  caption = "Cell labels show token counts") + .course_ling_theme()
}
plot_agreement <- function(x) {
  z <- x$confusion
  if (!nrow(z)) stop("No aligned labels")
  z$col_text <- ifelse(z$n > max(z$n) * .55, "white", "#132843")
  ggplot2::ggplot(z, ggplot2::aes(label_b, label_a, fill = n)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = n, colour = col_text)) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient(low = "#F0F5FD", high = "#17447B") +
    ggplot2::labs(x = x$summary$rater_b, y = x$summary$rater_a, fill = "Units") + .course_ling_theme()
}
plot_prepost <- function(x) {
  z <- x$pairs
  if (!nrow(z)) stop("No complete pairs")
  points <- rbind(transform(z, score = z[["pre"]], time = "Pre"),
                  transform(z, score = z[["post"]], time = "Post"))
  points$time <- factor(points$time, c("Pre", "Post"))
  ggplot2::ggplot(points, ggplot2::aes(time, score)) +
    ggplot2::geom_line(ggplot2::aes(group = participant_id), colour = "#8597B1", alpha = .6) +
    ggplot2::geom_point(colour = .ink, size = 2) +
    ggplot2::stat_summary(ggplot2::aes(group = 1), fun = mean, geom = "line",
                          linewidth = 1.2, colour = .accent) +
    ggplot2::stat_summary(fun = mean, geom = "point", size = 3.5, colour = .accent) +
    ggplot2::facet_wrap(~group) +
    ggplot2::labs(x = NULL, y = "Score", caption = "Orange line shows paired group means") +
    .course_ling_theme()
}

# Limit the display only. Panels use a common order for shared categories.
plot_rank <- function(x, metric = "n", label = "token", limit = 15L) {
  .num(limit, 1, 100)
  .word(metric)
  .word(label)
  .cols(x, c(metric, label))
  if (!is.numeric(x[[metric]])) stop("Metric must be numeric")
  z <- data.frame(group = if ("group" %in% names(x)) as.character(x$group) else "All",
                  category = as.character(x[[label]]), value = x[[metric]])
  z <- z[is.finite(z$value), ]
  if (!nrow(z)) stop("No values to plot")
  z <- z[order(-abs(z$value), method = "radix"), ]
  z <- z[stats::ave(seq_len(nrow(z)), z$group, FUN = seq_along) <= limit, ]
  z$highlight <- ifelse(z$value < 0, .accent, .ink)
  z <- z[order(z$value), ]
  z$category <- factor(z$category, levels = unique(z$category))
  xlabel <- metric
  if (metric=="n") xlabel <- if(label=="ngram") "N-gram count" else "Count"
  if (metric=="rate" && "scale" %in% names(x) && length(unique(x$scale))==1L)
    xlabel <- paste("Occurrences per",format(x$scale[1],scientific=FALSE,trim=TRUE),"tokens")
  p <- ggplot2::ggplot(z, ggplot2::aes(value, category, fill = highlight)) +
    ggplot2::geom_col(width = .65) + .course_scale(ggplot2::scale_fill_identity(),"sign") +
    ggplot2::labs(x = xlabel, y = NULL) + .course_ling_theme()
  if (length(unique(z$group)) > 1L)
    p <- p + ggplot2::facet_wrap(~group, scales = "free_y")
  p
}

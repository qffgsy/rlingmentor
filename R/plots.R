# ggplot2 is optional until a plot or the workbench is requested.
if (isNamespace(environment())) utils::globalVariables(c(
  "group", "rate", "proportion", "pos", "xplot", "yplot", "vowel", "condition",
  "rt_ms", "participant_id", "context", "base", "n", "category", "value",
  "label_a", "label_b", "time", "score", "highlight", "col_text"))
.ink <- "#214E89"
.accent <- "#AC461F"
ling_theme <- function(base_size = 12, family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = family) +
    ggplot2::theme(legend.position = "bottom", plot.title.position = "plot",
                   panel.grid.minor = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(face = "bold"),
                   axis.text = ggplot2::element_text(colour = "#25364B"),
                   plot.title = ggplot2::element_text(face = "bold", size = base_size + 1))
}
plot_frequency <- function(f) {
  ggplot2::ggplot(f, ggplot2::aes(group, rate)) +
    ggplot2::geom_col(fill = .ink, width = .55) +
    ggplot2::labs(x = "Corpus group", y = paste("Occurrences per", f$scale[1], "tokens"),
                  title = paste("Target", f$target[1])) + ling_theme()
}
plot_pos <- function(p) {
  ggplot2::ggplot(p, ggplot2::aes(group, proportion, fill = pos)) +
    ggplot2::geom_col(width = .6) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"),
                                breaks = seq(0, 1, .25)) +
    ggplot2::scale_fill_viridis_d(option = "D", end = .9) +
    ggplot2::labs(x = "Corpus group", y = "Token proportion", fill = "POS") + ling_theme()
}
plot_vowels <- function(d, normalized = FALSE) {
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
    ggplot2::scale_colour_viridis_d(end = .8) +
    ggplot2::labs(x = paste0("F2 (", unit, ")"), y = paste0("F1 (", unit, ")"),
                  colour = "Vowel") + ling_theme()
}
plot_rt <- function(m) {
  if (!nrow(m)) stop("No retained trials")
  ggplot2::ggplot(m, ggplot2::aes(condition, rt_ms, group = participant_id)) +
    ggplot2::geom_line(data = m[duplicated(m$participant_id) |
      duplicated(m$participant_id, fromLast = TRUE), ], alpha = .4, colour = "grey45") +
    ggplot2::geom_point(colour = .ink, size = 2.6) +
    ggplot2::labs(x = "Condition", y = "Participant mean RT (ms)",
                  caption = "One point per participant x condition") + ling_theme()
}
plot_transition <- function(z) {
  z$col_text <- ifelse(z$proportion > .55, "white", "#132843")
  ggplot2::ggplot(z, ggplot2::aes(context, base, fill = proportion)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(ggplot2::aes(label = n, colour = col_text)) +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient(low = "#F0F5FD", high = "#17447B", limits = c(0, 1)) +
    ggplot2::labs(x = "Contextual category", y = "Base category", fill = "Row share",
                  caption = "Cell labels show token counts") + ling_theme()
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
    ggplot2::labs(x = x$summary$rater_b, y = x$summary$rater_a, fill = "Units") + ling_theme()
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
    ling_theme()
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
  p <- ggplot2::ggplot(z, ggplot2::aes(value, category, fill = highlight)) +
    ggplot2::geom_col(width = .65) + ggplot2::scale_fill_identity() +
    ggplot2::labs(x = metric, y = NULL) + ling_theme()
  if (length(unique(z$group)) > 1L)
    p <- p + ggplot2::facet_wrap(~group, scales = "free_y")
  p
}

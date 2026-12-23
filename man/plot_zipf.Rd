\name{plot_zipf}
\alias{plot_zipf}
\alias{plot_wordcloud}
\alias{plot_concordance}
\alias{plot_positions}
\alias{plot_document_distribution}
\alias{plot_period_trend}
\alias{plot_collocation_network}
\alias{plot_collocation_dots}
\alias{plot_pos_dots}
\title{Visualise pre-tokenised corpora}
\description{Compare rank, coverage, positions, co-occurrence or periods.}
\usage{
plot_zipf(d, by_group = TRUE, min_n = 1L)
plot_wordcloud(d, limit = 35L, min_n = 1L, seed = 42L)
plot_concordance(d, target = "\\u4e4b", window = 3L, limit = 12L)
plot_positions(d, target = "\\u4e4b", relative = TRUE)
plot_document_distribution(d, target = "\\u4e4b", scale = 10000, level = 0.95)
plot_period_trend(d, step = 1L, scale = 10000, level = 0.95, reps = 1000L, seed = 42L)
plot_collocation_network(d, target = "\\u4e4b", window = 2L, min_n = 1L, limit = 12L, seed = 42L)
plot_collocation_dots(d, target = "\\u4e4b", window = 2L, min_n = 1L, limit = 15L)
plot_pos_dots(d)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{by_group}{Rank within each group if TRUE.}
  \item{min_n}{Minimum count. For keywords use the sum in both groups.}
  \item{limit}{Display limit for types, rows or nodes. For document_features it limits feature columns.}
  \item{seed}{Integer seed for deterministic sampling or layout. The global random state is restored.}
  \item{target}{Target word, comparison group or NULL for a graph of the most frequent terms.}
  \item{window}{Number of tokens per side, or fixed document window length for MATTR.}
  \item{relative}{Use within-document proportions or positions, rather than raw counts or indices.}
  \item{scale}{Positive frequency multiplier.}
  \item{level}{Confidence level between 0.5 and 0.999.}
  \item{step}{Expected spacing between adjacent integer periods. Gaps split line and ribbon.}
  \item{reps}{Number of within-period bootstrap samples (100 to 20000).}
}
\details{Use tokens or corpus as a template. POS plots require pos. Zipf plots use minimum competition ranks. A network counts unordered same-sentence token position pairs, excluding self-links. A focus includes links among selected neighbours. Positions are token midpoints divided by document length when relative. Cloud sizes increase with square-root count. Period data use unique doc_id and integer period, hits, total. Each period needs independent documents. The band is a pointwise percentile interval after resampling document rates. Singletons receive no interval. The register plot uses equal-document t intervals.}
\value{A ggplot object. Use run_task with the task ID to obtain the numerical source tables.}
\examples{
z <- run_task("network")
head(z$table)
if (requireNamespace("ggplot2", quietly=TRUE)) {
  p <- run_task("network", with_plot=TRUE)$plot
  invisible(ggplot2::ggplot_build(p))
}
}

\name{plot_rank}
\alias{ling_theme}
\alias{plot_rank}
\alias{plot_frequency}
\alias{plot_pos}
\alias{plot_vowels}
\alias{plot_rt}
\alias{plot_transition}
\alias{plot_agreement}
\alias{plot_prepost}
\alias{plot_keyword_effects}
\alias{classic_figures}
\title{Visualise linguistics results}
\description{Draw ranked values, rates, POS shares, transitions, confusion counts, paired scores, vowel spaces and participant means.}
\usage{
ling_theme(base_size = 11, family = "sans", style = "classic")
plot_rank(x, metric = "n", label = "token", limit = 15L)
plot_frequency(f, style = "classic")
plot_pos(p, style = "classic")
plot_vowels(d, normalized = FALSE, style = "classic")
plot_rt(m, style = "classic")
plot_transition(z, style = "classic", fill_by = "proportion")
plot_agreement(x)
plot_prepost(x)
plot_keyword_effects(x, limit = 15L)
classic_figures(d = ling_example("tokens"), a = ling_example("annotation_v1"), v = ling_example("vowels"),
    r = ling_example("trials"), target = "之", style = "classic")
}
\arguments{
  \item{base_size}{Theme text size in points.}
  \item{family}{Installed font family. NULL keeps the plot defaults on export.}
  \item{style}{Use classic for 1.0.0 or course for the 1.1.0 design.}
  \item{x}{A table or analysis object to plot, or the x-column name for a prediction grid.}
  \item{metric}{Numeric result column for bar lengths.}
  \item{label}{Category column.}
  \item{limit}{Display limit for types, rows or nodes. For document_features it limits feature columns.}
  \item{f}{Output of target_frequency.}
  \item{p}{Output of pos_distribution.}
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{normalized}{Standardize by speaker.}
  \item{m}{Participant-condition means from rt_summary.}
  \item{z}{Output of transition_table.}
  \item{fill_by}{Use proportion for within-row share or n for counts.}
  \item{a}{Token-level annotation table, including base and contextual part of speech.}
  \item{v}{Speaker-level source table of vowel tokens (speaker_id, vowel, F1 and F2).}
  \item{r}{Trial-level table with response times and correctness.}
  \item{target}{Target word, comparison group or NULL for a graph of the most frequent terms.}
}
\details{Requires ggplot2. Use the full returned list for the pre-post and agreement plots. The horizontal vowel axis represents F2, the vertical axis F1, both reversed. Transition shading represents row proportions and labels are raw counts. Use classic_figures() to reproduce the original six plots with the original five-row annotation table. The style argument also applies in run_task for freq, pos, reverse, vowel, rt and matrix. Keyword charts use a common symmetric scale.}
\value{A ggplot, a list of six ggplots for classic_figures, or a theme for ling_theme.}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  x <- prepost_analysis(ling_example("prepost"))
  plot_prepost(x)
}
}

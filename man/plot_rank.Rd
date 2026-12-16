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
\title{Visualise linguistics results}
\description{Draw ranked values, rates, POS shares, transitions, confusion counts, paired scores, vowel spaces and participant means.}
\usage{
ling_theme(base_size = 12, family = "sans")
plot_rank(x, metric = "n", label = "token", limit = 15L)
plot_frequency(f)
plot_pos(p)
plot_vowels(d, normalized = FALSE)
plot_rt(m)
plot_transition(z)
plot_agreement(x)
plot_prepost(x)
}
\arguments{
  \item{base_size}{Theme text size in points.}
  \item{family}{Font family available to the graphics device.}
  \item{x}{A result table, or the full list returned by annotation_agreement or prepost_analysis.}
  \item{metric}{Numeric result column for bar lengths.}
  \item{label}{Category column.}
  \item{limit}{Maximum displayed rows per group, chosen by absolute value.}
  \item{f}{Output of target_frequency.}
  \item{p}{Output of pos_distribution.}
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{normalized}{Standardize by speaker.}
  \item{m}{Participant-condition means from rt_summary.}
  \item{z}{Output of transition_table.}
}
\details{Requires ggplot2. Use the full returned list for the pre-post and agreement plots. The horizontal vowel axis represents F2, the vertical axis F1, both reversed. Transition shading represents row proportions and labels are raw counts.}
\value{A ggplot object, or a theme from ling_theme.}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  x <- prepost_analysis(ling_example("prepost"))
  plot_prepost(x)
}
}

\name{plot_f0}
\alias{plot_f0}
\alias{plot_duration}
\alias{plot_vowel_summary}
\alias{plot_rt_distribution}
\alias{plot_accuracy}
\title{Phonetic measurements and reaction-time graphics}
\description{Display voice trajectories, durations and trial summaries.}
\usage{
plot_f0(d, unit = "Hz", reference = 100, view = "speaker", level = 0.95)
plot_duration(d, level = 0.95)
plot_vowel_summary(d, normalized = FALSE, level = 0.95)
plot_rt_distribution(d, lower = 200, upper = 2000, log_axis = FALSE, bins = 16L)
plot_accuracy(d, level = 0.95)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{unit}{Hz or semitones relative to the specified reference.}
  \item{reference}{Reference corpus, base frequency in Hz, or a description of the reference level of a model.}
  \item{view}{Which display to draw. Allowed values are listed in Details.}
  \item{level}{Confidence level between 0.5 and 0.999.}
  \item{normalized}{Standardize by speaker.}
  \item{lower}{Inclusive minimum latency in milliseconds.}
  \item{upper}{Inclusive maximum latency in milliseconds.}
  \item{log_axis}{Use logarithmic reaction-time bins and axis.}
  \item{bins}{Histogram bin count, from 4 to 100.}
}
\details{F0 input: speaker_id, item_id, condition, time_norm on [0,1] and F0 in Hz. Zero and missing F0 are unvoiced. Use a common sampling grid. view is items, speaker or mean. Semitones are 12 times log2(F0/reference). Durations use one positive duration_ms per speaker, item and condition. Means weight speakers equally. Vowel crosses are two marginal t intervals. The RT distribution retains correct in-range trials. Accuracy is computed before exclusions and weights participants equally. A t interval is descriptive and assumes independent units.}
\value{A ggplot object. Use run_task with the task ID to obtain the numerical source tables.}
\examples{
z <- run_task("f0")
head(z$table)
if (requireNamespace("ggplot2", quietly=TRUE)) {
  p <- run_task("f0", with_plot=TRUE)$plot
  invisible(ggplot2::ggplot_build(p))
}
}

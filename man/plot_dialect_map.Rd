\name{plot_dialect_map}
\alias{plot_variants}
\alias{plot_likert}
\alias{plot_dialect_map}
\title{Variants, ordered responses and aggregate regional data}
\description{Plot binomial rates, ordered response profiles and regional summaries.}
\usage{
plot_variants(d, level = 0.95)
plot_likert(d, points = 5L, mode = "diverging")
plot_dialect_map(d, min_speakers = 5L, labels = TRUE, basemap = NULL, source = NULL)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{level}{Confidence level between 0.5 and 0.999.}
  \item{points}{Number of ordered response categories from 3 to 9.}
  \item{mode}{Use diverging for centred bars or stacked for standard proportions.}
  \item{min_speakers}{Suppress regions with fewer speakers. Threshold must be at least five.}
  \item{labels}{Show text labels. Dense plots may omit some labels to avoid overlaps.}
  \item{basemap}{Optional sf object with a known CRS. Provide source when using this argument.}
  \item{source}{A short credit line for a licensed regional basemap.}
}
\details{Use variants with group, hits, total for Wilson intervals assuming independent opportunities. For Likert data use respondent_id, item, response numbered 1 through points. Missing observations are separate from valid denominators. Regions must be pre-aggregated: region, lon, lat, speakers, hits, total. Only WGS84 region centres, never individual addresses. Assess disclosure risk independently. No interpolation. Without a basemap, display an equal-degree grid corrected at mid-latitude.}
\value{A ggplot object. Use run_task with the task ID to obtain the numerical source tables.}
\examples{
z <- run_task("map")
head(z$table)
if (requireNamespace("ggplot2", quietly=TRUE)) {
  p <- run_task("map", with_plot=TRUE)$plot
  invisible(ggplot2::ggplot_build(p))
}
}

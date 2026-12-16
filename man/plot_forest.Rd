\name{plot_forest}
\alias{plot_forest}
\alias{plot_predictions}
\alias{plot_diagnostics}
\alias{model_intervals}
\alias{prediction_intervals}
\title{Model effects, mean predictions and diagnostics}
\description{Use estimates and confidence limits or obtain them from supported model fits.}
\usage{
plot_forest(d, ratio = NULL)
plot_predictions(d, continuous = TRUE)
plot_diagnostics(d, response = "score", predictor = "practice", group = "course", view = "residuals")
model_intervals(model, reference, level = 0.95, exponentiate = FALSE)
prediction_intervals(model, newdata, x, group = NULL, level = 0.95)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{ratio}{TRUE for a positive ratio, FALSE for a difference, NULL to infer from null or default to zero.}
  \item{continuous}{Use a numeric line and confidence band rather than categorical point ranges.}
  \item{response}{Numeric response column name.}
  \item{predictor}{Numeric predictor column name.}
  \item{group}{Group label filter, optional factor column for the diagnostic fit or column grouping predictions.}
  \item{view}{Which display to draw. Allowed values are listed in Details.}
  \item{model}{Full-rank univariate lm or glm fitted to independent data.}
  \item{reference}{Reference corpus, base frequency in Hz, or a description of the reference level of a model.}
  \item{level}{Confidence level between 0.5 and 0.999.}
  \item{exponentiate}{Exponentiate estimates and limits for a log or logit link.}
  \item{newdata}{Data frame of predictor values for fitted means.}
  \item{x}{A table or analysis object to plot, or the x-column name for a prediction grid.}
}
\details{Required columns: estimate, lower, upper, level, scale and either term and reference or group and x. Forest plots display null 0 for differences or 1 for ratios. Model utilities use Wald intervals for binomial and Poisson GLMs, residual t critical values otherwise. Fitted mean intervals use link-scale uncertainty and inverse transformation. These are not individual prediction intervals. The diagnostics fit y on x with optional group interaction; view is residuals, qq or leverage. Repeated observations require a design-appropriate model. Other models may supply precomputed intervals.}
\value{A ggplot from plot functions or a data frame from the model helpers.}
\examples{
fit <- lm(mpg ~ wt, mtcars)
model_intervals(fit, "zero weight")
prediction_intervals(fit, data.frame(wt=c(2,3)), "wt")
}

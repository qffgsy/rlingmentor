\name{annotation_agreement}
\alias{annotation_agreement}
\alias{nominal_alpha}
\title{Assess agreement on nominal labels}
\description{Compute paired Cohen kappa and multi-rater nominal Krippendorff alpha.}
\usage{
annotation_agreement(d, raters = NULL)
nominal_alpha(d)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{raters}{Two different rater identifiers, in row and column order. NULL requires exactly two raters.}
}
\details{Provide unit_id, rater and label. Duplicate rater-unit keys are invalid. A missing label is not a disagreement. Cohen kappa is (observed-expected)/(1-expected) on complete aligned pairs. Nominal alpha uses all units with at least two labels, weighting ordered within-unit pairs by 1/(m-1) for m labels. Chance disagreement samples without replacement from all eligible labels. Undefined coefficients are NA.}
\value{A list of summary, confusion, disagreements, missing and pairs tables, or a single alpha table.}
\examples{
x <- ling_example("ratings")
annotation_agreement(x, c("Lin","Wu"))$summary
nominal_alpha(x)
}

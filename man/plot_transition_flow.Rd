\name{plot_transition_flow}
\alias{plot_transition_flow}
\alias{plot_transition_matrix}
\alias{plot_dependency_tree}
\alias{plot_dependency_distribution}
\title{Annotation flows and dependency structure}
\description{Draw a transition matrix, alluvial flows, a basic dependency tree or a dependency summary.}
\usage{
plot_transition_flow(d, min_confidence = NULL)
plot_transition_matrix(d, fill_by = "proportion", style = "classic")
plot_dependency_tree(d, sentence = 1L)
plot_dependency_distribution(d, view = "relation")
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{min_confidence}{Optional minimum numeric confidence in [0,1]. Unknown scores then fail the filter.}
  \item{fill_by}{Use proportion for within-row share or n for counts.}
  \item{style}{Use classic for 1.0.0 or course for the 1.1.0 design.}
  \item{sentence}{One-based sentence number, in order of first occurrence.}
  \item{view}{Which display to draw. Allowed values are listed in Details.}
}
\details{One label per token. Matrix colours show counts or row shares. The flow threshold omits rows without known confidence. Use the syntax template with consecutive token_id within doc_id and sent_id, token, head_id, relation. Use zero for the unique root. No cycles, multiword IDs or null nodes. view is relation, length or direction. Length is absolute position difference, excluding roots.}
\value{A ggplot object. Use run_task with the task ID to obtain the numerical source tables.}
\examples{
z <- run_task("tree")
head(z$table)
if (requireNamespace("ggplot2", quietly=TRUE)) {
  p <- run_task("tree", with_plot=TRUE)$plot
  invisible(ggplot2::ggplot_build(p))
}
}

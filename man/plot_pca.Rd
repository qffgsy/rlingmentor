\name{plot_pca}
\alias{document_features}
\alias{plot_pca}
\alias{plot_correspondence}
\alias{plot_clusters}
\title{Document features, ordination and hierarchical clustering}
\description{Build a document-feature table, compare PCA and correspondence axes or cut an agglomerative tree.}
\usage{
document_features(d, field = "pos", limit = 100L)
plot_pca(d, relative = TRUE, standardize = TRUE, view = "scores", labels = TRUE)
plot_correspondence(d, view = "both", labels = TRUE)
plot_clusters(d, k = 3L, method = "ward.D2", relative = TRUE, standardize = TRUE, view = "tree")
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{field}{Annotation column to align or feature column to count.}
  \item{limit}{Display limit for types, rows or nodes. For document_features it limits feature columns.}
  \item{relative}{Use within-document proportions or positions, rather than raw counts or indices.}
  \item{standardize}{Scale each retained feature to unit standard deviation.}
  \item{view}{Which display to draw. Allowed values are listed in Details.}
  \item{labels}{Show text labels. Dense plots may omit some labels to avoid overlaps.}
  \item{k}{Number of clusters.}
  \item{method}{One of ward.D2, complete, average, or single.}
}
\details{Input has unique doc_id, optional group and non-negative numeric features. PCA view: scores, loadings, scree. Use optional row proportions followed by optional column z-scores. PCA centres columns. Constant features are reported and omitted. Correspondence analysis uses non-negative integer counts, removes zero columns and computes principal coordinates on both sides via SVD of standardised independence residuals. Do not read cross-set distances. CA view: both, documents, features, scree. Clustering uses Euclidean distances and a selected linkage, with tree or heatmap view. All three methods are deterministic given the row order.}
\value{A data frame from document_features or ggplots from the plotting functions.}
\examples{
z <- run_task("pca")
head(z$table)
if (requireNamespace("ggplot2", quietly=TRUE)) {
  p <- run_task("pca", with_plot=TRUE)$plot
  invisible(ggplot2::ggplot_build(p))
}
}

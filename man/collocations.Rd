\name{collocations}
\alias{collocations}
\alias{kwic_table}
\alias{ngram_rank}
\alias{keywords}
\alias{document_keyness}
\title{Inspect context, sequences and keyness}
\description{Find exact matches with context, adjacent sequences, directional neighbours or contrasting group vocabulary.}
\usage{
collocations(d, target, window = 2L, direction = c("both", "left", "right"), min_n = 1L,
    sort_by = c("logDice", "MI", "n"))
kwic_table(d, target, window = 3L)
ngram_rank(d, n = 2L, min_n = 1L)
keywords(d, target, reference, min_n = 1L, smooth = 1, test = c("G2", "fisher"), adjust = "BH")
document_keyness(d, target, reference, min_n = 1L, permutations = 999L, seed = 42L, scale = 10000,
    adjust = "BH")
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{target}{Target word, comparison group or NULL for a graph of the most frequent terms.}
  \item{window}{Number of tokens per side, or fixed document window length for MATTR.}
  \item{direction}{Inspect preceding, following, or both sets of neighbours.}
  \item{min_n}{Minimum count. For keywords use the sum in both groups.}
  \item{sort_by}{Association score or observed pair count.}
  \item{n}{Number of consecutive tokens, from two to six.}
  \item{reference}{Reference corpus, base frequency in Hz, or a description of the reference level of a model.}
  \item{smooth}{Positive weight for the pooled-rate prior in log ratios only.}
  \item{test}{Use a likelihood-ratio approximation or a two-sided Fisher exact test.}
  \item{adjust}{Method for stats::p.adjust, applied to all types before filtering.}
  \item{permutations}{Enumerate all document allocations if their count is at most this value, else sample this many.}
  \item{seed}{Integer seed for deterministic sampling or layout. The global random state is restored.}
  \item{scale}{Positive frequency multiplier.}
}
\details{Windows count observed tokens in token_id order within sentence and document. A slot is an ordered position pair at an allowed nonzero offset. For M slots and node and context margins X and Y, expected count is XY/M, MI is log2(observed/expected) and logDice is 14+log2(2*observed/(X+Y)). A different occurrence of the node can be its own collocate. N-grams may overlap. Keywords compare term versus all other counts in a two-by-two table. The signed G-squared statistic uses all four cells, zero cells contribute zero. The sign indicates target enrichment. With pooled proportion q and prior weight s the log ratio compares (count+s*q)/(N+s) on a base-two scale. Small expected cells are flagged. Token-level p-values ignore document clustering; use them for screening only. The document-level alternative averages scaled per-document rates with equal weights. It uses a two-sided permutation test of the absolute mean difference for independent, exchangeable documents, preserving group sizes. The Monte Carlo method adds one to both numerator and denominator. At least two documents per group are required.}
\value{A data frame. Empty matches retain their column names. The keyword table includes raw counts, group sizes, proportions, document counts, direction, p and adjusted p.}
\examples{
d <- ling_example()
kwic_table(d, d$token[3], 1)
collocations(d, d$token[3])
head(ngram_rank(d))
head(keywords(d, "A", "B", test = "fisher"))
}

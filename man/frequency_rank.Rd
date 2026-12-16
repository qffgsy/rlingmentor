\name{frequency_rank}
\alias{frequency_rank}
\alias{target_frequency}
\alias{pos_distribution}
\alias{document_rates}
\alias{document_dispersion}
\alias{lexical_diversity}
\title{Count types, frequencies and document variation}
\description{Measure target frequencies, type ranks, POS shares, dispersion and moving-average type-token ratios.}
\usage{
frequency_rank(d, by_group = TRUE, min_n = 1L, top = Inf, scale = 10000, exclude = character())
target_frequency(d, target, scale = 10000)
pos_distribution(d)
document_rates(d, target, scale = 10000)
document_dispersion(d, target)
lexical_diversity(d, window = 50L)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{by_group}{Rank within each group if TRUE.}
  \item{min_n}{Minimum count. For keywords use the sum in both groups.}
  \item{top}{Highest rank to show, retaining ties.}
  \item{scale}{Positive frequency multiplier.}
  \item{exclude}{Exact forms to omit from ranking only.}
  \item{target}{Target word, comparison group or NULL for a graph of the most frequent terms.}
  \item{window}{Number of tokens per side, or fixed document window length for MATTR.}
}
\details{See \code{\link{ling_example}} for token fields. POS requires pos. Ranking uses full denominators even after exclusion. Document coverage counts documents with a hit. DP is half the sum of absolute differences between hit shares and document size shares, undefined for zero hits. MATTR averages type-token ratios of equal-length overlapping windows, within documents in first-seen sentence order and numeric token order. Short documents have zero windows and missing MATTR.}
\value{A data frame of counts and rates, POS proportions, a dispersion summary or one row per document.}
\examples{
d <- ling_example()
frequency_rank(d, top = 1)
document_dispersion(d, d$token[3])
lexical_diversity(d, 5)
}

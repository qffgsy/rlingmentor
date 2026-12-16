\name{ling_example}
\alias{ling_example}
\alias{read_ling_csv}
\alias{require_cols}
\alias{check_tokens}
\alias{as_token_table}
\title{Import and validate linguistics data}
\description{Load small synthetic datasets, validate pre-tokenised text or split a whitespace-delimited sentence column.}
\usage{
ling_example(name = "tokens")
read_ling_csv(path)
require_cols(d, cols)
check_tokens(d)
as_token_table(d, text = "text")
}
\arguments{
  \item{name}{Example stem. Choices include annotation, annotation_v1, corpus, durations, estimates, features, likert, periods, pitch, predictions, prepost, ratings, regions, regression, sentences, syntax, tokens, trials, variants, vowels .}
  \item{path}{Local UTF-8 CSV file. Blank fields denote missing values. Literal NA is a string.}
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{cols}{Required column names.}
  \item{text}{Column containing whitespace-delimited tokens, or a string to inspect for font coverage.}
}
\details{Token tables use doc_id, sent_id, positive integer token_id, token and group. The position key is unique. A document belongs to one group. Conversion expects one row per sentence with doc_id, sent_id, group and text. This does not perform linguistic segmentation. Numeric measurement columns must be finite when observed. The bundled interval and region examples expose signed estimates, bounds and coordinates as numbers. CSV imports preserve unrecognised columns as text until the relevant task validates them.}
\value{A data frame. Validators return their input invisibly or signal an error.}
\examples{
d <- ling_example()
check_tokens(d)
head(as_token_table(ling_example("sentences")))
}

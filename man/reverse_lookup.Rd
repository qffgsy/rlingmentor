\name{reverse_lookup}
\alias{reverse_lookup}
\alias{transition_table}
\alias{align_annotations}
\title{Review contextual uses of annotated forms}
\description{Filter human annotations, compute transition proportions or align two tables by token key.}
\usage{
reverse_lookup(a, base = NULL, context = NULL, construction = NULL, token = NULL, group = NULL,
    min_confidence = NULL, window = NULL)
transition_table(a)
align_annotations(a, b, field = "pos_context")
}
\arguments{
  \item{a}{Token-level annotation table, including base and contextual part of speech.}
  \item{base}{Allowed base categories.}
  \item{context}{Allowed contextual categories.}
  \item{construction}{Allowed construction codes.}
  \item{token}{Exact forms.}
  \item{group}{Group label filter, optional factor column for the diagnostic fit or column grouping predictions.}
  \item{min_confidence}{Optional minimum numeric confidence in [0,1]. Unknown scores then fail the filter.}
  \item{window}{Number of tokens per side, or fixed document window length for MATTR.}
  \item{b}{Second independently annotated token table.}
  \item{field}{Annotation column to align or feature column to count.}
}
\details{Supply the token columns in ling_example plus pos_base and pos_context. Reverse lookup also needs construction and evidence. NULL disables a filter. Different filters intersect, multiple values within one filter form a union. Non-NULL window adds sentence context from the full table. Rows in the transition table condition on base category. Alignment rejects conflicting token forms and preserves one-sided omissions.}
\value{Matched annotations, a long transition table or a long rating table suitable for annotation_agreement.}
\examples{
a <- ling_example("annotation")
reverse_lookup(a, "NOUN", "VERB", window = 2)
transition_table(a)
}

\name{prepost_analysis}
\alias{prepost_analysis}
\alias{rt_summary}
\alias{check_vowels}
\alias{normalize_vowels}
\title{Summarise paired outcomes, response times and vowel measurements}
\description{Review complete pairs, retained trials or speaker-normalized formants.}
\usage{
prepost_analysis(d, conf_level = 0.95)
rt_summary(d, lower = 200, upper = 2000)
check_vowels(d)
normalize_vowels(d)
}
\arguments{
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{conf_level}{Confidence level strictly between zero and one.}
  \item{lower}{Inclusive minimum latency in milliseconds.}
  \item{upper}{Inclusive maximum latency in milliseconds.}
}
\details{Scores use participant_id, optional group and either pre/post columns or time (pre or post) and score. Missing partners are listed. Change is post minus pre. Within groups, a paired t interval and test assume independent participants and approximately normal differences. dz divides mean change by its sample standard deviation. The two-sided exact sign test excludes ties. For exactly two independent groups a Welch comparison uses group 1 minus group 2 mean change. No causal interpretation is implied. Reaction time data use participant_id, item_id, condition, rt_ms and correct (0 or 1). Vowels use speaker_id, vowel, F1 and F2 in Hz. Check speaker coverage before z-scoring.}
\value{Score summaries, pairs, exclusions and contrast as a list. RT returns audit, filtered and by_participant tables. Vowel functions validate or append F1z and F2z.}
\examples{
prepost_analysis(ling_example("prepost"))$contrast
rt_summary(ling_example("trials"))$audit
head(normalize_vowels(ling_example("vowels")))
}

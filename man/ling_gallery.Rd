\name{ling_gallery}
\alias{ling_gallery}
\alias{ling_brief}
\alias{ling_visual_check}
\title{Plan a visual argument, recreate gallery studies and triage review risks}
\description{Use a local cue sheet to plan a language analysis, inspect the gallery
or compare a ggplot with ten scientific and editorial review prompts.}
\usage{
ling_brief(request, task = NULL, theme = NULL, purpose = NULL, mode = NULL)
ling_gallery(theme = NULL, id = NULL, render = FALSE, variant = "styled",
             purpose = NULL)
ling_visual_check(plot, width = 180, height = 120, purpose = NULL,
                  question = NULL, sample_text = NULL)
}
\arguments{
\item{request}{A brief written in Chinese or using supported terminology. Plain text only.}
\item{task}{Optional task identifier from \code{ling_tasks()}.}
\item{theme}{Optional design key or name, see \code{ling_style}.}
\item{purpose}{Optional scientific, presentation or artistic emphasis.}
\item{mode}{Optional explicit Chinese mode name.
\ifelse{latex}{Use the mode key returned by ling_brief. Options correspond to direct delivery,
guided work (the default), teaching, debugging, research design or visual design.}{
The available names are 直接完成, 亦帮亦学, 系统教学, 代码诊断, 科研设计 and 数据美学.
Default when no cue matches is 亦帮亦学.}}
\item{id}{One gallery number, 1 to 24. Character identifiers like 09 are supported.}
\item{render}{Return a plot rather than the catalogue. Requires a single id and ggplot2.
The styled multi-panel example 4 also needs patchwork.}
\item{variant}{\code{styled} for the design or \code{plain} for a reference chart.}
\item{plot}{A ggplot or patchwork to inspect.}
\item{width,height}{Intended whole-figure size in millimetres, 30 to 600.}
\item{question}{Optional statement of the intended comparison.}
\item{sample_text}{Optional glyph probe. Uses systemfonts if installed.}
}
\details{The deterministic planner uses local words and task names. It does not call
a language model, infer statistical validity, execute input text or analyse files.
An unknown research question yields a missing task. For user data confirm every field,
observation unit and comparison before running any suggested method.
The gallery executes only the bundled numbered recipes on synthetic teaching data.
Read the source field with \code{readLines} to inspect each function before adapting it.
The diagnostic checks layer counts, position missingness, nominal text contrast,
labels, text size, panel count, channel types and other cues. Thresholds such as 4.5
for text contrast are review heuristics. Layer counts may include geometry vertices.
It does not inspect pixels, overlays, actual device output or scientific methods.
Status review means pending human inspection. For a composition panel-level checks
use the whole-figure dimensions. Recheck each panel at its true allocation.}
\value{A plan list, gallery data frame with source and CSV paths, editable plot,
or a diagnostic data frame with one row per dimension and panel.}
\seealso{\code{\link{ling_style}}, \code{\link{ling_tasks}}, \code{\link{check_figure_font}}}
\examples{
ling_brief("Song Dynasty network")[c("mode","task","theme")]
ling_gallery("song")[, c("id","kind","dataset")]
if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ling_gallery(id = 9, render = TRUE)
  ling_visual_check(p, question = "Which classes change?")
}
}

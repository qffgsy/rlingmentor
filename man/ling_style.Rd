\name{ling_style}
\alias{ling_style}
\alias{ling_palette}
\alias{ling_theme}
\title{Editable visual designs for linguistics graphics}
\description{Use one of twelve design systems, or preserve the original 1.0 and 1.1 themes.
A theme controls typography and the plotting surface. Styling an existing graph can also
adjust the mark hierarchy without changing observations, positions, transformations or facet groups.}
\usage{
ling_theme(base_size = 11, family = "sans", style = "classic",
           theme = NULL, purpose = "scientific", accent = NULL,
           background = NULL, foreground = NULL, legend = NULL)
ling_palette(theme = "academic", n = 6L, type = "qualitative",
             accent = NULL, background = NULL, reverse = FALSE)
ling_style(plot, theme = "academic", purpose = "scientific", base_size = NULL,
           family = NULL, accent = NULL, background = NULL, foreground = NULL,
           palette = NULL, legend = NULL, marks = TRUE)
}
\arguments{
\item{plot}{One ggplot. Style each panel before composition.}
\item{theme}{A key, full English name or Chinese label. The keys are
\code{academic}, \code{journal}, \code{editorial}, \code{ink}, \code{song},
\code{japanese}, \code{nordic}, \code{ocean}, \code{botanical}, \code{midnight},
\code{geometry} and \code{rhythm}. When omitted in \code{ling_theme}, use \code{style}.}
\item{style}{Original identifiers \code{classic} and \code{course}, or a new theme key.
Do not supply this and \code{theme} together.}
\item{purpose}{One of \code{scientific}, \code{presentation}, \code{artistic}.
Presentation increases text and line weights. Artistic adjusts the title, margins and grid.}
\item{base_size}{Text size in points, 4 to 72 for new designs. When omitted,
a theme and purpose specific size is used. The two old defaults are 11 and 12.}
\item{family}{Font available to the output device. By default new themes choose
a body and heading family, with optional local CJK detection for Ink Wash and Song Dynasty.}
\item{accent,background,foreground}{Single opaque R colours for emphasis, paper and text.
The accent replaces the second palette entry. Defaults depend on the theme.}
\item{legend}{Optional legend position, top, right, bottom, left or none.}
\item{n}{Number of colours, 1 to 12 for categories, up to 256 for ramps.}
\item{type}{One of qualitative, sequential and diverging. Use a meaningful midpoint on diverging scales.}
\item{reverse}{Reverse the colour vector.}
\item{palette}{Optional 2 to 30 colour vector replacing the theme colours.}
\item{marks}{Set FALSE for surface changes only, preserving all layer parameters.}
}
\details{
Use \code{ling_theme(style="classic")} for the legacy layout. Add a new theme with
\code{p + ling_theme(theme="ink")}. Use \code{ling_style} to additionally style
ordinary points, bars and lines, and the target versus neighbours of a task network.
Package-defined category and sign palettes follow the new design. Continuous gradients,
ordered response legends and user-defined scales are preserved. If a new palette is too
short for all categories, the original scale is retained. User-defined markers, shapes and semantic colours should be
inspected in the rendered output. Edit explicit scales with native ggplot2 functions.
The qualitative palette beyond six adds lighter variants. Use additional shape,
text or facets for crowded or hard-to-distinguish categories.
}
\value{A ggplot2 theme, an unnamed character vector of colours or a new editable ggplot.
No global theme, source plot or random state is changed by the theme constructor.}
\seealso{\code{\link{ling_gallery}}, \code{\link{ling_visual_check}}, \code{\link{ling_compose}}}
\examples{
ling_palette("song", 4)
ling_palette("ocean", 5, "sequential")
if (requireNamespace("ggplot2", quietly = TRUE)) {
  x <- run_task("network", target = "\\u4e66", with_plot = TRUE)
  ling_style(x$plot, "song", "presentation")
  q <- ling_style(x$plot, "ink", "artistic", base_size = 13,
                  accent = "#A64036", background = "#F6F3EB")
  q + ggplot2::labs(title = "Within-sentence co-occurrence")
  x$plot + ling_theme(theme = "academic")
}
}

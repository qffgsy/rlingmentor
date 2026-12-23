\name{ling_compose}
\alias{ling_compose}
\alias{ling_annotate}
\alias{ling_export}
\title{Annotate, compose and export editable panels}
\description{Place text in data coordinates, arrange labelled ggplots and write one
or more physical-size outputs. Composition alone needs patchwork.}
\usage{
ling_annotate(plot, label, x, y, kind = "text", colour = NULL, size = 3.6,
              hjust = .5, vjust = .5, family = NULL, fontface = "plain")
ling_compose(..., layout = NULL, tags = TRUE, widths = NULL, heights = NULL,
             title = NULL, caption = NULL, guides = "keep")
ling_export(plot, file, formats = NULL, width = 180, height = 120, dpi = 300,
            family = NULL, overwrite = FALSE)
}
\arguments{
\item{plot}{Editable ggplot. A composition can also be exported.}
\item{label}{One or more literal labels. No code is evaluated.}
\item{x,y}{A common position or one position per label on the original axes.}
\item{kind}{\code{text} or \code{label} with a solid background.}
\item{colour}{Opaque text colour, defaulting to the accent.}
\item{size}{Annotation size in millimetres.}
\item{hjust,vjust}{Horizontal and vertical justification, each from -3 to 4.}
\item{family}{Optional font family for the annotation or the exported text theme.}
\item{fontface}{plain, bold, italic or bold.italic.}
\item{...}{Two to 26 ggplots in letter order, or a single list of them.}
\item{layout}{Rectangular text with one line per row. Repeated letters occupy rectangles.
Start at A, use \code{#} for empty cells. NULL arranges panels side by side.}
\item{tags}{Label panels with capital letters.}
\item{widths,heights}{Optional positive relative weights for every column or row.}
\item{title,caption}{Optional shared text. Avoid repeated long text inside narrow panels.}
\item{guides}{keep, auto or collect. Collect only comparable scales.}
\item{file}{Destination path including the extension, or a stem if specifying formats.}
\item{formats}{One or more distinct extensions, png, pdf, svg, tif or tiff.
When NULL infer a single format from file. SVG needs svglite. PDF uses Cairo.}
\item{width,height}{Millimetres, 30 to 600.}
\item{dpi}{Integer raster resolution, 72 to 1200. The raster limit is 60 megapixels.}
\item{overwrite}{Replace existing files only if explicitly set.}
}
\details{The composition uses the live panels. Use patchwork indexing to replace a
panel or \code{+} for the last panel. A label outside the data can expand the axes.
Faceting can repeat an annotation on each panel. For a single facet add a ggplot2
text layer with the relevant facet columns. Output files are staged together in their
destination directory. A failed rendering leaves existing files untouched.
Check device-specific glyph substitution and inspect the actual output size.}
\value{A new ggplot, an editable patchwork or, invisibly, a named vector of written paths.}
\seealso{\code{\link{export_figure}}, \code{\link{ling_style}}}
\examples{
if (requireNamespace("ggplot2", quietly = TRUE)) {
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = c(5, 1, 3)), ggplot2::aes(x, y)) +
    ggplot2::geom_point()
  q <- ling_annotate(ling_style(p, "nordic"), "min", 2, 1.4)
  if (requireNamespace("patchwork", quietly = TRUE))
    ling_compose(q, p, p, layout = "AAB\nAAC", tags = TRUE)
  if (capabilities("png")) ling_export(q, tempfile(fileext = ".png"), dpi = 96)
}
}

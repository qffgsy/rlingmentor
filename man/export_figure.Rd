\name{export_figure}
\alias{export_figure}
\alias{check_figure_font}
\title{Export a journal figure or audit glyph coverage}
\description{Save a figure at physical size or inspect font support.}
\usage{
export_figure(plot, file, width = 160, height = 110, dpi = 300, format = NULL, family = NULL,
    overwrite = FALSE)
check_figure_font(family = "sans", text = "\\u4e4b\\u5b78\\u8a9e\\u97f3\\u0283\\u014b\\u0255\\u026f\\u02c8")
}
\arguments{
  \item{plot}{A ggplot object.}
  \item{file}{Output path in an existing directory.}
  \item{width}{Width in millimetres.}
  \item{height}{Height in millimetres.}
  \item{dpi}{Bitmap resolution from 72 to 1200 dpi.}
  \item{format}{png, pdf, svg, tif or tiff. Inferred from extension if NULL.}
  \item{family}{Installed font family. NULL keeps the plot defaults on export.}
  \item{overwrite}{Allow an existing file to be replaced.}
  \item{text}{Column containing whitespace-delimited tokens, or a string to inspect for font coverage.}
}
\details{PNG and LZW TIFF use dpi. PDF requires Cairo and SVG requires svglite. Font selection via theme affects theme text. Labels drawn as independent layers may need their own family. systemfonts is optional for glyph inspection. Raster output is restricted to 60 megapixels per file. Check the device result at submission size.}
\value{The saved path invisibly, or a data frame of requested glyphs and availability.}
\examples{
if (requireNamespace("ggplot2",quietly=TRUE)) {
  p <- plot_frequency(target_frequency(ling_example(), "x"))
  if (capabilities("png")) export_figure(p, tempfile(fileext=".png"))
}
}

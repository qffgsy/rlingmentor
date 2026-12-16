# From the unpacked project root. Works without installation.
source("scripts/core.R", encoding = "UTF-8")
source("scripts/plots.R", encoding = "UTF-8")
source("tests/regression.R", encoding = "UTF-8")
if (!requireNamespace("ggplot2", quietly = TRUE)) message("Plot checks skipped: ggplot2 missing")
if (!requireNamespace("shiny", quietly = TRUE)) message("App check skipped: shiny missing")

# Explicit opt-in installation by sourcing this file. Requires network to CRAN.
required <- c("shiny","ggplot2")
missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
if(!all(vapply(required,requireNamespace,logical(1),quietly=TRUE))) stop("Required packages unavailable; inspect installation errors")
message("Required packages present. Optional graphics packages include svglite, systemfonts, ragg, ggrepel and sf.")

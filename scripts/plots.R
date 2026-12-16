# Compatibility entry point. The core loader now also registers plotting functions.
if (!exists("classic_figures", inherits = FALSE))
  source("scripts/core.R", local = TRUE, encoding = "UTF-8")

# Offline checks from the unpacked project root.
source("scripts/core.R",encoding="UTF-8")
source("scripts/plots.R",encoding="UTF-8")
for (test in c("regression","graphics","figure-devices","templates"))
  source(file.path("tests",paste0(test,".R")),local=new.env(parent=environment()),encoding="UTF-8")
if (!requireNamespace("ggplot2",quietly=TRUE)) message("Plot checks skipped: ggplot2 missing")
if (!requireNamespace("shiny",quietly=TRUE)) message("App check skipped: shiny missing")

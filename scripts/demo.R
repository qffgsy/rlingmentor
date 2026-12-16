# Synthetic classroom outputs. Run from the project root.
source("scripts/core.R", encoding = "UTF-8")
source("scripts/plots.R", encoding = "UTF-8")
folder <- "output-demo"
dir.create(folder, showWarnings = FALSE)
draw <- requireNamespace("ggplot2", quietly = TRUE)
for (task_id in ling_tasks()$task) {
  params <- switch(task_id, reverse=list(base="NOUN", context="VERB"), list())
  res <- do.call(run_task, c(list(task=task_id, with_plot=draw),params))
  for (nm in names(res$tables)) {
    write.csv(res$tables[[nm]], file.path(folder,paste0(task_id,"-",nm,".csv")),
              row.names=FALSE, na="", fileEncoding="UTF-8")
  }
  if (!is.null(res$plot))
    ggplot2::ggsave(file.path(folder,paste0(task_id,".png")),res$plot,
                    width=190,height=125,units="mm",dpi=300,bg="white")
}
writeLines(capture.output(sessionInfo()),file.path(folder,"sessionInfo.txt"))
message("Synthetic examples written to output-demo/. Plots enabled: ",draw)

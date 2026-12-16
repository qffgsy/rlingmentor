# From the unpacked project root. Uses synthetic examples only.
source("scripts/core.R",encoding="UTF-8")
source("scripts/plots.R",encoding="UTF-8")
folder <- "output-demo"
dir.create(folder,showWarnings=FALSE)
draw <- requireNamespace("ggplot2",quietly=TRUE)
write_table <- function(x,nm) {
  write.csv(x,file.path(folder,paste0(nm,".csv")),row.names=FALSE,
            na="",fileEncoding="UTF-8")
}
# Reproduce the names, data and appearance of the original teaching figures.
if(draw) {
  originals <- classic_figures()
  for (nm in names(originals))
    export_figure(originals[[nm]],file.path(folder,paste0(nm,".png")),overwrite=TRUE)
}
d <- ling_example("tokens")
a <- ling_example("annotation_v1")
rt <- rt_summary(ling_example("trials"))
first <- list(frequency=target_frequency(d,"之"),kwic=kwic_table(d,"之"),
     pos=pos_distribution(d),transition=transition_table(a),
     reverse=reverse_lookup(a,"NOUN","VERB"),dispersion=document_dispersion(d,"之"),
     rt_audit=rt$audit,rt_participants=rt$by_participant)
for (nm in names(first)) write_table(first[[nm]],nm)
# In addition, retain the version 1.1.0 task paths and add every graphics task.
for (task_id in ling_tasks()$task) {
  params <- switch(task_id,reverse=list(base="NOUN",context="VERB"),list())
  res <- do.call(run_task,c(list(task=task_id,with_plot=draw),params))
  for(nm in names(res$tables))
    write_table(res$tables[[nm]],paste0(task_id,"-",nm))
  if (!is.null(res$plot) && !task_id %in% c("pos","rt"))
    export_figure(res$plot,file.path(folder,paste0(task_id,".png")),overwrite=TRUE)
}
writeLines(capture.output(sessionInfo()),file.path(folder,"sessionInfo.txt"))
message("Synthetic examples saved to output-demo/. Plots enabled: ",draw)

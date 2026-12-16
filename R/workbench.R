# Source the UI in its own environment. Only bundled code is loaded.
ling_workbench <- function() {
  for (pkg in c("shiny", "ggplot2")) {
    if (!requireNamespace(pkg, quietly = TRUE)) stop("Install ", pkg, " first")
  }
  local_env <- new.env(parent = environment(ling_workbench))
  source(.resources("workbench", "ui.R"), encoding = "UTF-8", local = local_env)
  shiny::shinyApp(local_env$ui, local_env$server)
}
run_workbench <- function(launch.browser = interactive(), port = NULL) {
  shiny::runApp(ling_workbench(), host = "127.0.0.1", port = port,
                launch.browser = launch.browser)
}

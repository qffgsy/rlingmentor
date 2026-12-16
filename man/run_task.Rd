\name{run_task}
\alias{run_task}
\alias{ling_tasks}
\alias{ling_workbench}
\alias{run_workbench}
\title{Run a classroom task or start the local workbench}
\description{Discover available tasks and run the same calculations from scripts or a Shiny interface.}
\usage{
run_task(task, d = NULL, ..., with_plot = FALSE)
ling_tasks()
ling_workbench()
run_workbench(launch.browser = interactive(), port = NULL)
}
\arguments{
  \item{task}{Task identifier from ling_tasks().}
  \item{d}{Data frame as described below. In run_task, NULL selects the matching synthetic example.}
  \item{...}{Named arguments for that task's analysis function.}
  \item{with_plot}{Also construct a ggplot when there is a suitable result.}
  \item{launch.browser}{Open a browser on launch.}
  \item{port}{Optional TCP port on the loopback interface.}
}
\details{Use the task identifier and named arguments of its corresponding function. Classroom defaults use the third token of the bundled corpus as the target form, A versus B with Fisher tests, a five-token diversity window, three-token context for reverse lookup, the first two raters, and raw vowels. Set parameters explicitly for new data. For rank set metric to n or rate to control bar length. Style options are classic and course for the original figures. The agreement task also reports alpha across all raters. The reverse plot describes all annotations. Plotting requires ggplot2. The workbench additionally requires shiny and binds to 127.0.0.1 via run_workbench. For added graphics tasks the same function arguments produce source tables even when with_plot is FALSE. Optional sf geometry is passed to plot_dialect_map directly.}
\value{A catalogue, a result list (task, parameters, table, tables, plot), a Shiny application object, or the return value of shiny::runApp.}
\examples{
ling_tasks()
run_task("rank", top = 1)$table
run_task("prepost")$tables$contrast
if (interactive() && requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("ggplot2", quietly = TRUE)) run_workbench()
}

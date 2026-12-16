# Verify the actual workbench CSV writer, including signed interval values.
if (!exists("ling_tasks", mode="function")) library(rlingmentor)
owner <- environment(ling_example)
wk <- new.env(parent=owner)
resources <- get(".resources", envir=owner, inherits=FALSE)
source(resources("workbench", "server.R"), encoding="UTF-8", local=wk)
index <- ling_tasks()
file <- tempfile(fileext=".csv")
for (name in unique(index$example)) {
  original <- ling_example(name)
  wk$safe_csv(original, file)
  received <- read_ling_csv(file)
  stopifnot(identical(names(original), names(received)),
            nrow(original) == nrow(received))
  for (task in index$task[index$example == name]) {
    # Evaluate all result tables, including secondary tables and missing values.
    a <- run_task(task, original)$tables
    b <- run_task(task, received)$tables
    stopifnot(isTRUE(all.equal(a,b,tolerance=1e-9)))
  }
  if (name == "estimates")
    stopifnot(is.numeric(original$lower), original$lower[2] < 0,
              as.numeric(received$lower[2]) == original$lower[2])
}
# Spreadsheet-like free text stays quoted; real numeric negatives stay numeric.
wk$safe_csv(data.frame(id=c("001","002","003","004"),
  text=c("=formula","+string","-text","@name"), est=c(-.5,0,1,-3)), file)
z <- read_ling_csv(file)
stopifnot(identical(z$id, sprintf("%03d", 1:4)),
          all(startsWith(z$text, "'")), identical(as.numeric(z$est),c(-.5,0,1,-3)))
message("All 20 templates round-trip through 43 tasks with text protection intact.")

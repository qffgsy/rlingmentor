# Compatible with shiny::runApp("app") from the project root.
.rlm_home <- normalizePath("..", winslash = "/")
for (.file in list.files(file.path(.rlm_home, "R"), pattern = "[.]R$", full.names = TRUE)) {
  source(.file, local = TRUE, encoding = "UTF-8")
}
ling_workbench()

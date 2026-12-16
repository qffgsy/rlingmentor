# Run from the unpacked project root. No installation or network access.
.rlm_home <- normalizePath(".", winslash = "/", mustWork = TRUE)
for (.rlm_file in c("input", "corpus", "keyness", "annotation", "experiments", "workbench", "tasks")) {
  source(file.path(.rlm_home, "R", paste0(.rlm_file, ".R")), local = TRUE,
         encoding = "UTF-8")
}
rm(.rlm_file)

# Load from the unpacked root. No package installation or network access.
.rlm_home <- normalizePath(".", winslash = "/", mustWork = TRUE)
for (.rlm_file in list.files(file.path(.rlm_home,"R"),pattern="[.]R$",full.names=TRUE)) {
  source(.rlm_file, local = TRUE, encoding = "UTF-8")
}
rm(.rlm_file)

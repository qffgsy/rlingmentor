# Read identifiers as text, including literal "NA" and leading zeroes.
read_ling_csv <- function(path) {
  if (length(path) != 1L || !is.character(path) || !file.exists(path))
    stop("Expected a local CSV file")
  d <- withCallingHandlers(
    utils::read.csv(path, fileEncoding = "UTF-8-BOM", colClasses = "character",
                    check.names = FALSE, na.strings = "", fill = FALSE,
                    row.names = NULL, comment.char = ""),
    warning = function(w) {
      if (!grepl("incomplete final line", conditionMessage(w), fixed = TRUE))
        stop(conditionMessage(w), call. = FALSE)
    })
  if (anyDuplicated(names(d)) || any(!nzchar(trimws(names(d)))) ||
      "row.names" %in% names(d)) stop("Duplicate, missing or shifted CSV headers")
  for (nm in intersect(names(d), c("token_id", "F1", "F2", "rt_ms", "correct",
                                  "pre", "post", "score", "confidence"))) {
    x <- d[[nm]]
    z <- suppressWarnings(as.numeric(x))
    if (any(!is.na(x) & !is.finite(z))) stop("Non-numeric or non-finite values in ", nm)
    d[[nm]] <- z
  }
  d
}

.resources <- function(...) {
  if (isNamespace(environment(.resources)))
    return(system.file(..., package = "rlingmentor", mustWork = TRUE))
  file.path(get(".rlm_home", envir = environment(.resources)), "inst", ...)
}
ling_example <- function(name = "tokens") {
  choices <- sub("[.]csv$", "", list.files(.resources("extdata"), pattern = "[.]csv$"))
  if (!is.character(name) || length(name) != 1L || !name %in% choices)
    stop("Available examples: ", paste(choices, collapse = ", "))
  d <- read_ling_csv(.resources("extdata", paste0(name, ".csv")))
  # A negative bound is a signed measurement, not a spreadsheet formula.
  # Type the known bundled columns without relaxing escaping for arbitrary text.
  if (name %in% c("estimates","predictions"))
    d <- .nums(d,c("estimate","lower","upper","level"))
  if (name=="regions") d <- .nums(d,c("lon","lat"))
  if (name=="regression") d$practice <- as.numeric(d$practice)
  if (name=="features") d[setdiff(names(d),c("doc_id","group"))] <-
    lapply(d[setdiff(names(d),c("doc_id","group"))],as.numeric)
  d
}

.cols <- function(d, cols) {
  if (!is.data.frame(d) || !nrow(d)) stop("Expected a non-empty data.frame")
  if (anyDuplicated(names(d))) stop("Duplicate column names")
  if (!all(cols %in% names(d)))
    stop("Missing columns: ", paste(setdiff(cols, names(d)), collapse = ", "))
  if (any(!vapply(d[cols], function(x) is.atomic(x) && is.null(dim(x)), logical(1))))
    stop("Expected ordinary columns")
}
.blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))
require_cols <- function(d, cols) {
  .cols(d, cols)
  for (nm in cols) {
    bad <- which(.blank(d[[nm]]))
    if (length(bad)) stop("Missing/blank ", nm, " at data row ", bad[1L])
  }
  invisible(d)
}
.num <- function(x, low = 1, high = Inf, integer = TRUE, name = deparse(substitute(x))) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) || x < low ||
      x > high || (integer && x %% 1 != 0)) stop("Invalid numeric parameter: ", name)
  invisible(x)
}
.word <- function(x) {
  if (!is.character(x) || length(x) != 1L || .blank(x)) stop("Expected one non-blank string")
  invisible(x)
}
.flag <- function(x) {
  if (length(x) != 1L || !is.logical(x) || is.na(x)) stop("Expected TRUE or FALSE")
  invisible(x)
}
.clean <- function(d) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  d[] <- lapply(d, function(x) if (is.factor(x)) as.character(x) else x)
  row.names(d) <- NULL
  d
}
.key <- c("doc_id", "sent_id", "token_id")
check_tokens <- function(d) {
  require_cols(d, c(.key, "token", "group"))
  if (!is.numeric(d$token_id) || any(!is.finite(d$token_id) | d$token_id < 1 |
       d$token_id %% 1 != 0)) stop("token_id must be a positive integer")
  if (anyDuplicated(d[.key])) stop("Duplicate token key")
  if (anyDuplicated(unique(d[c("doc_id", "group")])$doc_id))
    stop("Each document must belong to one group")
  invisible(d)
}
# Exact integer keys avoid collisions such as ("a.b","c") vs ("a","b.c").
.id <- function(x) match(x, unique(x))
.pair_id <- function(a, b) if (!length(a)) integer() else .id(paste(.id(a), .id(b)))
.ordered <- function(d) {
  check_tokens(d)
  d <- .clean(d)
  d$token <- as.character(d$token)
  d$group <- as.character(d$group)
  ix <- order(.id(d$doc_id), .pair_id(d$doc_id, d$sent_id), d$token_id, method = "radix")
  .clean(d[ix, , drop = FALSE])
}
# One row per sentence, already segmented by the investigator.
as_token_table <- function(d, text = "text") {
  .word(text)
  require_cols(d, c("doc_id", "sent_id", "group", text))
  if (anyDuplicated(d[c("doc_id", "sent_id")])) stop("Duplicate sentence key")
  parts <- strsplit(trimws(as.character(d[[text]])), "[[:space:]]+")
  ix <- rep(seq_len(nrow(d)), lengths(parts))
  z <- data.frame(doc_id = d$doc_id[ix], sent_id = d$sent_id[ix],
                  token_id = sequence(lengths(parts)), token = unlist(parts, use.names = FALSE),
                  group = d$group[ix])
  check_tokens(z)
  .clean(z)
}

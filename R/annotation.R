# Filter human annotations only after collecting the original sentence context.
reverse_lookup <- function(a, base = NULL, context = NULL, construction = NULL,
                           token = NULL, group = NULL, min_confidence = NULL,
                           window = NULL) {
  require_cols(a, c("pos_base", "pos_context", "construction", "evidence"))
  x <- .ordered(a)
  filters <- list(pos_base = base, pos_context = context, construction = construction,
                  token = token, group = group)
  keep <- rep(TRUE, nrow(x))
  for (nm in names(filters)) {
    items <- filters[[nm]]
    if (!is.null(items)) {
      if (!is.character(items) || !length(items) || any(.blank(items)))
        stop("Invalid filter for ", nm)
      keep <- keep & x[[nm]] %in% items
    }
  }
  if (!is.null(min_confidence)) {
    .num(min_confidence, 0, 1, integer = FALSE)
    .cols(x, "confidence")
    v <- x$confidence
    if (!is.numeric(v) || any(!is.na(v) & (!is.finite(v) | v < 0 | v > 1)))
      stop("confidence must be numeric in [0, 1]")
    keep <- keep & !is.na(v) & v >= min_confidence
  }
  out <- x[keep, , drop = FALSE]
  if (!is.null(window)) {
    ctx <- .context(x, which(keep), window)
    out$left <- ctx$left
    out$right <- ctx$right
  }
  .clean(out)
}

transition_table <- function(a) {
  check_tokens(a)
  require_cols(a, c("pos_base", "pos_context"))
  z <- as.data.frame(table(base = as.character(a$pos_base),
                           context = as.character(a$pos_context)), stringsAsFactors = FALSE)
  names(z)[3] <- "n"
  z$proportion <- z$n / stats::ave(z$n, z$base, FUN = sum)
  z
}

# Align two independently ordered token tables. Partial overlap is made explicit.
align_annotations <- function(a, b, field = "pos_context") {
  .word(field)
  if (field %in% c(.key, "token", "group")) stop("Choose a label field")
  for (x in list(a, b)) {
    check_tokens(x)
    .cols(x, field)
  }
  slim <- function(x) {
    y <- x[c(.key, "token")]
    y$rating <- as.character(x[[field]])
    # Align on integer positions to avoid delimiter collisions.
    y
  }
  a <- slim(.clean(a))
  b <- slim(.clean(b))
  z <- rbind(a, b)
  id <- .pair_id(.pair_id(z$doc_id, z$sent_id), z$token_id)
  rows <- seq_len(max(id))
  ai <- match(rows, id[seq_len(nrow(a))])
  bi <- match(rows, id[nrow(a) + seq_len(nrow(b))])
  if (any(as.character(a$token[ai]) != as.character(b$token[bi]), na.rm = TRUE))
    stop("Token mismatch at a shared key; check segmentation first")
  meta <- z[!duplicated(id), c(.key, "token"), drop = FALSE]
  meta$unit_id <- as.character(rows)
  .clean(rbind(data.frame(meta, rater = "A", label = a$rating[ai]),
               data.frame(meta, rater = "B", label = b$rating[bi])))
}

.ratings <- function(d) {
  require_cols(d, c("unit_id", "rater"))
  .cols(d, "label")
  d <- .clean(d)
  if (anyDuplicated(d[c("unit_id", "rater")])) stop("Duplicate unit_id and rater")
  d$label <- as.character(d$label)
  d$label[.blank(d$label)] <- NA_character_
  d$rater <- as.character(d$rater)
  d
}

annotation_agreement <- function(d, raters = NULL) {
  x <- .ratings(d)
  if (is.null(raters)) raters <- unique(x$rater)
  if (length(raters) != 2L || anyDuplicated(raters) || !all(raters %in% x$rater))
    stop("Select two different raters")
  x <- x[x$rater %in% raters, , drop = FALSE]
  units <- unique(x$unit_id)
  get_label <- function(who) {
    sub <- x[x$rater == who, ]
    sub$label[match(units, sub$unit_id)]
  }
  a <- get_label(raters[1])
  b <- get_label(raters[2])
  ok <- !is.na(a) & !is.na(b)
  labels <- sort(unique(c(a[ok], b[ok])), method = "radix")
  if (length(labels) > 500L) stop("Too many labels for a nominal confusion matrix")
  z <- table(a = factor(a[ok], levels = labels), b = factor(b[ok], levels = labels))
  n <- sum(ok)
  po <- if (n) mean(a[ok] == b[ok]) else NA_real_
  pe <- if (n) sum((rowSums(z) / n) * (colSums(z) / n)) else NA_real_
  k <- if (n && pe < 1) (po - pe) / (1 - pe) else NA_real_
  tab <- if (n) as.data.frame(z, stringsAsFactors = FALSE) else
    data.frame(label_a = character(), label_b = character(), n = integer())
  names(tab) <- c("label_a", "label_b", "n")
  meta <- intersect(c("unit_id", .key, "token"), names(x))
  review <- x[match(units, x$unit_id), meta, drop = FALSE]
  review$label_a <- a
  review$label_b <- b
  review$status <- ifelse(!ok, "missing", ifelse(a == b, "agree", "disagree"))
  summary <- data.frame(rater_a = raters[1], rater_b = raters[2], units = length(units),
                        paired = n, missing = sum(!ok), agreements = sum(a[ok] == b[ok]),
                        observed = po, expected = pe, kappa = k,
                        status = if (!n) "no_pairs" else if (pe == 1) "constant" else "ok")
  list(summary = summary, confusion = tab,
       disagreements = .clean(review[review$status == "disagree", , drop = FALSE]),
       missing = .clean(review[!ok, , drop = FALSE]), pairs = .clean(review))
}

# Krippendorff's nominal alpha. Units with fewer than two labels have no pairs.
nominal_alpha <- function(d) {
  x <- .ratings(d)
  valid <- x[!is.na(x$label), , drop = FALSE]
  unit <- .id(valid$unit_id)
  m <- tabulate(unit)
  eligible <- m[unit] >= 2
  labels <- valid$label[eligible]
  unit <- unit[eligible]
  key <- .pair_id(unit, labels)
  counts <- tabulate(key)
  n <- length(labels)
  Do <- De <- alpha <- NA_real_
  if (n > 1L) {
    Do <- sum((m[unit] - counts[key]) / (m[unit] - 1)) / n
    freq <- as.double(tabulate(.id(labels)))
    De <- sum(freq * (n - freq)) / n / (n - 1)
    if (De > 0) alpha <- 1 - Do / De
  }
  data.frame(raters = length(unique(x$rater)), units = length(unique(x$unit_id)),
             eligible = sum(m >= 2L), ratings = n, observed_disagreement = Do,
             expected_disagreement = De, alpha = alpha)
}

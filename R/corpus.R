target_frequency <- function(d, target, scale = 10000) {
  check_tokens(d)
  .word(target)
  .num(scale, .Machine$double.xmin, integer = FALSE)
  parts <- split(as.character(d$token), as.character(d$group), drop = TRUE)
  out <- data.frame(group = names(parts),
                    n = vapply(parts, function(x) sum(x == target), integer(1)),
                    N = lengths(parts), row.names = NULL)
  out$rate <- out$n / out$N * scale
  out$scale <- scale
  out$target <- target
  out
}

# The full vocabulary and all documents determine denominators before filtering.
frequency_rank <- function(d, by_group = TRUE, min_n = 1L, top = Inf, scale = 10000,
                           exclude = character()) {
  check_tokens(d)
  .flag(by_group)
  .num(min_n)
  if (!identical(top, Inf)) .num(top)
  .num(scale, .Machine$double.xmin, integer = FALSE)
  if (!is.character(exclude) || anyNA(exclude)) stop("Invalid exclude list")
  groups <- if (by_group) as.character(d$group) else rep("All", nrow(d))
  z <- lapply(split(seq_len(nrow(d)), groups), function(i) {
    word <- as.character(d$token[i])
    lex <- unique(word)
    w <- match(word, lex)
    n <- tabulate(w)
    doc <- .id(d$doc_id[i])
    docs <- tabulate(w[!duplicated(data.frame(w, doc))], nbins = length(n))
    keep <- which(n >= min_n & !lex %in% exclude)
    k <- keep[order(-n[keep], lex[keep], method = "radix")]
    rk <- rank(-n[k], ties.method = "min")
    k <- k[rk <= top]
    data.frame(group = rep(groups[i[1L]], length(k)), rank = rk[rk <= top],
               token = lex[k], n = n[k], N = rep(length(i), length(k)),
               rate = n[k] / length(i) * scale, scale = rep(scale, length(k)),
               documents = docs[k], coverage = docs[k] / max(doc))
  })
  .clean(do.call(rbind, z))
}

.context <- function(d, at, window) {
  .num(window, 0, 100)
  s <- .pair_id(d$doc_id, d$sent_id)
  end <- cumsum(tabulate(s))
  start <- c(1L, end[-length(end)] + 1L)
  side <- function(i, left) {
    lo <- if (left) max(i - window, start[s[i]]) else i + 1L
    hi <- if (left) i - 1L else min(i + window, end[s[i]])
    if (lo > hi) "" else paste(d$token[lo:hi], collapse = " ")
  }
  data.frame(left = vapply(at, side, "", left = TRUE), keyword = d$token[at],
             right = vapply(at, side, "", left = FALSE))
}
kwic_table <- function(d, target, window = 3L) {
  .word(target)
  d <- .ordered(d)
  hit <- which(d$token == target)
  .clean(cbind(d[hit, .key, drop = FALSE], .context(d, hit, window)))
}

pos_distribution <- function(d) {
  check_tokens(d)
  require_cols(d, "pos")
  z <- as.data.frame(table(group = as.character(d$group), pos = as.character(d$pos)),
                     stringsAsFactors = FALSE)
  names(z)[3] <- "n"
  z$N <- stats::ave(z$n, z$group, FUN = sum)
  z$proportion <- z$n / z$N
  z
}

document_rates <- function(d, target, scale = 10000) {
  check_tokens(d)
  .word(target)
  .num(scale, .Machine$double.xmin, integer = FALSE)
  id <- .id(d$doc_id)
  out <- d[!duplicated(id), c("doc_id", "group"), drop = FALSE]
  out$target <- target
  out$n <- tabulate(id[as.character(d$token) == target], nrow(out))
  out$N <- tabulate(id)
  out$rate <- out$n / out$N * scale
  out$scale <- scale
  .clean(out)
}
document_dispersion <- function(d, target) {
  a <- document_rates(d, target)
  total <- sum(a$n)
  data.frame(target = target, hits = total, documents = nrow(a), coverage = mean(a$n > 0),
             DP = if (total) sum(abs(a$n / total - a$N / sum(a$N))) / 2 else NA_real_)
}

# Count ordered position pairs by signed offset. Space is O(tokens + types).
collocations <- function(d, target, window = 2L, direction = c("both", "left", "right"),
                         min_n = 1L, sort_by = c("logDice", "MI", "n")) {
  d <- .ordered(d)
  .word(target)
  .num(window, 1, 100)
  .num(min_n)
  direction <- match.arg(direction)
  sort_by <- match.arg(sort_by)
  sid <- .pair_id(d$doc_id, d$sent_id)
  vocab <- unique(d$token)
  w <- match(d$token, vocab)
  anchor <- d$token == target
  k <- length(vocab)
  left <- right <- marginal <- numeric(k)
  offsets <- seq_len(min(window, nrow(d) - 1L))
  offsets <- switch(direction, left = -offsets, right = offsets, both = c(-offsets, offsets))
  for (h in offsets) {
    i <- seq.int(max(1L, 1L - h), min(nrow(d), nrow(d) - h))
    i <- i[sid[i] == sid[i + h]]
    near <- w[i + h]
    marginal <- marginal + tabulate(near, k)
    obs <- tabulate(near[anchor[i]], k)
    if (h < 0) left <- left + obs else right <- right + obs
  }
  n <- left + right
  fx <- sum(n)
  M <- sum(marginal)
  keep <- which(n >= min_n)
  z <- data.frame(token = vocab[keep], n = n[keep], left = left[keep], right = right[keep],
                  node_slots = rep(fx, length(keep)), context_slots = marginal[keep],
                  slots = rep(M, length(keep)))
  z$expected <- z$node_slots * z$context_slots / z$slots
  z$MI <- log2(z$n / z$expected)
  z$logDice <- 14 + log2(2 * z$n / (z$node_slots + z$context_slots))
  .clean(z[order(-z[[sort_by]], -z$n, z$token, method = "radix"), ])
}

# A 2 x 2 comparison (term vs other tokens) with a common pooled-rate prior
# for the displayed log ratio. Counts, G2 and exact tests are never smoothed.
keywords <- function(d, target, reference, min_n = 1L, smooth = 1,
                     test = c("G2", "fisher"), adjust = "BH") {
  check_tokens(d)
  .word(target)
  .word(reference)
  .num(min_n)
  .num(smooth, .Machine$double.xmin, integer = FALSE)
  test <- match.arg(test)
  if (identical(target, reference) || !all(c(target, reference) %in% d$group))
    stop("Choose two different existing groups")
  if (length(adjust) != 1L || !adjust %in% stats::p.adjust.methods)
    stop("Unknown p-value adjustment")
  a <- as.character(d$group) == target
  b <- as.character(d$group) == reference
  lex <- unique(as.character(d$token[a | b]))
  ids <- match(as.character(d$token), lex)
  counts <- function(mask) tabulate(ids[mask], length(lex))
  docs <- function(mask) {
    i <- which(mask)
    seen <- !duplicated(data.frame(doc = d$doc_id[i], word = ids[i]))
    tabulate(ids[i[seen]], length(lex))
  }
  A <- sum(a)
  B <- sum(b)
  x <- counts(a)
  y <- counts(b)
  prior <- (x + y) / (A + B)
  term <- function(o, e) {
    nz <- o > 0
    o[nz] <- o[nz] * log(o[nz] / e[nz])
    o
  }
  G2 <- pmax(0, 2 * (term(x, A * prior) + term(y, B * prior) +
                       term(A - x, A * (1 - prior)) + term(B - y, B * (1 - prior))))
  p <- if (test == "G2") stats::pchisq(G2, 1L, lower.tail = FALSE) else
    {
      pair <- .pair_id(x, y)
      values <- vapply(which(!duplicated(pair)), function(i) stats::fisher.test(
        matrix(c(x[i], A - x[i], y[i], B - y[i]), 2L))$p.value, numeric(1))
      values[pair]
    }
  lr <- log2(((x + smooth * prior) / (A + smooth)) /
               ((y + smooth * prior) / (B + smooth)))
  direction <- sign(as.double(x) * B - as.double(y) * A)
  lr[direction == 0] <- 0
  z <- data.frame(token = lex, n_target = x, n_reference = y,
                  log_ratio = lr, signed_G2 = direction * G2,
                  p = p, p_adj = stats::p.adjust(p, method = adjust),
                  N_target = A, N_reference = B, rate_target = x / A, rate_reference = y / B,
                  docs_target = docs(a), docs_reference = docs(b),
                  sparse = pmin(A, B) * pmin(prior, 1 - prior) < 5,
                  target = target, reference = reference, smooth = smooth, test = test,
                  adjust = adjust, family_size = length(lex))
  z <- z[x + y >= min_n, ]
  .clean(z[order(-abs(z$signed_G2), z$token, method = "radix"), ])
}

# Group-specific contiguous sequences. The component columns are unambiguous
# even if a token contains a literal space.
ngram_rank <- function(d, n = 2L, min_n = 1L) {
  d <- .ordered(d)
  .num(n, 2, 6)
  .num(min_n)
  s <- .pair_id(d$doc_id, d$sent_id)
  i <- seq_len(max(0L, nrow(d) - n + 1L))
  i <- i[s[i] == s[i + n - 1L]]
  parts <- lapply(seq_len(n) - 1L, function(j) d$token[i + j])
  names(parts) <- paste0("w", seq_len(n))
  z <- data.frame(group = d$group[i], parts, check.names = FALSE)
  key <- .id(z$group)
  for (v in parts) key <- .pair_id(key, v)
  first <- !duplicated(key)
  z$ngram <- if (length(i)) do.call(paste, unname(parts)) else character()
  z$N <- tabulate(.id(z$group))[.id(z$group)]
  z <- z[first, , drop = FALSE]
  z$n <- tabulate(key, nrow(z))
  z$proportion <- z$n / z$N
  z <- z[z$n >= min_n, c("group", "ngram", "n", "N", "proportion", names(parts))]
  .clean(z[order(z$group, -z$n, z$ngram, method = "radix"), ])
}

lexical_diversity <- function(d, window = 50L) {
  d <- .ordered(d)
  .num(window)
  # First-seen sentence order within a document; token_id orders each sentence.
  one <- function(i) {
    ids <- .id(d$token[i])
    N <- length(i)
    V <- max(ids)
    windows <- max(N - window + 1L, 0L)
    mattr <- NA_real_
    if (windows) {
      counts <- tabulate(ids[seq_len(window)], V)
      current <- total <- as.double(sum(counts > 0L))
      for (j in seq_len(windows - 1L)) {
        old <- ids[j]
        new <- ids[j + window]
        counts[old] <- counts[old] - 1L
        current <- current - (counts[old] == 0L) + (counts[new] == 0L)
        counts[new] <- counts[new] + 1L
        total <- total + current
      }
      mattr <- total / windows / window
    }
    data.frame(doc_id = d$doc_id[i[1]], group = d$group[i[1]], tokens = N,
               types = V, TTR = V / N, MATTR = mattr, window = window, windows = windows)
  }
  .clean(do.call(rbind, lapply(split(seq_len(nrow(d)), .id(d$doc_id)), one)))
}

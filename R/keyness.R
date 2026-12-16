# Two independent, exchangeable groups. Every document contributes one rate.
document_keyness <- function(d, target, reference, min_n = 1L, permutations = 999L,
                             seed = 42L, scale = 10000, adjust = "BH") {
  check_tokens(d)
  .word(target)
  .word(reference)
  .num(min_n)
  .num(permutations, 1, 1000000)
  .num(seed, 0, .Machine$integer.max)
  .num(scale, .Machine$double.xmin, integer = FALSE)
  if (target == reference || !all(c(target,reference) %in% d$group))
    stop("Choose two different existing groups")
  if (length(adjust) != 1L || !adjust %in% stats::p.adjust.methods)
    stop("Unknown p-value adjustment")
  x <- .clean(d[d$group %in% c(target,reference), , drop = FALSE])
  docs <- sort(unique(as.character(x$doc_id)), method = "radix")
  id <- match(as.character(x$doc_id), docs)
  focus <- which(x$group[match(docs, x$doc_id)] == target)
  N <- length(docs)
  A <- length(focus)
  B <- N - A
  if (min(A,B) < 2) stop("Need at least two independent documents per group")
  lex <- unique(as.character(x$token))
  w <- match(x$token, lex)
  pair <- .pair_id(id, w)
  keep <- !duplicated(pair)
  # Sparse document-term frequencies, without a dense document x type matrix.
  rates <- tabulate(pair) / tabulate(id)[id[keep]] * scale
  did <- id[keep]
  word <- w[keep]
  aggregate_rates <- function(weights)
    as.numeric(rowsum(weights, word, reorder = FALSE))
  all_rates <- aggregate_rates(rates)
  group_sum <- function(selected) {
    chosen <- logical(N)
    chosen[selected] <- TRUE
    aggregate_rates(rates * chosen[did])
  }
  a <- group_sum(focus)
  rate_a <- a / A
  rate_b <- (all_rates - a) / B
  obs <- rate_a - rate_b
  # Compare absolute mean differences, allowing for roundoff at a tie.
  cutoff <- abs(obs) - 1e-12 * pmax(1, all_rates)
  stat <- function(subset) {
    m <- group_sum(subset)
    abs(m / A - (all_rates - m) / B) >= cutoff
  }
  total <- choose(N, A)
  hits <- numeric(length(lex))
  exact <- is.finite(total) && total <= permutations
  if (exact) {
    # combn's return vector is one scalar per allocation, not a dense score array.
    invisible(utils::combn(N, A, function(k) {
      hits <<- hits + stat(k)
      0L
    }))
    p <- hits / total
  } else {
    prior <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      get(".Random.seed", envir = globalenv())
    on.exit({
      if (is.null(prior)) rm(".Random.seed", envir = globalenv())
      else assign(".Random.seed", prior, envir = globalenv())
    })
    set.seed(seed)
    for (i in seq_len(permutations)) hits <- hits + stat(sample.int(N, A))
    p <- (hits + 1) / (permutations + 1)
  }
  fa <- x$group == target
  out <- data.frame(token = lex, mean_target = rate_a, mean_reference = rate_b,
                    delta = obs, p = p, p_adj = stats::p.adjust(p, method = adjust),
                    n_target = tabulate(w[fa], length(lex)),
                    n_reference = tabulate(w[!fa], length(lex)),
                    documents_target = A, documents_reference = B,
                    method = if (exact) "exact" else "Monte Carlo",
                    permutations = if (exact) total else permutations,
                    seed = if (exact) NA_integer_ else seed, scale = scale,
                    target = target, reference = reference, family_size = length(lex))
  out <- out[out$n_target + out$n_reference >= min_n, ]
  .clean(out[order(-abs(out$delta), out$token, method = "radix"), ])
}

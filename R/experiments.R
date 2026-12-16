check_vowels <- function(d) {
  require_cols(d, c("speaker_id", "vowel", "F1", "F2"))
  if (!all(vapply(d[c("F1", "F2")], function(x) is.numeric(x) &&
                  all(is.finite(x) & x > 0), logical(1))))
    stop("F1/F2 must be positive finite Hz")
  invisible(d)
}
normalize_vowels <- function(d) {
  check_vowels(d)
  z <- function(x) {
    if (length(x) < 2L || !is.finite(stats::sd(x)) || stats::sd(x) == 0)
      stop("Insufficient variation for speaker normalization")
    (x - mean(x)) / stats::sd(x)
  }
  who <- .id(d$speaker_id)
  if (any(vapply(split(d$vowel, who), function(x) length(unique(x)) < 2L, logical(1))))
    stop("Need at least two vowel categories per speaker")
  d$F1z <- stats::ave(d$F1, who, FUN = z)
  d$F2z <- stats::ave(d$F2, who, FUN = z)
  d
}

rt_summary <- function(d, lower = 200, upper = 2000) {
  require_cols(d, c("participant_id", "item_id", "condition", "rt_ms", "correct"))
  .num(lower, .Machine$double.xmin, integer = FALSE)
  .num(upper, lower, integer = FALSE)
  if (!is.numeric(d$rt_ms) || any(!is.finite(d$rt_ms) | d$rt_ms <= 0) ||
      !is.numeric(d$correct) || any(!d$correct %in% c(0, 1)))
    stop("RT must be positive finite ms and correct must be 0/1")
  good <- d$correct == 1 & d$rt_ms >= lower & d$rt_ms <= upper
  audit <- data.frame(total = nrow(d), incorrect = sum(d$correct == 0),
                      correct_outside = sum(d$correct == 1 & !good), retained = sum(good),
                      accuracy = mean(d$correct), lower = lower, upper = upper)
  f <- d[good, , drop = FALSE]
  g <- .pair_id(f$participant_id, f$condition)
  m <- f[!duplicated(g), c("participant_id", "condition"), drop = FALSE]
  m$rt_ms <- if (nrow(f)) as.numeric(rowsum(f$rt_ms, g, reorder = FALSE)) / tabulate(g) else numeric()
  m$n_trials <- tabulate(g, nrow(m))
  list(audit = audit, filtered = f, by_participant = .clean(m))
}

# Accept either a wide table or one row per participant x time.
.wide_scores <- function(d) {
  require_cols(d, "participant_id")
  d <- .clean(d)
  if (!"group" %in% names(d)) d$group <- "All"
  require_cols(d, "group")
  if (anyDuplicated(unique(d[c("participant_id", "group")])$participant_id))
    stop("participant_id must belong to exactly one group")
  if (any(c("pre", "post") %in% names(d))) {
    .cols(d, c("pre", "post"))
    if (anyDuplicated(d$participant_id)) stop("Duplicate participant_id in wide data")
    x <- d[c("participant_id", "group", "pre", "post")]
  } else {
    require_cols(d, "time")
    .cols(d, "score")
    if (!all(d$time %in% c("pre", "post"))) stop("time must be pre or post")
    if (anyDuplicated(d[c("participant_id", "time")]))
      stop("Duplicate participant_id and time")
    x <- unique(d[c("participant_id", "group")])
    for (t in c("pre", "post")) {
      b <- d[d$time == t, ]
      x[[t]] <- b$score[match(x$participant_id, b$participant_id)]
    }
  }
  for (nm in c("pre", "post")) {
    v <- x[[nm]]
    if (is.logical(v) && all(is.na(v))) x[[nm]] <- v <- as.numeric(v)
    if (!is.numeric(v) || any(is.infinite(v) | is.nan(v))) stop("Non-finite or invalid scores")
  }
  x$group <- as.character(x$group)
  x$change <- x$post - x$pre
  if (any(is.infinite(x$change))) stop("Score differences overflow")
  x$included <- !is.na(x$change)
  .clean(x)
}

prepost_analysis <- function(d, conf_level = 0.95) {
  .num(conf_level, 0, 1, integer = FALSE)
  if (conf_level <= 0 || conf_level >= 1) stop("conf_level must be between 0 and 1")
  x <- .wide_scores(d)
  groups <- sort(unique(x$group), method = "radix")
  one <- function(name) {
    all <- x[x$group == name, ]
    y <- all[all$included, ]
    n <- nrow(y)
    v <- y$change
    s <- stats::sd(v)
    avg <- function(w) if (length(w)) mean(w) else NA_real_
    t <- if (n >= 2 && is.finite(s) && s > 0)
      tryCatch(stats::t.test(y$post, y$pre, paired = TRUE, conf.level = conf_level),
               error = function(e) NULL)
    lo <- hi <- p <- dz <- sign_p <- NA_real_
    if (!is.null(t)) {
      lo <- t$conf.int[1L]
      hi <- t$conf.int[2L]
      p <- t$p.value
      dz <- mean(v) / s
    }
    if (any(v != 0)) sign_p <- stats::binom.test(sum(v > 0), sum(v != 0))$p.value
    data.frame(group = name, total = nrow(all), paired = n, excluded = nrow(all) - n,
               pre_mean = avg(y$pre), post_mean = avg(y$post), mean_change = avg(v),
               median_change = if (n) stats::median(v) else NA_real_,
               sd_change = s, conf_level = conf_level, ci_low = lo, ci_high = hi,
               dz = dz, p_t = p, improved = sum(v > 0), unchanged = sum(v == 0),
               declined = sum(v < 0), p_sign = sign_p,
               status = if (n < 2L) "insufficient" else if (is.null(t)) "constant" else "ok")
  }
  summary <- .clean(do.call(rbind, lapply(groups, one)))
  contrast <- data.frame(group_1 = character(), group_2 = character(),
                         difference = numeric(), ci_low = numeric(), ci_high = numeric(),
                         p_welch = numeric())
  if (length(groups) == 2L) {
    values <- lapply(groups, function(k) x$change[x$group == k & x$included])
    fit <- tryCatch(stats::t.test(values[[1]], values[[2]], conf.level = conf_level),
                    error = function(e) NULL)
    ok <- !is.null(fit) && is.finite(fit$p.value)
    contrast <- data.frame(group_1 = groups[1], group_2 = groups[2],
                           difference = summary$mean_change[1] - summary$mean_change[2],
                           ci_low = if (ok) fit$conf.int[1] else NA_real_,
                           ci_high = if (ok) fit$conf.int[2] else NA_real_,
                           p_welch = if (ok) fit$p.value else NA_real_)
  }
  missing <- x[!x$included, , drop = FALSE]
  missing$reason <- ifelse(is.na(missing$pre) & is.na(missing$post), "both",
                           ifelse(is.na(missing$pre), "pre", "post"))
  list(summary = summary, pairs = .clean(x[x$included, ]), excluded = .clean(missing),
       contrast = contrast)
}

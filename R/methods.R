# ============================================================
# R/methods.R
# Pure randomization-sequence generators (no Shiny, no I/O).
# Each fn(n, treatments, params) returns a character vector of
# length n. Safe to source from both app.R and the test suite.
# ============================================================

# Null-coalesce helper (safe to source multiple times)
if (!exists("%||%", mode = "function"))
  `%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

# ── Simple randomization ────────────────────────────────────
method_simple <- function(n, treatments, params = list()) {
  sample(rep(treatments, ceiling(n / length(treatments))), n)
}

# ── Permuted-block randomization ────────────────────────────
method_block <- function(n, treatments, params = list()) {
  k <- length(treatments)
  ratio <- params$ratio
  if (is.null(ratio) || length(ratio) != k || any(is.na(ratio)) || any(ratio <= 0))
    ratio <- rep(1L, k)
  ratio <- as.integer(ratio)

  result <- c()
  while (length(result) < n) {
    block  <- sample(rep(treatments, times = ratio))
    result <- c(result, block)
  }
  result[seq_len(n)]
}

# ── Response-adaptive (Thompson Sampling) ───────────────────
method_adaptive <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k); counts <- rep(0L, k)
  result <- character(n)
  for (i in seq_len(n)) {
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      theta <- sapply(seq_len(k), function(j) rbeta(1, alpha[j], beta_v[j]))
      arm   <- which.max(theta)
    }
    result[i]   <- treatments[arm]; counts[arm] <- counts[arm] + 1L
    outcome     <- rbinom(1, 1, true_p[arm])
    alpha[arm]  <- alpha[arm]  + outcome
    beta_v[arm] <- beta_v[arm] + (1L - outcome)
  }
  result
}

# ── Bayesian response-adaptive (BAR) ────────────────────────
method_bar <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  cc          <- as.numeric(params$c            %||% 1)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k); counts <- rep(0L, k)
  result <- character(n)
  for (i in seq_len(n)) {
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      draws  <- sapply(seq_len(k), function(j) rbeta(500, alpha[j], beta_v[j]))
      best   <- max.col(draws, ties.method = "random")
      p_best <- tabulate(best, nbins = k) / 500
      w      <- p_best ^ cc
      if (sum(w) == 0) w <- rep(1, k)
      arm    <- sample.int(k, 1, prob = w / sum(w))
    }
    result[i]   <- treatments[arm]; counts[arm] <- counts[arm] + 1L
    outcome     <- rbinom(1, 1, true_p[arm])
    alpha[arm]  <- alpha[arm]  + outcome
    beta_v[arm] <- beta_v[arm] + (1L - outcome)
  }
  result
}

# ── Response-adaptive block (RABR) ──────────────────────────
method_rabr <- function(n, treatments, params = list()) {
  k      <- length(treatments)
  pa     <- as.numeric(params$prior_alpha %||% 1)
  pb     <- as.numeric(params$prior_beta  %||% 1)
  bs     <- as.integer(params$block_size  %||% (2L * k))
  if (is.na(bs) || bs < k) bs <- 2L * k
  true_p <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k)
  result <- character(0)
  while (length(result) < n) {
    rate   <- alpha / (alpha + beta_v)
    target <- rate / sum(rate)
    counts <- floor(target * bs)
    rem    <- bs - sum(counts)
    if (rem > 0) {
      add <- order(target * bs - counts, decreasing = TRUE)[seq_len(rem)]
      counts[add] <- counts[add] + 1L
    }
    block <- sample(rep(seq_len(k), counts))
    for (arm in block) {
      result      <- c(result, treatments[arm])
      outcome     <- rbinom(1, 1, true_p[arm])
      alpha[arm]  <- alpha[arm]  + outcome
      beta_v[arm] <- beta_v[arm] + (1L - outcome)
    }
  }
  result[seq_len(n)]
}

# ── Doubly adaptive biased coin (DBCD) ──────────────────────
method_dbcd <- function(n, treatments, params = list()) {
  k           <- length(treatments)
  min_initial <- as.integer(params$min_initial %||% 5L)
  pa          <- as.numeric(params$prior_alpha  %||% 1)
  pb          <- as.numeric(params$prior_beta   %||% 1)
  gamma       <- as.numeric(params$gamma        %||% 2)
  true_p      <- params$true_p
  if (is.null(true_p) || length(true_p) != k) true_p <- rep(0.5, k)

  alpha  <- rep(pa, k); beta_v <- rep(pb, k); counts <- rep(0L, k)
  result <- character(n)
  for (i in seq_len(n)) {
    if (min(counts) < min_initial) {
      arm <- which.min(counts)
    } else {
      rate    <- alpha / (alpha + beta_v)
      target  <- rate / sum(rate)
      current <- counts / sum(counts)
      g       <- target * (target / pmax(current, 1e-6)) ^ gamma
      arm     <- sample.int(k, 1, prob = g / sum(g))
    }
    result[i]   <- treatments[arm]; counts[arm] <- counts[arm] + 1L
    outcome     <- rbinom(1, 1, true_p[arm])
    alpha[arm]  <- alpha[arm]  + outcome
    beta_v[arm] <- beta_v[arm] + (1L - outcome)
  }
  result
}

# ── rand-*.csv builder (pure) ───────────────────────────────
build_rand_df <- function(site, sequence) {
  data.frame(site          = site,
             Randomization = seq_along(sequence),
             Treatment     = sequence,
             stringsAsFactors = FALSE)
}

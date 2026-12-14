# Beta-Binomial probabilities and link verdicts. No I/O here, so the same
# posterior code serves the per-link report, the chain product, and lift.

# Welch CI level is fixed at 95% to match the lo95/hi95 columns.
welch_conf_level <- 0.95

# Column tags like "80" in lo80/hi80 follow the credible level, so the names
# stay right if cred_levels changes.
level_tag <- function(level) round(100 * level)

# Equal-tailed bounds: each tail gets half of the leftover probability.
tail_probs <- function(level) {
  tail <- (1 - level) / 2
  c(tail, 1 - tail)
}

beta_posterior <- function(hits, n, prior = wc_params()$prior,
                           levels = wc_params()$cred_levels) {
  a <- prior[1] + hits
  b <- prior[2] + n - hits
  out <- tibble::tibble(hits = hits, n = n, mean = a / (a + b))
  for (level in levels) {
    probs <- tail_probs(level)
    tag <- level_tag(level)
    out[[paste0("lo", tag)]] <- stats::qbeta(probs[1], a, b)
    out[[paste0("hi", tag)]] <- stats::qbeta(probs[2], a, b)
  }
  out
}

# Shared by chain_probability and the lift calculation so both sample the same
# posterior that the report describes.
link_draws <- function(hits, n, draws, prior = wc_params()$prior) {
  stats::rbeta(draws, prior[1] + hits, prior[2] + n - hits)
}

link_verdict <- function(hits, n, min_evaluable = wc_params()$min_evaluable) {
  # Strictly more than half: 2 of 4 is not a majority, so it is broke.
  dplyr::case_when(
    n < min_evaluable ~ "too_few",
    hits > n / 2 ~ "held",
    TRUE ~ "broke"
  )
}

# estimate is upstream minus other (the order t.test reports), so a positive
# value means the subject deviates more when upstream is on.
welch_effect <- function(dev_upstream, dev_other) {
  x <- dev_upstream[!is.na(dev_upstream)]
  y <- dev_other[!is.na(dev_other)]
  n1 <- length(x)
  n2 <- length(y)
  # Welch needs a variance in each group; with fewer than 2 values, report NA
  # rather than a misleading estimate.
  # t.test stops when both groups are constant (zero standard error). That is a
  # real outcome for small deviation groups, so it is reported as NA, not an error,
  # or one such link would abort the whole run. One constant group is still fine.
  na_row <- tibble::tibble(estimate = NA_real_, lo95 = NA_real_, hi95 = NA_real_,
                           n1 = n1, n2 = n2)
  both_constant <- all(x == x[1]) && all(y == y[1])
  if (n1 < 2L || n2 < 2L || both_constant) return(na_row)
  # Exact equality misses float groups that differ only by rounding noise;
  # t.test still calls those "essentially constant" and stops.
  tt <- tryCatch(
    stats::t.test(x, y, var.equal = FALSE, conf.level = welch_conf_level),
    error = function(e) {
      if (grepl("essentially constant", conditionMessage(e), fixed = TRUE)) NULL else stop(e)
    })
  if (is.null(tt)) return(na_row)
  tibble::tibble(
    estimate = unname(tt$estimate[1] - tt$estimate[2]),
    lo95 = tt$conf.int[1],
    hi95 = tt$conf.int[2],
    n1 = n1,
    n2 = n2
  )
}

# Summarises a vector of draws into a mean plus equal-tailed bounds per level.
summarise_draws <- function(x, levels) {
  out <- tibble::tibble(mean = mean(x))
  for (level in levels) {
    probs <- tail_probs(level)
    tag <- level_tag(level)
    bounds <- stats::quantile(x, probs, names = FALSE)
    out[[paste0("lo", tag)]] <- bounds[1]
    out[[paste0("hi", tag)]] <- bounds[2]
  }
  out
}

# Multiplying draws per link (not the point estimates) keeps the chain interval
# honest about each link's uncertainty. The seed makes reruns identical.
chain_probability <- function(link_counts, draws = wc_params()$prob_draws,
                              seed = wc_params()$seed) {
  per_link <- withr::with_seed(
    seed,
    purrr::map2(link_counts$hits, link_counts$n, link_draws, draws = draws)
  )
  chain <- purrr::reduce(per_link, `*`)
  summarise_draws(chain, wc_params()$cred_levels)
}

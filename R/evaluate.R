# Generic chain evaluator. Test types plug in through the two registries; this
# file knows nothing about weather or markets.

# Season-years are named for the January they contain, so from July onward the
# "current" season is the one that ends next year.
season_rollover_month <- 7L
# Width of the lift interval; 80% matches the first credible level reported.
lift_level <- 0.80

# Later tasks register an entry by editing the list literal; the empty named
# list keeps names() well-defined for read_chain() until then.
wc_test_registry <- function() {
  list(weather_anomaly = test_weather_anomaly,
       revenue_change = test_revenue_change,
       filing_mentions = test_filing_mentions,
       abnormal_return = test_abnormal_return)
}

# One plain-language statement of each test's hit rule, built from the same
# constants the tests use so the report cannot drift from the code. Keyed by
# test name; a test without a note shows none rather than a wrong one.
wc_method_notes <- function() {
  p <- wc_params()
  window_rule <- sprintf(paste0("its own mean in non-episode years within %d years of the ",
                                "evaluated year (that year excluded; at least %d such years, ",
                                "else not evaluable)"),
                         p$baseline_window_years, p$min_baseline_years)
  list(
    weather_anomaly = sprintf(paste0(
      "Seasonal mean temperature over the states of the listed regions (every month ",
      "observed, or the season is not scored), against the fixed %d-%d regional normal ",
      "for the same months. Hit: the departure is beyond the threshold (default %g deg F) ",
      "in the expected direction."),
      p$normal_period[1], p$normal_period[2], weather_default_threshold),
    revenue_change = sprintf(paste0(
      "Winter-quarter year-over-year revenue growth per company. The winter quarter is the ",
      "~3-month fiscal quarter covering at least %d days of Dec-Feb; a fiscal Q4 the filer ",
      "never reports is derived as annual minus nine-month revenue; the quarter and its ",
      "prior-year quarter come from the same filing where one reports both. Each company's ",
      "growth is compared with %s; deviations are averaged over companies per year. ",
      "Hit: the mean deviation is in the expected direction."),
      winter_min_overlap_days, window_rule),
    filing_mentions = sprintf(paste0(
      "Term matches per %s words in the winter-quarter 10-Q/10-K plus the earnings press ",
      "release, leaving out boilerplate (a matched sentence that recurs in %d or more ",
      "season-years of the company's filings). Each company's rate is compared with %s; ",
      "deviations are averaged over companies per year. Hit: the mean rate is above baseline."),
      format(words_per_rate, big.mark = ","), boilerplate_min_years, window_rule),
    abnormal_return = sprintf(paste0(
      "Earnings-window abnormal log return (stock minus benchmark), averaged over companies; ",
      "the baseline is %g (no excess return). Hit: the mean has the expected sign and ",
      "|mean| > %g x its standard deviation, estimated from the %d trading days before the ",
      "window. The forecast-window return is shown for context and does not decide the hit."),
      ar_baseline, p$ar_z, p$ar_estimation_days)
  )
}

wc_trigger_registry <- function() {
  list(enso_episode = trigger_enso_episode)
}

default_current_season_year <- function(today = Sys.Date()) {
  year <- as.integer(format(today, "%Y"))
  month <- as.integer(format(today, "%m"))
  if (month >= season_rollover_month) year + 1L else year
}

build_ctx <- function(ctx_overrides) {
  ctx <- list(
    cache_dir = wc_params()$cache_dir,
    refresh = FALSE,
    current_season_year = default_current_season_year(),
    episodes = NULL
  )
  utils::modifyList(ctx, ctx_overrides)
}

# Missing data is never a miss: in the current season it may still arrive
# (pending); in a past season it never will (not_evaluable).
hit_status <- function(hit, season_year, current_season_year) {
  dplyr::case_when(
    isTRUE_vec(hit) ~ "hit",
    isFALSE_vec(hit) ~ "miss",
    season_year == current_season_year ~ "pending",
    TRUE ~ "not_evaluable"
  )
}
isTRUE_vec <- function(x) !is.na(x) & x
isFALSE_vec <- function(x) !is.na(x) & !x

# Years the test returned no row for are joined in with hit NA, so a ticker
# with no early data yields not_evaluable years rather than silently shorter
# tallies.
run_link_test <- function(link, years, ctx, upstream_held, registry) {
  # A test's error names its params; prefix the link so a chain with several
  # links of one test type says which one is wrong.
  res <- tryCatch(
    registry[[link$test]](link$params, years, ctx),
    error = function(e) stop(sprintf("link '%s': %s", link$id, conditionMessage(e)),
                             call. = FALSE))
  tibble::tibble(season_year = years) |>
    dplyr::left_join(
      dplyr::select(res, season_year, value, baseline, deviation, hit,
                    source_ref, detail),
      by = "season_year"
    ) |>
    dplyr::mutate(
      upstream_held = upstream_held,
      status = hit_status(hit, season_year, ctx$current_season_year)
    )
}

count_tally <- function(table, rows) {
  counted <- table[rows & table$status %in% c("hit", "miss"), ]
  list(hits = sum(counted$status == "hit"), n = nrow(counted))
}

# Conditional minus base-rate, drawn from the same Beta posteriors the report
# shows, under the shared seed so reruns match.
lift_summary <- function(cond, base) {
  diff <- withr::with_seed(wc_params()$seed, {
    link_draws(cond$hits, cond$n, wc_params()$prob_draws) -
      link_draws(base$hits, base$n, wc_params()$prob_draws)
  })
  summarise_draws(diff, lift_level)
}

# "present" has no sign of its own, so it is judged as a positive effect.
expected_sign <- function(expect) if (identical(expect, "negative")) -1 else 1

# TRUE when the verdict and the Welch statistics tell different stories.
# An unavailable CI cannot contradict anything.
verdict_flag <- function(verdict, effect, expect) {
  if (is.na(effect$lo95) || is.na(effect$hi95)) return(FALSE)
  # Flip to the expected direction so one rule covers both signs.
  lo <- if (expected_sign(expect) > 0) effect$lo95 else -effect$hi95
  if (verdict == "held") return(lo <= 0)
  if (verdict == "broke") return(lo > 0)
  FALSE
}

# Median year of the scored conditional and base-rate years. When they sit
# further apart than the baseline window, the lift may be an era effect (a
# secular trend) rather than the upstream step, so the report flags it.
era_gap <- function(table, window = wc_params()$baseline_window_years) {
  scored <- table$status %in% c("hit", "miss")
  med <- function(rows) {
    y <- table$season_year[rows & scored]
    if (length(y) == 0L) NA_real_ else stats::median(y)
  }
  cond <- med(table$upstream_held)
  base <- med(!table$upstream_held)
  tibble::tibble(cond_median_year = cond, base_median_year = base,
                 flagged = !is.na(cond) && !is.na(base) && abs(cond - base) > window)
}

link_verdict_or_pending <- function(table, cond) {
  upstream_status <- table$status[table$upstream_held]
  if (length(upstream_status) > 0L && all(upstream_status == "pending")) {
    return("pending")
  }
  link_verdict(cond$hits, cond$n)
}

evaluate_link <- function(link, years, ctx, upstream_held, registry, is_episode) {
  table <- run_link_test(link, years, ctx, upstream_held, registry)
  cond <- count_tally(table, table$upstream_held)
  base <- count_tally(table, !table$upstream_held)
  effect <- welch_effect(table$deviation[table$upstream_held],
                         table$deviation[!table$upstream_held])
  verdict <- link_verdict_or_pending(table, cond)
  list(
    id = link$id, claim = link$claim, test = link$test, params = link$params,
    method_note = wc_method_notes()[[link$test]] %||% NA_character_,
    table = table,
    conditional = beta_posterior(cond$hits, cond$n),
    base_rate = beta_posterior(base$hits, base$n),
    # The conditional years that were trigger episodes, so a reader can see
    # how much of the tally comes from the episodes themselves.
    conditional_episodes = count_tally(table, table$upstream_held & is_episode),
    lift = lift_summary(cond, base),
    end_to_end = NULL,
    verdict = verdict,
    effect = effect,
    flag = verdict_flag(verdict, effect, link$params$expect),
    era = era_gap(table)
  )
}

e2e_open <- "open"
e2e_miss <- "miss"
e2e_unresolved <- "unresolved"

# Only an open episode moves: a hit keeps it open, a miss resolves it, and
# pending / not_evaluable leaves it unresolved for this and every later link.
advance_e2e_state <- function(state, status) {
  dplyr::case_when(
    state != e2e_open ~ state,
    status == "hit" ~ e2e_open,
    status == "miss" ~ e2e_miss,
    TRUE ~ e2e_unresolved
  )
}

# The cache files this run read, with NOAA's release stamp where one is known.
data_vintage <- function() {
  files <- cache_log_files()
  is_climdiv <- files$source == climdiv_source &
    startsWith(files$file, paste0(climdiv_cache_key, cache_sep))
  files$release <- NA_character_
  files$release[is_climdiv] <- vapply(files$path[is_climdiv], climdiv_release_stamp,
                                      character(1), USE.NAMES = FALSE)
  files[, c("source", "file", "fetch_date", "release")]
}

# Versions of the packages actually loaded for this run, read from the
# session rather than renv.lock, so the record holds wherever R was started.
loaded_package_versions <- function() {
  pkgs <- sort(loadedNamespaces())
  rlang::set_names(vapply(pkgs, function(p) as.character(utils::packageVersion(p)),
                          character(1)), pkgs)
}

run_metadata <- function(chain, current_season_year) {
  list(
    time = Sys.time(),
    data_vintage = data_vintage(),
    # The report's current-episode panel needs the season the run treated as now.
    current_season_year = current_season_year,
    params = wc_params(),
    chain_file = attr(chain, "path") %||% NA_character_,
    r_version = R.version.string,
    package_versions = loaded_package_versions()
  )
}

evaluate_chain <- function(chain, ctx_overrides = list(),
                           registry = wc_test_registry(),
                           triggers = wc_trigger_registry()) {
  ctx <- build_ctx(ctx_overrides)
  # The data-vintage table lists only what this run read.
  cache_log_reset()
  last_year <- if (is.na(chain$years$to)) ctx$current_season_year else chain$years$to
  years <- seq.int(chain$years$from, last_year)

  # The trigger runs first: every link test sees its episodes for baselines.
  episodes <- triggers[[chain$trigger$type]](chain$trigger$params, years, ctx)
  ctx$episodes <- episodes
  is_episode <- tibble::tibble(season_year = years) |>
    dplyr::left_join(episodes, by = "season_year") |>
    dplyr::pull(is_episode) |>
    tidyr::replace_na(FALSE)

  # Denominator for end-to-end: only observed episodes; provisional ones may
  # still change, so they are not counted either way.
  observed_episode <- is_episode & years %in%
    episodes$season_year[episodes$status == "observed"]

  links <- list()
  upstream_held <- is_episode
  # Per episode, the story so far: "open" while every link has hit, "miss"
  # once a link missed, "unresolved" once a link could not be scored before
  # any miss. An unresolved episode is not a failure of the chain, so it is
  # left out of the end-to-end denominator (reported separately).
  e2e_state <- rep(e2e_open, length(years))
  for (link in chain$links) {
    res <- evaluate_link(link, years, ctx, upstream_held, registry, is_episode)
    e2e_state <- advance_e2e_state(e2e_state, res$table$status)
    res$end_to_end <- tibble::tibble(
      hits = sum(e2e_state == e2e_open & observed_episode),
      n = sum(e2e_state %in% c(e2e_open, e2e_miss) & observed_episode),
      n_episodes = sum(observed_episode))
    # A link that did not hit (including NA) hands nothing downstream.
    upstream_held <- res$table$status == "hit"
    res$table <- dplyr::mutate(res$table, is_episode = is_episode, .after = season_year)
    res$table <- dplyr::select(res$table, season_year, is_episode, upstream_held,
                               value, baseline, deviation, hit, status,
                               source_ref, detail)
    links[[length(links) + 1L]] <- res
  }
  names(links) <- purrr::map_chr(links, "id")

  counts <- purrr::map_dfr(links, ~ dplyr::select(.x$conditional, hits, n))
  chain_prob <- dplyr::mutate(
    chain_probability(counts),
    observed_end_to_end = list(links[[length(links)]]$end_to_end)
  )

  list(chain = chain, episodes = episodes, links = links,
       chain_prob = chain_prob, run_meta = run_metadata(chain, ctx$current_season_year))
}

# Fixed analysis parameters live here so no function body carries a magic
# number. Changing a value here changes the whole pipeline.

# Plain comments (not roxygen): roxygen2 is not installed, so no Rd is built.
wc_params <- function() {
  list(
    # Beta(1, 1) is uniform: no prior opinion about a link's hit rate, so the
    # verdict rests on the data alone.
    prior = c(1, 1),
    # Two levels so the verdict is visible at a standard and a stricter bar.
    cred_levels = c(0.80, 0.95),
    # Below 3 evaluable years a majority is not meaningful (2 of 2 is too easy),
    # so such links are reported as too_few rather than judged.
    min_evaluable = 3L,
    # Enough draws that 95% interval endpoints are stable across runs.
    prob_draws = 10000L,
    # Fixed seed so re-running the same chain reproduces identical draws.
    seed = 20261211L,
    # Baseline window for "normal" years, so anomalies share one reference.
    normal_period = c(1991L, 2020L),
    cache_dir = "data/raw",
    output_root = "outputs",
    # The SEC User-Agent is read from this env var so contact details are never
    # hard-coded or committed.
    sec_ua_env = "WC_SEC_USER_AGENT",
    default_first_year = 1951L,
    earnings_8k_max_days = 75L,
    ar_estimation_days = 250L,
    ar_z = 1.96,
    # Company baselines use only non-episode years within this many years of
    # the evaluated one: over a ~30-year span, secular trends (growth, filing
    # length, disclosure habits) otherwise masquerade as episode effects.
    baseline_window_years = 10L,
    # Fewer normal years than this inside the window is no baseline at all, so
    # the year is not evaluable rather than judged against one or two points.
    min_baseline_years = 3L
  )
}

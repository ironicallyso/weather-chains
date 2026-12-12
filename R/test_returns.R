# Link test: did the stocks underperform a benchmark, and when? Abnormal return
# (AR) = cumulative log return of the ticker minus the benchmark's, measured
# around the CPC forecast date and, separately, around the earnings release.
# Only the earnings window decides the hit: that is the "surprise".

default_benchmark_fallback <- "SPY"
forecast_window_name <- "forecast"
earnings_window_name <- "earnings"
# Abnormal return already nets out the benchmark, so "normal" is no excess
# return at all rather than a fitted per-company mean.
ar_baseline <- 0

# Day 0 is the first trading day on or after the event; a window [a, b] covers
# trading days a..b relative to it. Returns the AR and the standard deviation of
# the daily AR over the estimation sample ending the day before the window.
window_ar <- function(prices, event_date, window, n_est) {
  na_result <- list(ar = NA_real_, sd = NA_real_)
  if (is.na(event_date)) return(na_result)
  i0 <- which(prices$date >= event_date)[1]
  if (is.na(i0)) return(na_result)
  a <- window[1]
  b <- window[2]
  start <- i0 + a - 1L
  # The first estimation return needs the price one day earlier still.
  first_needed <- start - n_est
  if (first_needed < 1L || i0 + b > nrow(prices)) return(na_result)

  cum <- prices$log_ticker - prices$log_bench
  daily <- diff(cum[first_needed:start])
  list(ar = cum[i0 + b] - cum[start], sd = stats::sd(daily))
}

# Ticker and benchmark aligned on shared trading days, in log prices.
align_prices <- function(ticker_prices, bench_prices) {
  ticker_prices |>
    dplyr::inner_join(bench_prices, by = "date", suffix = c("_ticker", "_bench")) |>
    dplyr::transmute(date, log_ticker = log(adjusted_ticker), log_bench = log(adjusted_bench)) |>
    dplyr::arrange(date)
}

# The benchmark covers the event and its estimation sample, or the fallback
# stands in for both (an index that did not exist yet cannot be the yardstick).
window_ar_with_benchmark <- function(ticker_prices, benchmarks, event_date, window, n_est) {
  for (name in names(benchmarks)) {
    res <- window_ar(align_prices(ticker_prices, benchmarks[[name]]),
                     event_date, window, n_est)
    if (!is.na(res$ar)) return(c(res, list(benchmark = name)))
  }
  c(res, list(benchmark = names(benchmarks)[1]))
}

# Significant when the move exceeds ar_z standard errors of an L-day window.
ar_significant <- function(ar, sd, window_days) {
  abs(ar) > wc_params()$ar_z * sd * sqrt(window_days)
}

window_length <- function(window) window[2] - window[1] + 1L

# The advisory's URL when the events file gives one, else its date.
advisory_ref <- function(sources, year, date) {
  src <- sources[[as.character(year)]]
  if (is.null(src) || is.na(src) || !nzchar(src)) as.character(date) else src
}

ticker_returns <- function(ticker, years, params, forecast_dates, forecast_sources,
                           benchmarks, ctx) {
  cik <- cik_or_null(ticker, ctx)
  if (is.null(cik)) return(NULL)
  filings <- list_filings(cik, refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  candidates <- quarter_candidates(filings)
  prices <- fetch_prices(ticker, refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  n_est <- wc_params()$ar_estimation_days
  windows <- params$windows

  purrr::map(years, function(y) {
    k <- winter_earnings_8k(filings, candidates, y)$k
    fc_date <- unname(forecast_dates[as.character(y)])
    fc <- window_ar_with_benchmark(prices, benchmarks, fc_date,
                                   windows[[forecast_window_name]], n_est)
    if (nrow(k) == 0L) {
      # The in-progress episode may have a forecast but no earnings yet: show
      # what has data. With neither, the year is absent for this ticker.
      if (is.na(fc$ar)) return(NULL)
      return(tibble::tibble(
        ticker = ticker, season_year = as.integer(y),
        ar_forecast = fc$ar, ar_earnings = NA_real_, significant = NA,
        earnings_date = as.Date(NA), forecast_date = fc_date,
        benchmark_earnings = NA_character_, benchmark_forecast = fc$benchmark,
        var_earnings = NA_real_,
        # One advisory per season, so no ticker prefix: the year's refs dedupe.
        source_ref = sprintf("CPC advisory %s", advisory_ref(forecast_sources, y, fc_date))))
    }
    earn_date <- k$filing_date[1]
    earn <- window_ar_with_benchmark(prices, benchmarks, earn_date,
                                     windows[[earnings_window_name]], n_est)
    tibble::tibble(
      ticker = ticker, season_year = as.integer(y),
      ar_forecast = fc$ar, ar_earnings = earn$ar,
      significant = ar_significant(earn$ar, earn$sd, window_length(windows[[earnings_window_name]])),
      earnings_date = earn_date, forecast_date = fc_date,
      benchmark_earnings = earn$benchmark, benchmark_forecast = fc$benchmark,
      # Variance of the L-day window AR under iid daily AR, for the mean's sd.
      var_earnings = earn$sd^2 * window_length(windows[[earnings_window_name]]),
      source_ref = sprintf("%s 8-K %s filed %s", ticker, k$accession[1], earn_date))
  }) |> dplyr::bind_rows()
}

# One row per season-year with at least one ticker earnings event.
summarise_year <- function(rows, expect) {
  z <- wc_params()$ar_z
  scored <- rows[!is.na(rows$ar_earnings) & !is.na(rows$var_earnings), ]
  k <- nrow(scored)
  value <- if (k > 0L) mean(scored$ar_earnings) else NA_real_
  # The mean of k tickers has variance mean(var_i) / k, treating them as independent.
  mean_sd <- if (k > 0L) sqrt(mean(scored$var_earnings) / k) else NA_real_
  hit <- if (k > 0L) {
    sign(value) == expected_sign(expect) && abs(value) > z * mean_sd
  } else NA
  detail_cols <- c("ticker", "ar_forecast", "ar_earnings", "significant",
                   "earnings_date", "forecast_date", "benchmark_earnings",
                   "benchmark_forecast")
  tibble::tibble(season_year = rows$season_year[1], value = value, baseline = ar_baseline,
                 deviation = value - ar_baseline, hit = hit,
                 source_ref = paste(unique(rows$source_ref), collapse = "; "),
                 detail = list(rows[, detail_cols]))
}

test_abnormal_return <- function(params, years, ctx) {
  benchmark_names <- unique(c(params$benchmark,
                              params$benchmark_fallback %||% default_benchmark_fallback))
  benchmarks <- rlang::set_names(
    purrr::map(benchmark_names, \(b) fetch_prices(b, refresh = ctx$refresh,
                                                  cache_dir = ctx$cache_dir)),
    benchmark_names)

  events <- read_enso_events(ctx$enso_events_path %||% enso_events_default_path())
  forecast_dates <- rlang::set_names(events$first_advisory_date, events$season_year)
  # A year absent from the events file has no forecast date: NA, not an error.
  forecast_dates <- forecast_dates[!duplicated(names(forecast_dates))]
  forecast_sources <- as.list(rlang::set_names(events$source_url, events$season_year))
  forecast_sources <- forecast_sources[!duplicated(names(forecast_sources))]
  forecast_dates <- rlang::set_names(
    forecast_dates[as.character(years)], as.character(years))

  per_ticker <- purrr::map(params$tickers,
                           \(t) ticker_returns(t, years, params, forecast_dates, forecast_sources, benchmarks, ctx)) |>
    dplyr::bind_rows()
  if (nrow(per_ticker) == 0L) return(empty_link_result())

  per_ticker |>
    dplyr::group_split(season_year) |>
    purrr::map(\(rows) summarise_year(rows, params$expect)) |>
    dplyr::bind_rows() |>
    dplyr::arrange(season_year)
}

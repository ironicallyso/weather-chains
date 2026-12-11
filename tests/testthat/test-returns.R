# Synthetic world: ticker T has a quiet random walk (low noise) and falls by
# drop_size on every earnings date; the benchmark is flat, so AR = ticker return.
drop_size <- 0.10
# Absolute slack for noise accumulated over a window of a few days.
ar_tol <- 0.02
expect_near <- function(x, target) expect_lt(max(abs(x - target)), ar_tol)
noise_sd <- 0.002
price_start <- "2012-01-02"
price_end <- "2018-12-31"
# Same Wednesday-ish dates every year keep the arithmetic simple; all are weekdays.
earnings_dates <- c("2015-03-11", "2016-03-10", "2017-03-09")
forecast_drop <- 0.05
advisory_2016 <- "2015-09-02"

weekdays_between <- function(from, to) {
  d <- seq(as.Date(from), as.Date(to), by = "day")
  d[!format(d, "%u") %in% c("6", "7")]
}

# Ticker prices: noise every day, plus a drop on each listed date.
ticker_series <- function(drops = c(earnings_dates), size = drop_size,
                          extra = tibble::tibble(date = as.Date(character()), size = numeric())) {
  dates <- weekdays_between(price_start, price_end)
  withr::with_seed(42, ret <- stats::rnorm(length(dates), 0, noise_sd))
  ret[dates %in% as.Date(drops)] <- ret[dates %in% as.Date(drops)] + log(1 - size)
  ret[dates %in% extra$date] <- ret[dates %in% extra$date] + log(1 - extra$size)
  tibble::tibble(date = dates, adjusted = 100 * exp(cumsum(ret)))
}

flat_series <- function(from = price_start) {
  tibble::tibble(date = weekdays_between(from, price_end), adjusted = 100)
}

returns_filings <- function() {
  row <- function(form, filed, report, accn, items = NA_character_) {
    tibble::tibble(form = form, filing_date = as.Date(filed), report_date = as.Date(report),
                   accession = accn, primary_doc = "main.htm", items = items,
                   url = paste0("https://example.test/", accn))
  }
  purrr::map2(2015:2017, earnings_dates, function(y, k) {
    dplyr::bind_rows(
      row("10-Q", paste0(y, "-03-25"), paste0(y, "-02-28"), paste0("q", y)),
      row("8-K", k, paste0(y, "-02-28"), paste0("k", y), items = "2.02,9.01"))
  }) |> dplyr::bind_rows()
}

mock_returns <- function(ticker = ticker_series(), bench = list(XRT = flat_series(), SPY = flat_series()),
                         env = parent.frame()) {
  testthat::local_mocked_bindings(
    ticker_cik = function(t, ...) {
      if (t == "T") "0000000123"
      else stop(sprintf("No SEC CIK found for ticker '%s'", t), call. = FALSE)
    },
    list_filings = function(cik, ...) returns_filings(),
    fetch_prices = function(t, ...) if (t == "T") ticker else bench[[t]],
    .env = env)
}

returns_ctx <- function(events, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("season_year,first_advisory_date,status_note,source_url", events), path)
  list(cache_dir = withr::local_tempdir(.local_envir = env), refresh = FALSE,
       current_season_year = 2030L, enso_events_path = path, episodes = NULL)
}

returns_params <- list(tickers = "T", benchmark = "XRT", expect = "negative",
                       windows = list(forecast = c(-1, 5), earnings = c(-1, 3)))

test_that("an earnings drop gives AR near log(0.9), significant, and a hit", {
  mock_returns()
  res <- test_abnormal_return(returns_params, 2015:2017, returns_ctx(character()))
  expect_equal(res$season_year, 2015:2017)
  expect_near(res$value, log(1 - drop_size))
  expect_equal(res$deviation, res$value)
  expect_equal(res$baseline, rep(0, 3))
  expect_true(all(res$hit))
  d <- res$detail[[1]]
  expect_named(d[1:6], c("ticker", "ar_forecast", "ar_earnings", "significant",
                         "earnings_date", "forecast_date"))
  expect_true(d$significant)
  expect_equal(d$earnings_date, as.Date(earnings_dates[1]))
})

test_that("the same drop is not a hit when the expectation is positive", {
  mock_returns()
  p <- modifyList(returns_params, list(expect = "positive"))
  res <- test_abnormal_return(p, 2016L, returns_ctx(character()))
  expect_false(res$hit)
})

test_that("a year without an advisory date has NA forecast AR but an earnings AR", {
  mock_returns(ticker_series(extra = tibble::tibble(date = as.Date(advisory_2016),
                                                    size = forecast_drop)))
  ctx <- returns_ctx(c(paste0("2016,", advisory_2016, ",el_nino_strong,x"),
                       "2017,,el_nino_strong,x"))
  res <- test_abnormal_return(returns_params, 2016:2017, ctx)
  d16 <- res$detail[[1]]
  d17 <- res$detail[[2]]
  expect_near(d16$ar_forecast, log(1 - forecast_drop))
  expect_equal(d16$forecast_date, as.Date(advisory_2016))
  expect_true(is.na(d17$ar_forecast))
  expect_true(is.na(d17$forecast_date))
  expect_near(d17$ar_earnings, log(1 - drop_size))
  expect_true(res$hit[2])
})

test_that("a year with no earnings 8-K is absent, and no event at all is empty", {
  mock_returns()
  res <- test_abnormal_return(returns_params, 2015:2018, returns_ctx(character()))
  expect_equal(res$season_year, 2015:2017)
  none <- test_abnormal_return(modifyList(returns_params, list(tickers = "UNKNOWN")),
                               2016L, returns_ctx(character()))
  expect_equal(nrow(none), 0L)
})

test_that("a year with a forecast but no earnings yet emits a forecast-only row", {
  # 2018 has a late advisory (inside price data) but no earnings 8-K.
  advisory_2018 <- "2017-09-06"
  mock_returns(ticker_series(extra = tibble::tibble(date = as.Date(advisory_2018),
                                                    size = forecast_drop)))
  ctx <- returns_ctx(paste0("2018,", advisory_2018, ",el_nino_strong,https://cpc.test/adv"))
  res <- test_abnormal_return(returns_params, 2017:2018, ctx)
  expect_equal(res$season_year, 2017:2018)
  expect_true(is.na(res$value[2]))
  expect_true(is.na(res$deviation[2]))
  expect_true(is.na(res$hit[2]))
  expect_equal(res$baseline[2], 0)
  d <- res$detail[[2]]
  expect_near(d$ar_forecast, log(1 - forecast_drop))
  expect_true(is.na(d$ar_earnings))
  expect_true(is.na(d$earnings_date))
  expect_match(res$source_ref[2], "https://cpc.test/adv", fixed = TRUE)
  # A year with neither event stays absent.
  none <- test_abnormal_return(returns_params, 2018L, returns_ctx(character()))
  expect_equal(nrow(none), 0L)
})

test_that("too little price history before the event gives NA AR, not a miss", {
  late <- ticker_series()[ticker_series()$date >= as.Date("2015-03-01"), ]
  mock_returns(late)
  res <- test_abnormal_return(returns_params, 2015:2016, returns_ctx(character()))
  expect_true(is.na(res$value[1]))
  expect_true(is.na(res$hit[1]))
  expect_near(res$value[2], log(1 - drop_size))
})

test_that("dates before the benchmark's first price use the fallback benchmark", {
  mock_returns(bench = list(XRT = flat_series("2015-01-01"), SPY = flat_series()))
  res <- test_abnormal_return(returns_params, 2015:2016, returns_ctx(character()))
  expect_equal(res$detail[[1]]$benchmark_earnings, "SPY")
  expect_equal(res$detail[[2]]$benchmark_earnings, "XRT")
  expect_near(res$value, log(1 - drop_size))
})

test_that("fetch_prices falls back to Stooq with a message when Yahoo fails", {
  stooq <- tibble::tibble(date = as.Date("2020-01-01") + 0:2, adjusted = c(10, 11, 12))
  testthat::local_mocked_bindings(
    fetch_yahoo_prices = function(ticker, from) stop("yahoo is down"),
    fetch_stooq_prices = function(ticker, from) stooq)
  dir <- withr::local_tempdir()
  expect_message(res <- fetch_prices("ZZZ", cache_dir = dir), "stooq")
  expect_equal(res$adjusted, stooq$adjusted)
  expect_true(any(grepl("^ZZZ__.*\\.csv$", list.files(file.path(dir, "prices")))))
  # Second call reads the cache: no fetch, no message.
  expect_no_message(fetch_prices("ZZZ", cache_dir = dir))
})

test_that("fetch_prices uses Yahoo when it works", {
  yahoo <- tibble::tibble(date = as.Date("2020-01-01") + 0:2, adjusted = c(1, 2, 3))
  testthat::local_mocked_bindings(
    fetch_yahoo_prices = function(ticker, from) yahoo,
    fetch_stooq_prices = function(ticker, from) stop("should not be called"))
  expect_message(res <- fetch_prices("YYY", cache_dir = withr::local_tempdir()), "yahoo")
  expect_equal(res$adjusted, yahoo$adjusted)
})

test_that("abnormal_return is registered", {
  expect_true("abnormal_return" %in% names(wc_test_registry()))
})

test_that("read_enso_events turns a blank advisory date into NA and parses dates", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("season_year,first_advisory_date,status_note,source_url",
               "1998,,el_nino_strong,", "2016,2015-03-05,el_nino_strong,x"), path)
  ev <- read_enso_events(path)
  expect_s3_class(ev$first_advisory_date, "Date")
  expect_equal(ev$first_advisory_date, as.Date(c(NA, "2015-03-05")))
})

# Synthetic world (winter quarters Dec 1 - end Feb; revenue in USD):
#   A: 2002=100 2003=110 2004=110 2005=121 2006=108.9   (2002-2003 manual only)
#   B: 2004=200 2005=220 2006=187                       (no data before 2004)
# Growth A: 2003 +.10, 2004 0, 2005 +.10, 2006 -.10.  B: 2005 +.10, 2006 -.15.
# Episodes: only 2006. Non-episode years: 2003, 2004, 2005, 2007.
# Baseline excludes the evaluated year:
#   A 2003 = mean(0,.10) = .05      dev  .05
#   A 2004 = mean(.10,.10) = .10    dev -.10
#   A 2005 = mean(.10,0) = .05      dev  .05
#   A 2006 = mean(.10,0,.10)=.06667 dev -.16667
#   B 2005 = none -> NA             dev NA
#   B 2006 = .10                    dev -.25
# Per year (value, baseline, deviation = means over tickers):
#   2005: value .10, baseline .05 (B NA dropped), deviation .05
#   2006: value -.125, baseline .083333, deviation -.208333

winter_row <- function(season_year, val, tag = "Revenues", accn = NULL,
                       filed = as.Date("2030-01-01")) {
  tibble::tibble(tag = tag, start = as.Date(paste0(season_year - 1, "-12-01")),
                 end = as.Date(paste0(season_year, "-03-01")) - 1, val = val,
                 form = "10-Q", filed = filed,
                 accn = accn %||% paste0("acc-", season_year))
}

mock_sec <- function(env = parent.frame()) {
  facts <- list(
    CIKA = purrr::map2(2004:2006, c(110, 121, 108.9), winter_row) |> dplyr::bind_rows(),
    CIKB = purrr::map2(2004:2006, c(200, 220, 187), winter_row) |>
      dplyr::bind_rows() |> dplyr::mutate(accn = paste0("b-", accn)))
  testthat::local_mocked_bindings(
    ticker_cik = function(ticker, ...) {
      if (ticker %in% c("A", "B")) paste0("CIK", ticker)
      else stop(sprintf("No SEC CIK found for ticker '%s'", ticker), call. = FALSE)
    },
    fetch_companyfacts = function(cik, ...) facts[[cik]],
    .env = env)
}

revenue_ctx <- function(env = parent.frame()) {
  manual <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("ticker,period_start,period_end,revenue_usd,method,source_url",
               "A,2001-12-01,2002-02-28,100,text-extracted,http://x/2002",
               "A,2002-12-01,2003-02-28,110,text-extracted,http://x/2003",
               # Overlaps the XBRL 2004 quarter, so XBRL must win.
               "A,2003-12-01,2004-02-29,999,text-extracted,http://x/2004"), manual)
  list(cache_dir = withr::local_tempdir(.local_envir = env), refresh = FALSE,
       current_season_year = 2008L, manual_revenue_path = manual,
       episodes = tibble::tibble(season_year = 2002:2008, is_episode = 2002:2008 == 2006L))
}

revenue_params <- list(tickers = c("A", "B", "NOPE"), expect = "negative")

test_that("revenue_change averages per-ticker deviations and drops empty years", {
  mock_sec()
  res <- test_revenue_change(revenue_params, 2002:2008, revenue_ctx())
  expect_equal(res$season_year, 2003:2006)  # 2002 no prior; 2007+ no data
  r <- function(y) res[res$season_year == y, ]
  expect_equal(r(2003)$deviation, 0.05)
  expect_equal(r(2004)$deviation, -0.10)
  expect_equal(r(2005)$value, 0.10)
  expect_equal(r(2005)$baseline, 0.05)
  expect_equal(r(2005)$deviation, 0.05)
  expect_equal(r(2006)$value, -0.125)
  expect_equal(r(2006)$baseline, (0.2 / 3 + 0.10) / 2)
  expect_equal(r(2006)$deviation, (-0.5 / 3 - 0.25) / 2)
  expect_equal(res$hit, c(FALSE, TRUE, FALSE, TRUE))
  expect_type(res$season_year, "integer")
})

test_that("years before B's data use ticker A only; unknown ticker is absent", {
  mock_sec()
  res <- test_revenue_change(revenue_params, 2002:2008, revenue_ctx())
  expect_equal(res$detail[[1]]$ticker, "A")
  expect_setequal(res$detail[[4]]$ticker, c("A", "B"))
  expect_equal(res$detail[[3]]$baseline[res$detail[[3]]$ticker == "B"], NA_real_)
})

test_that("manual rows fill pre-XBRL years and XBRL wins on overlap", {
  mock_sec()
  res <- test_revenue_change(revenue_params, 2002:2008, revenue_ctx())
  d2003 <- res$detail[[which(res$season_year == 2003)]]
  expect_equal(d2003$method, "text-extracted")
  expect_match(res$source_ref[1], "http://x/2003", fixed = TRUE)
  d2004 <- res$detail[[which(res$season_year == 2004)]]
  expect_equal(d2004$method, "xbrl")
  # 2004 growth is 110/110 - 1 = 0, not 999-based.
  expect_equal(d2004$growth, 0)
  expect_match(res$source_ref[res$season_year == 2004], "acc-2004")
})

test_that("positive expectation flips the hit direction", {
  mock_sec()
  res <- test_revenue_change(list(tickers = "A", expect = "positive"),
                             2003:2006, revenue_ctx())
  expect_equal(res$hit, c(TRUE, FALSE, TRUE, FALSE))
})

test_that("hit is NA when no baseline exists", {
  mock_sec()
  ctx <- revenue_ctx()
  ctx$episodes <- tibble::tibble(season_year = 2002:2008, is_episode = NA)
  res <- test_revenue_change(list(tickers = "A", expect = "negative"), 2003:2006, ctx)
  expect_true(all(is.na(res$hit)))
  expect_true(all(is.na(res$baseline)))
})

test_that("clean_revenue_facts: tag priority, latest filing, derived Q4", {
  q <- function(tag, val, filed, accn = "x")
    tibble::tibble(tag = tag, start = as.Date("2024-01-01"), end = as.Date("2024-03-31"),
                   val = val, form = "10-Q", filed = as.Date(filed), accn = accn)
  facts <- dplyr::bind_rows(
    q("Revenues", 1, "2024-05-01"),
    q("RevenueFromContractWithCustomerExcludingAssessedTax", 5, "2024-05-01", "old"),
    q("RevenueFromContractWithCustomerExcludingAssessedTax", 7, "2025-05-01", "new"))
  out <- clean_revenue_facts(facts)
  expect_equal(nrow(out), 1L)
  expect_equal(out$val, 7)
  expect_equal(out$source_ref, "new")

  # BURL-like year: FY Feb 1 2023 - Jan 31 2024; no Q4 reported, only 9M + FY.
  fy <- function(end, val, accn)
    tibble::tibble(tag = "Revenues", start = as.Date("2023-02-01"), end = as.Date(end),
                   val = val, form = "10-K", filed = as.Date("2024-03-20"), accn = accn)
  cleaned <- clean_revenue_facts(dplyr::bind_rows(fy("2023-10-31", 700, "nine"),
                                                  fy("2024-01-31", 1000, "annual")))
  derived <- dplyr::filter(cleaned, method == "xbrl-derived")
  expect_equal(nrow(derived), 1L)
  expect_equal(derived$start, as.Date("2023-11-01"))
  expect_equal(derived$end, as.Date("2024-01-31"))
  expect_equal(derived$val, 300)
  expect_equal(derived$method, "xbrl-derived")
  expect_equal(derived$source_ref, "nine; annual")
  expect_equal(nrow(winter_quarter(combine_revenue(cleaned, empty_periods()), 2024L)), 1L)
})

test_that("find_revenue_candidates finds revenue lines with numbers", {
  out <- find_revenue_candidates("Net sales  $ 1,234.5  $ 1,100.0\nOther\nTotal revenues")
  expect_equal(nrow(out), 1L)
  expect_equal(out$numbers[[1]], c(1234.5, 1100.0))
})

test_that("a manual Q4 row survives an XBRL annual period with the same end", {
  xbrl <- tibble::tibble(start = as.Date("2023-02-01"), end = as.Date("2024-01-31"),
                         val = 1000, method = "xbrl", source_ref = "annual")
  manual <- tibble::tibble(start = as.Date("2023-11-01"), end = as.Date("2024-01-31"),
                           val = 300, method = "text-extracted", source_ref = "http://x/q4")
  out <- combine_revenue(xbrl, manual)
  expect_equal(nrow(out), 1L)
  expect_equal(out$method, "text-extracted")
})

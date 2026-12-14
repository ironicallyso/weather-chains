# Baseline arithmetic in these fixtures uses one or two normal years; the
# minimum-years rule (I3) is tested on its own in test-aggregate.R.
local_wc_params(min_baseline_years = 1L)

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
  # Same period, three filings: tag priority collapses only within a filing, so
  # the restated and original values both stay available for pairing.
  expect_equal(nrow(out), 3L)
  expect_equal(out$val[out$source_ref == "new"], 7)
  expect_equal(out$val[out$source_ref == "old"], 5)
  expect_equal(out$val[out$source_ref == "x"], 1)
  same <- clean_revenue_facts(dplyr::bind_rows(
    q("Revenues", 1, "2024-05-01", "same"),
    q("RevenueFromContractWithCustomerExcludingAssessedTax", 5, "2024-05-01", "same")))
  expect_equal(same$val, 5)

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
  expect_equal(derived$source_ref, "annual")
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

# Like-for-like pairing. Filing F05 reports 2005=120 and 2004=100. Later filing
# F06 restates 2005 to 110 and reports 2006=130 (no 2004). Hand-computed:
#   2005: pair in F05      -> 120/100 - 1 = .20  (latest-value would give .10)
#   2006: pair in F06      -> 130/110 - 1 = .1818182
#   2004 cur only in F05 and no prior -> absent
like_ctx <- function(manual_lines, env = parent.frame()) {
  manual <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("ticker,period_start,period_end,revenue_usd,method,source_url", manual_lines), manual)
  list(cache_dir = withr::local_tempdir(.local_envir = env), refresh = FALSE,
       current_season_year = 2008L, manual_revenue_path = manual,
       episodes = tibble::tibble(season_year = 2004:2007, is_episode = FALSE))
}

test_that("XBRL growth pairs a quarter with its prior year from the same accn", {
  facts <- dplyr::bind_rows(
    winter_row(2005, 120, accn = "F05", filed = as.Date("2006-03-01")),
    winter_row(2004, 100, accn = "F05", filed = as.Date("2006-03-01")),
    winter_row(2006, 130, accn = "F06", filed = as.Date("2007-03-01")),
    winter_row(2005, 110, accn = "F06", filed = as.Date("2007-03-01")))
  local_mocked_bindings(ticker_cik = function(...) "CIKC",
                        fetch_companyfacts = function(...) facts)
  g <- ticker_growth("C", 2004:2006, like_ctx(character()))
  expect_equal(g$season_year, 2005:2006)
  expect_equal(g$growth, c(120 / 100 - 1, 130 / 110 - 1))
  expect_equal(g$prior_basis, c("same-filing", "same-filing"))
  expect_equal(g$source_url, c("F05", "F06"))
})

test_that("manual growth pairs within the same source_url, restated comparative ignored", {
  local_mocked_bindings(ticker_cik = function(...) stop("No SEC CIK found for ticker 'M'"))
  # F05 reports 2005 as originally filed (120); F06 restates it to 110. The
  # 2005 growth must use F05, the only source that also reports 2004.
  manual <- c("M,2004-12-01,2005-02-28,120,text-extracted,http://f05",
              "M,2003-12-01,2004-02-29,100,text-extracted,http://f05",
              "M,2005-12-01,2006-02-28,130,text-extracted,http://f06",
              "M,2004-12-01,2005-02-28,110,text-extracted,http://f06")
  g <- ticker_growth("M", 2005:2006, like_ctx(manual))
  expect_equal(g$growth, c(120 / 100 - 1, 130 / 110 - 1))
  expect_equal(g$method, c("text-extracted", "text-extracted"))
  expect_equal(g$prior_basis, c("same-filing", "same-filing"))
})

test_that("cross-filing fallback when no filing reports both quarters", {
  facts <- dplyr::bind_rows(
    winter_row(2005, 120, accn = "FX", filed = as.Date("2006-03-01")),
    winter_row(2004, 100, accn = "FY", filed = as.Date("2005-03-01")))
  local_mocked_bindings(ticker_cik = function(...) "CIKD",
                        fetch_companyfacts = function(...) facts)
  g <- ticker_growth("D", 2005, like_ctx(character()))
  expect_equal(g$growth, 0.2)
  expect_equal(g$prior_basis, "cross-filing")
  expect_equal(g$source_url, "FX; FY")
  # The summary row exposes the basis in detail.
  res <- test_revenue_change(list(tickers = "D", expect = "negative"), 2005,
                             utils::modifyList(like_ctx(character()),
                                               list(episodes = tibble::tibble(season_year = 2005L, is_episode = TRUE))))
  expect_equal(res$detail[[1]]$prior_basis, "cross-filing")
})

# Derived Q4 (FY Feb 1 - Jan 31, Q4 = Nov 1 - Jan 31). Vintages:
#   10-Ks:  A1 (filed 2024-03) FY2022=900,  FY2023=1000
#           A2 (filed 2025-03) FY2023=1010 (restated), FY2024=1100
#   9M:     Q0 (2022-12) FY2022=650; Q1 (2023-12) FY2023=700
#           Q2 (2024-12) FY2023=705 (restated comparative) and FY2024=780
# One row per 10-K x fiscal year, 9M taken from the earliest filing:
#   A1: FY2023 1000-700=300, FY2022 900-650=250
#   A2: FY2023 1010-700=310, FY2024 1100-780=320
fy_row <- function(start, end, val, accn, filed, form = "10-K")
  tibble::tibble(tag = "Revenues", start = as.Date(start), end = as.Date(end), val = val,
                 form = form, filed = as.Date(filed), accn = accn)
derived_facts <- function() {
  dplyr::bind_rows(
    fy_row("2022-02-01", "2023-01-31", 900, "A1", "2024-03-20"),
    fy_row("2023-02-01", "2024-01-31", 1000, "A1", "2024-03-20"),
    fy_row("2023-02-01", "2024-01-31", 1010, "A2", "2025-03-20"),
    fy_row("2024-02-01", "2025-01-31", 1100, "A2", "2025-03-20"),
    fy_row("2022-02-01", "2022-10-31", 650, "Q0", "2022-12-10", "10-Q"),
    fy_row("2023-02-01", "2023-10-31", 700, "Q1", "2023-12-10", "10-Q"),
    fy_row("2023-02-01", "2023-10-31", 705, "Q2", "2024-12-10", "10-Q"),
    fy_row("2024-02-01", "2024-10-31", 780, "Q2", "2024-12-10", "10-Q"))
}

test_that("derived Q4 is one row per 10-K, using the earliest 9M filing", {
  d <- clean_revenue_facts(derived_facts()) |> dplyr::filter(method == "xbrl-derived")
  expect_equal(nrow(d), 4L)
  v <- \(accn, end) d$val[d$source_ref == accn & d$end == as.Date(end)]
  expect_equal(v("A1", "2024-01-31"), 300)
  expect_equal(v("A1", "2023-01-31"), 250)
  expect_equal(v("A2", "2024-01-31"), 310)
  expect_equal(v("A2", "2025-01-31"), 320)
  expect_equal(d$recency[d$source_ref == "A2"][1], as.Date("2025-03-20"))
  expect_equal(d$source_ref_9m[d$source_ref == "A2" & d$end == as.Date("2024-01-31")], "Q1")
  expect_equal(d$source_ref_9m[d$source_ref == "A2" & d$end == as.Date("2025-01-31")], "Q2")
})

test_that("derived-Q4 growth pairs within one 10-K and is labelled derived", {
  local_mocked_bindings(ticker_cik = function(...) "CIKQ",
                        fetch_companyfacts = function(...) derived_facts())
  g <- ticker_growth("Q", 2024:2025, like_ctx(character()))
  # 2024: A1 holds Q4 FY2023 (300) and FY2022 (250); A2 lacks FY2022.
  # 2025: A2 holds Q4 FY2024 (320) and FY2023 (310).
  expect_equal(g$growth, c(300 / 250 - 1, 320 / 310 - 1))
  expect_equal(g$prior_basis, c("same-filing-derived", "same-filing-derived"))
  # Both filings behind each derived value are listed (9M from the earliest filing).
  expect_equal(g$source_url, c("A1 (FY) - Q1 (9M); A1 (FY) - Q0 (9M)",
                               "A2 (FY) - Q2 (9M); A2 (FY) - Q1 (9M)"))
  expect_equal(g$method, c("xbrl-derived", "xbrl-derived"))
})

test_that("XBRL class is preferred over a manual pair for a period both cover", {
  # XBRL F reports 2005=120 only; manual M reports 2005=999 and 2004=100.
  facts <- winter_row(2005, 120, accn = "F", filed = as.Date("2006-03-01"))
  local_mocked_bindings(ticker_cik = function(...) "CIKX",
                        fetch_companyfacts = function(...) facts)
  manual <- c("X,2004-12-01,2005-02-28,999,text-extracted,http://m",
              "X,2003-12-01,2004-02-29,100,text-extracted,http://m")
  g <- ticker_growth("X", 2005, like_ctx(manual))
  expect_equal(g$method, "xbrl")
  expect_equal(g$growth, 120 / 100 - 1)  # not the manual pair's 9.99
  expect_equal(g$prior_basis, "cross-filing")
})

test_that("same-filing-derived needs both paired rows derived", {
  # A reports FY2023 (derived Q4 = 1000-700 = 300) and a standalone prior Q4 (250).
  facts <- dplyr::bind_rows(
    fy_row("2023-02-01", "2024-01-31", 1000, "A", "2024-03-20"),
    fy_row("2023-02-01", "2023-10-31", 700, "Q1", "2023-12-10", "10-Q"),
    fy_row("2022-11-01", "2023-01-31", 250, "A", "2024-03-20"))
  local_mocked_bindings(ticker_cik = function(...) "CIKZ",
                        fetch_companyfacts = function(...) facts)
  g <- ticker_growth("Z", 2024, like_ctx(character()))
  expect_equal(g$growth, 300 / 250 - 1)
  expect_equal(g$prior_basis, "same-filing")
})

test_that("utility revenue tags are fetched and ranked from one shared list (I2)", {
  q <- function(tag, val, accn = "x")
    tibble::tibble(tag = tag, start = as.Date("2015-01-01"), end = as.Date("2015-03-31"),
                   val = val, form = "10-Q", filed = as.Date("2015-05-01"), accn = accn)
  # ATO 2009-2020 reports only the regulated-and-unregulated tag.
  ato <- q("RegulatedAndUnregulatedOperatingRevenue", 900)
  expect_equal(clean_revenue_facts(ato)$val, 900)
  # Within one filing the ASC 606 tag outranks the utility tags, which
  # outrank the legacy sales tags.
  both <- dplyr::bind_rows(q("SalesRevenueNet", 1), q("OperatingRevenue", 2),
                           q("RegulatedOperatingRevenue", 3),
                           q("RevenueFromContractWithCustomerExcludingAssessedTax", 4))
  expect_equal(clean_revenue_facts(both)$val, 4)
  expect_equal(clean_revenue_facts(both[1:3, ])$val, 3)
  expect_equal(revenue_tags_default[1:3],
               c("RevenueFromContractWithCustomerExcludingAssessedTax", "Revenues",
                 "RegulatedAndUnregulatedOperatingRevenue"))
})

test_that("params$revenue_tags overrides the default tag list for fetch and ranking (I2)", {
  seen <- new.env()
  facts <- dplyr::bind_rows(
    winter_row(2005, 100, tag = "CustomTag"), winter_row(2006, 110, tag = "CustomTag"),
    winter_row(2005, 1, tag = "Revenues", accn = "acc-2005"),
    winter_row(2006, 9, tag = "Revenues", accn = "acc-2006"))
  local_mocked_bindings(
    ticker_cik = function(ticker, ...) "CIKC",
    fetch_companyfacts = function(cik, ..., tags) {
      seen$tags <- tags
      facts[facts$tag %in% tags, ]
    })
  ctx <- revenue_ctx()
  ctx$manual_revenue_path <- withr::local_tempfile(fileext = ".csv")
  writeLines("ticker,period_start,period_end,revenue_usd,method,source_url", ctx$manual_revenue_path)
  res <- test_revenue_change(list(tickers = "C", expect = "negative",
                                  revenue_tags = list("CustomTag")), 2006L, ctx)
  expect_equal(seen$tags, "CustomTag")
  expect_equal(res$value, 0.10)
  test_revenue_change(list(tickers = "C", expect = "negative"), 2006L, ctx)
  expect_equal(seen$tags, revenue_tags_default)
})

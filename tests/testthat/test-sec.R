fixture_dir <- normalizePath(testthat::test_path("fixtures"))
fixture <- function(f) file.path(fixture_dir, f)

# Serves fixtures instead of the network and counts calls.
mock_sec <- function(env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0
  withr::local_envvar(WC_SEC_USER_AGENT = "test agent test@example.com", .local_envir = env)
  testthat::local_mocked_bindings(
    sec_http_get = function(url, dest, ua) {
      calls$n <- calls$n + 1
      src <- if (grepl("-001", url)) "submissions_page_sample.json"
             else if (grepl("companyfacts", url)) "companyfacts_sample.json"
             else "submissions_sample.json"
      file.copy(fixture(src), dest, overwrite = TRUE)
    }, .env = env)
  calls
}

test_that("missing User-Agent errors before any HTTP call", {
  withr::local_envvar(WC_SEC_USER_AGENT = "")
  calls <- new.env(); calls$n <- 0
  local_mocked_bindings(sec_http_get = function(url, dest, ua) calls$n <- calls$n + 1)
  expect_error(sec_get_json("https://data.sec.gov/x", "t", "k"), "WC_SEC_USER_AGENT")
  expect_equal(calls$n, 0)
})

test_that("User-Agent is required even when a cached copy exists", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "t"))
  file.copy(fixture("submissions_sample.json"), file.path(d, "t", "k__2024-01-01.json"))
  withr::local_envvar(WC_SEC_USER_AGENT = "")
  calls <- new.env(); calls$n <- 0
  local_mocked_bindings(sec_http_get = function(url, dest, ua) calls$n <- calls$n + 1)
  expect_error(sec_get_json("https://data.sec.gov/x", "t", "k", cache_dir = d),
               "WC_SEC_USER_AGENT")
  expect_equal(calls$n, 0)
})

test_that("refresh and cache_dir reach the fetch", {
  d <- withr::local_tempdir()
  calls <- mock_sec()
  list_filings("0001050797", cache_dir = d)
  expect_equal(calls$n, 2)
  list_filings("0001050797", cache_dir = d)
  expect_equal(calls$n, 2)
  list_filings("0001050797", refresh = TRUE, cache_dir = d)
  expect_equal(calls$n, 4)
})

test_that("list_filings parses forms, dates, items and pages", {
  withr::local_dir(withr::local_tempdir())
  calls <- mock_sec()
  f <- list_filings("0001050797")
  expect_equal(f$form, c("10-K", "8-K", "10-K"))
  expect_equal(f$filing_date[1], as.Date("2024-02-08"))
  expect_true(is.na(f$report_date[2]))
  expect_equal(f$items[2], "2.02,9.01")
  expect_equal(f$url[1], paste0("https://www.sec.gov/Archives/edgar/data/1050797/",
                                "000105079724000010/colm-20231231.htm"))
  expect_equal(calls$n, 2)
})

test_that("filings_block gives NA url when a filing has no primary document", {
  # Pre-2001 filings list an empty primaryDocument; the url must be NA so the
  # full-submission .txt fallback is used rather than a ".../NA" 404.
  b <- list(form = list("10-K"), filingDate = list("1998-08-28"),
            reportDate = list("1998-05-31"), accessionNumber = list("0001047469-98-020269"),
            primaryDocument = list(""), items = list(""))
  f <- filings_block(b, "0000000001")
  expect_true(is.na(f$primary_doc))
  expect_true(is.na(f$url))
})

test_that("fetch_companyfacts keeps USD duration revenue tags only", {
  withr::local_dir(withr::local_tempdir())
  mock_sec()
  x <- fetch_companyfacts("0001050797")
  expect_setequal(x$tag, c("Revenues", "SalesRevenueNet"))
  expect_equal(nrow(x), 3)
  expect_s3_class(x$end, "Date")
})

test_that("fetch_companyfacts returns typed empty tibble without revenue tags", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(WC_SEC_USER_AGENT = "ua")
  local_mocked_bindings(sec_http_get = function(url, dest, ua) writeLines('{"facts":{"us-gaap":{}}}', dest))
  x <- fetch_companyfacts("0000000001")
  expect_equal(nrow(x), 0)
  expect_named(x, c("tag", "start", "end", "val", "form", "filed", "accn"))
})

test_that("a failed fetch falls back to the cached copy with a warning", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(WC_SEC_USER_AGENT = "ua")
  local_mocked_bindings(sec_http_get = function(url, dest, ua) file.copy(fixture("submissions_sample.json"), dest))
  sec_get_json("https://data.sec.gov/x", "t", "k")
  local_mocked_bindings(sec_http_get = function(url, dest, ua) stop("HTTP 429"))
  expect_warning(r <- sec_get_json("https://data.sec.gov/x", "t", "k", refresh = TRUE),
                 "cached copy")
  expect_equal(r$cik, "1050797")
})

test_that("filing_text_key is safe for the cache", {
  k <- filing_text_key("https://www.sec.gov/Archives/edgar/data/1/000105079724000010/a_b.htm")
  expect_false(grepl("/|__", k))
  expect_match(k, "000105079724000010")
})

test_that("winter_quarter picks the greatest overlap", {
  p <- tibble::tibble(start = as.Date(c("2015-10-01", "2016-01-01")),
                      end = as.Date(c("2015-12-31", "2016-03-31")))
  expect_equal(winter_quarter(p, 2016)$start, as.Date("2016-01-01"))
  r <- tibble::tibble(start = as.Date(c("2015-11-01", "2016-02-01")),
                      end = as.Date(c("2016-01-31", "2016-04-30")))
  expect_equal(winter_quarter(r, 2016)$start, as.Date("2015-11-01"))
})

test_that("winter_quarter ignores non-quarter periods, ties go earlier, none gives 0 rows", {
  p <- tibble::tibble(start = as.Date(c("2015-07-01", "2015-12-01")),
                      end = as.Date(c("2015-12-31", "2016-02-29")))
  expect_equal(winter_quarter(p, 2016)$start, as.Date("2015-12-01"))
  expect_equal(nrow(winter_quarter(p[0, ], 2016)), 0)
  expect_equal(nrow(winter_quarter(p, 2005)), 0)
})

test_that("an Oct-Dec quarter alone is not the winter quarter (C1)", {
  # 31 winter days is under winter_min_overlap_days, so no quarter qualifies
  # and the season stays not_evaluable / pending instead of using autumn.
  p <- tibble::tibble(start = as.Date("2017-10-01"), end = as.Date("2017-12-31"))
  expect_equal(nrow(winter_quarter(p, 2018)), 0L)
  # A Nov-Jan quarter covers 62 winter days and still counts.
  q <- tibble::tibble(start = as.Date("2017-11-01"), end = as.Date("2018-01-31"))
  expect_equal(nrow(winter_quarter(q, 2018)), 1L)
})

test_that("filing texts are immutable: a cached copy is reused, never re-fetched (I10)", {
  dir <- withr::local_tempdir()
  withr::local_envvar(WC_SEC_USER_AGENT = "ua")
  url <- "https://www.sec.gov/Archives/edgar/data/1/000000000124000001/doc.htm"
  calls <- 0
  local_mocked_bindings(sec_http_get = function(url, dest, ua) {
    calls <<- calls + 1
    writeLines("<p>filed text</p>", dest)
  })
  expect_equal(fetch_filing_text(url, cache_dir = dir), "filed text")
  expect_equal(fetch_filing_text(url, cache_dir = dir), "filed text")
  expect_equal(calls, 1)
  # There is no refresh switch to pass.
  expect_false("refresh" %in% names(formals(fetch_filing_text)))
})

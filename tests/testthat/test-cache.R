test_that("first call fetches, second call reuses the cached copy", {
  dir <- withr::local_tempdir()
  calls <- 0
  fetch <- function(dest) {
    calls <<- calls + 1
    writeLines("payload", dest)
  }
  first <- cache_fetch("oni", "table", fetch, ext = "txt", cache_dir = dir)
  second <- cache_fetch("oni", "table", fetch, ext = "txt", cache_dir = dir)
  expect_equal(calls, 1)
  expect_equal(first, second)
  expect_true(file.exists(first))
  expect_match(basename(first), "^table__\\d{4}-\\d{2}-\\d{2}\\.txt$")
})

test_that("refresh with a failing fetch warns and returns the cached copy", {
  dir <- withr::local_tempdir()
  old <- cache_fetch("sec", "tickers", function(dest) writeLines("ok", dest),
                     cache_dir = dir)
  failing <- function(dest) stop("HTTP 403")
  expect_warning(
    out <- cache_fetch("sec", "tickers", failing, refresh = TRUE, cache_dir = dir),
    "fetch failed, using cached copy"
  )
  expect_equal(out, old)
  # The failed attempt must not leave a temp file behind in the source dir.
  expect_equal(list.files(file.path(dir, "sec")), basename(old))
})

test_that("a failing fetch with no cached copy errors naming source and key", {
  dir <- withr::local_tempdir()
  expect_error(
    cache_fetch("oni", "table", function(dest) stop("offline"), cache_dir = dir),
    "oni/table"
  )
  expect_length(list.files(file.path(dir, "oni"), all.files = TRUE, no.. = TRUE), 0)
})

test_that("an empty download counts as a failed fetch and is not kept", {
  dir <- withr::local_tempdir()
  expect_error(
    cache_fetch("prices", "AAPL", function(dest) file.create(dest),
                cache_dir = dir),
    "prices/AAPL"
  )
  expect_length(list.files(file.path(dir, "prices"), all.files = TRUE, no.. = TRUE), 0)
})

test_that("the newest dated file wins over older ones", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(cache_today = function() as.Date("2026-01-01"),
                        .package = "weatherchains")
  old <- cache_fetch("noaa", "nclimdiv", function(dest) writeLines("old", dest),
                     cache_dir = dir)
  local_mocked_bindings(cache_today = function() as.Date("2026-06-01"),
                        .package = "weatherchains")
  new <- cache_fetch("noaa", "nclimdiv", function(dest) writeLines("new", dest),
                     refresh = TRUE, cache_dir = dir)
  expect_match(basename(new), "2026-06-01")
  fetch_never <- function(dest) stop("should not be called")
  expect_equal(
    cache_fetch("noaa", "nclimdiv", fetch_never, cache_dir = dir),
    new
  )
  expect_true(file.exists(old))
})

test_that("keys sharing a prefix do not match each other", {
  dir <- withr::local_tempdir()
  cache_fetch("oni", "table_extra", function(dest) writeLines("x", dest),
              cache_dir = dir)
  expect_error(
    cache_fetch("oni", "table", function(dest) stop("offline"), cache_dir = dir),
    "oni/table"
  )
})

test_that("cache_fetch logs every file it hands out, with the fetch date (I7)", {
  dir <- withr::local_tempdir()
  cache_log_reset()
  local_mocked_bindings(cache_today = function() as.Date("2026-12-01"))
  a <- cache_fetch("oni", "table", function(dest) writeLines("x", dest), cache_dir = dir)
  cache_fetch("oni", "table", function(dest) stop("not called"), cache_dir = dir)
  b <- cache_fetch("sec", "CIK1", function(dest) writeLines("y", dest), ext = "json",
                   cache_dir = dir)
  log <- cache_log_files()
  expect_equal(log$path, c(a, b))
  expect_equal(log$source, c("oni", "sec"))
  expect_equal(log$file, c("table__2026-12-01.txt", "CIK1__2026-12-01.json"))
  expect_equal(log$fetch_date, as.Date(c("2026-12-01", "2026-12-01")))
  cache_log_reset()
  expect_equal(nrow(cache_log_files()), 0L)
})

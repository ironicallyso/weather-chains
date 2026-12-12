fixture <- test_path("fixtures", "climdiv_sample.txt")
# Fixture years 2001-2003 are flat, so the normal is exact and the 2004
# anomaly is known by construction (see climdiv_sample.txt).
fixture_normal <- c(2001L, 2003L)
warm_deviation <- 2
fixture_years <- 2000:2006
fixture_rows <- 13L  # 2 states x 6 years + 1 national row
months_per_year <- 12L
# 2 states x Jan-Nov of 2005 carry the sentinel.
fixture_sentinels <- 22L

# Fixture stands in for the NOAA download so tests never touch the network.
mock_climdiv <- function(drop = NULL, env = parent.frame()) {
  data <- parse_climdiv(fixture)
  if (!is.null(drop)) data <- dplyr::filter(data, !drop(data))
  testthat::local_mocked_bindings(fetch_climdiv_tavg = function(...) data,
                                  .env = env)
}

# The fixture states form their own regions so the test does not depend on
# the real regions.csv.
fixture_regions <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c("region,state_code,state_name",
               "pair,001,Alabama", "pair,002,Arizona",
               "solo,001,Alabama"), path)
  path
}

weather_ctx <- function(env = parent.frame()) {
  list(current_season_year = 2006L,
       cache_dir = withr::local_tempdir(.local_envir = env),
       refresh = FALSE, regions_path = fixture_regions(env))
}

weather_params <- function(...) {
  utils::modifyList(
    list(regions = "pair", months = c(12L, 1L, 2L), expect = "positive",
         normal_period = fixture_normal), list(...))
}

test_that("parse_climdiv returns long rows with sentinel as NA", {
  d <- parse_climdiv(fixture)
  expect_named(d, c("state_code", "element", "year", "month", "value"))
  expect_equal(nrow(d), months_per_year * fixture_rows)
  expect_type(d$year, "integer")
  expect_type(d$month, "integer")
  expect_type(d$state_code, "character")
  expect_equal(d$state_code[1], "001")
  expect_equal(sum(is.na(d$value)), fixture_sentinels)
  expect_false(any(d$value == -99.9, na.rm = TRUE))
})

test_that("newest_climdiv_file picks the latest dated tmpcst file", {
  html <- paste0('<a href="climdiv-tmpcst-v1.0.0-20261107">x</a>',
                 '<a href="climdiv-tmpcst-v1.0.0-20261207">x</a>',
                 '<a href="climdiv-tmpmst-v1.0.0-20261299">x</a>')
  expect_equal(newest_climdiv_file(html), "climdiv-tmpcst-v1.0.0-20261207")
  expect_error(newest_climdiv_file("<html></html>"), "tmpcst")
})

test_that("warm winter gives deviation +2 and a hit when expecting positive", {
  mock_climdiv()
  res <- test_weather_anomaly(weather_params(), fixture_years, weather_ctx())
  expect_named(res, c("season_year", "value", "baseline", "deviation", "hit",
                      "source_ref", "detail"))
  r <- res[res$season_year == 2004L, ]
  expect_equal(r$value, 17)
  expect_equal(r$baseline, 15)
  expect_equal(r$deviation, warm_deviation)
  expect_true(r$hit)
  expect_equal(res$value[res$season_year == 2001L], 15)
})

test_that("hit follows expect and threshold", {
  mock_climdiv()
  pick <- function(p) test_weather_anomaly(p, 2004L, weather_ctx())$hit
  expect_false(pick(weather_params(expect = "negative")))
  expect_true(pick(weather_params(threshold = 1.5)))
  expect_false(pick(weather_params(threshold = 2.5)))
})

test_that("a season with only December observed is NA, never computed", {
  mock_climdiv()
  res <- test_weather_anomaly(weather_params(), fixture_years, weather_ctx())
  # 2005: Jan/Feb are sentinels. 2006: only Dec 2005 exists in the file.
  partial <- res$season_year %in% c(2005L, 2006L)
  expect_true(all(is.na(res$hit[partial])))
  expect_true(all(is.na(res$value[partial])))
  # 2000 has no preceding December in the data either.
  expect_true(is.na(res$hit[res$season_year == 2000L]))
})

test_that("a month missing in any one state makes the region season NA", {
  mock_climdiv(drop = function(d) d$state_code == "002" & d$year == 2004 &
                 d$month == 1)
  res <- test_weather_anomaly(weather_params(), 2004L, weather_ctx())
  expect_true(is.na(res$hit))
})

test_that("detail holds per-state values, and states are not double counted", {
  mock_climdiv()
  res <- test_weather_anomaly(weather_params(regions = c("pair", "solo")),
                              2004L, weather_ctx())
  d <- res$detail[[1]]
  expect_named(d, c("state_code", "state_name", "value"))
  expect_equal(d$state_code, c("001", "002"))
  expect_equal(d$value, c(24, 10))
  expect_equal(res$value, 17)
})

test_that("source_ref names the source file", {
  mock_climdiv()
  res <- test_weather_anomaly(weather_params(), 2004L, weather_ctx())
  expect_equal(res$source_ref, "climdiv/climdiv_sample.txt")
})

test_that("the NOAA release stamp is recorded beside the cache file and cited (I7)", {
  dir <- withr::local_tempdir()
  listing <- "<a>climdiv-tmpcst-v1.0.0-20261207</a>"
  local_mocked_bindings(cache_today = function() as.Date("2026-12-11"))
  local_mocked_bindings(
    req_perform = function(req, path = NULL, ...) {
      if (is.null(path)) structure(list(body = listing), class = "fake_resp")
      else file.copy(fixture, path, overwrite = TRUE)
    },
    resp_body_string = function(resp, ...) resp$body,
    .package = "httr2")
  tavg <- fetch_climdiv_tavg(cache_dir = dir)
  expect_true(file.exists(file.path(dir, "climdiv", "tmpcst-release__2026-12-11.txt")))
  expect_equal(attr(tavg, "release"), "20261207")
  expect_equal(climdiv_source_ref(tavg),
               "climdiv/tmpcst__2026-12-11.txt (NOAA release 20261207)")
  # A cache file without a sidecar has no known release, and says nothing.
  unlink(file.path(dir, "climdiv", "tmpcst-release__2026-12-11.txt"))
  expect_true(is.na(climdiv_release_stamp(file.path(dir, "climdiv", "tmpcst__2026-12-11.txt"))))
})

test_that("unknown region errors with its name", {
  mock_climdiv()
  expect_error(
    test_weather_anomaly(weather_params(regions = "atlantis"), 2004L,
                         weather_ctx()),
    "atlantis")
})

test_that("weather_anomaly is registered", {
  expect_true("weather_anomaly" %in% names(wc_test_registry()))
})

test_that("shipped regions.csv uses real state codes only", {
  r <- readr::read_csv(
    system.file("extdata/regions.csv", package = "weatherchains"),
    col_types = "ccc")
  expect_true(all(r$state_code %in% sprintf("%03d", 1:48)))
  expect_true(all(c("northeast", "midwest", "upper_midwest", "southeast",
                    "south_central", "west") %in% r$region))
})

test_that("months must be consecutive in calendar order, wrapping at December (I11)", {
  mock_climdiv()
  ok <- function(m) test_weather_anomaly(weather_params(months = m), 2004L, weather_ctx())
  expect_no_error(ok(c(12L, 1L, 2L)))
  expect_no_error(ok(c(1L, 2L)))
  expect_error(ok(c(1L, 12L, 2L)), "consecutive calendar months.*got 1, 12, 2")
  expect_error(ok(c(12L, 2L)), "consecutive")
  expect_error(ok(c(12L, 13L)), "consecutive")
})

test_that("a link test's error names the link (I11)", {
  mock_climdiv()
  chain <- structure(list(
    id = "c", title = "c", years = list(from = 2004L, to = 2004L),
    trigger = list(type = "t", params = list()),
    links = list(list(id = "warm_winter", claim = "x", test = "weather_anomaly",
                      params = weather_params(months = c(2L, 1L))))), class = "wc_chain")
  trig <- function(params, years, ctx) tibble::tibble(
    season_year = years, peak_oni = 0, is_episode = TRUE, status = "observed")
  ctx <- weather_ctx()
  expect_error(evaluate_chain(chain, ctx, triggers = list(t = trig)),
               "link 'warm_winter': weather_anomaly: params\\$months")
})

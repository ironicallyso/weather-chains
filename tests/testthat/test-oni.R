fixture <- test_path("fixtures", "oni_sample.txt")
min_oni_test <- 1.5

# Fixture stands in for the NOAA download so tests never touch the network.
mock_oni <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(fetch_oni = function(...) parse_oni(fixture),
                                  .env = env)
}

events_csv <- function(rows) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c("season_year,first_advisory_date,status_note,source_url", rows),
             path)
  path
}

test_that("parse_oni returns typed season/year/anom rows", {
  oni <- parse_oni(fixture)
  expect_gte(nrow(oni), 5)
  expect_named(oni, c("season", "year", "anom"))
  expect_type(oni$season, "character")
  expect_type(oni$year, "integer")
  expect_type(oni$anom, "double")
})

test_that("trigger flags episodes where target-season anom >= min_oni", {
  mock_oni()
  ctx <- list(current_season_year = 2099L, cache_dir = withr::local_tempdir(),
              refresh = FALSE)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2014:2017, ctx)
  expect_equal(res$season_year, 2014:2017)
  expect_equal(res$is_episode, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(res$status, rep("observed", 4))
  # Peak for 2016 spans JJA 2015 .. DJF 2016.
  expect_equal(res$peak_oni[res$season_year == 2016], 2.5)
  # Peak for 2015 includes JJA 2014 .. DJF 2015 (not the later 1.8/2.4).
  expect_equal(res$peak_oni[res$season_year == 2015], 0.6)
  # I6: the report's trigger table needs the deciding value and its source.
  expect_named(res, c("season_year", "target_oni", "peak_oni", "is_episode",
                      "status", "source_ref"))
  expect_equal(res$target_oni[res$season_year == 2016], 2.5)
  expect_equal(unique(res$source_ref), "oni/oni_sample.txt")
})

test_that("current year without target season is provisional via events CSV", {
  mock_oni()
  path <- events_csv("2018,,el_nino_strong,x")
  ctx <- list(current_season_year = 2018L, cache_dir = withr::local_tempdir(),
              refresh = FALSE, enso_events_path = path)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2017:2018, ctx)
  expect_equal(res$is_episode, c(FALSE, TRUE))
  expect_equal(res$status, c("observed", "provisional"))
  # The provisional call cites the curated events file as well as the ONI.
  expect_match(res$source_ref[2], "oni/oni_sample.txt; .*\\.csv \\(el_nino_strong, x\\)")
  expect_true(is.na(res$target_oni[2]))
})

test_that("a non-strong CSV note makes the provisional year FALSE", {
  mock_oni()
  path <- events_csv("2018,,watch,x")
  ctx <- list(current_season_year = 2018L, cache_dir = withr::local_tempdir(),
              refresh = FALSE, enso_events_path = path)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2018L, ctx)
  expect_false(res$is_episode)
  expect_equal(res$status, "provisional")
})

test_that("without a CSV row the latest observed season is compared", {
  mock_oni()
  path <- events_csv("2099,,el_nino_strong,x")
  ctx <- list(current_season_year = 2019L, cache_dir = withr::local_tempdir(),
              refresh = FALSE, enso_events_path = path)
  # 2019 has only OND 2018 (-0.9): below threshold.
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2019L, ctx)
  expect_false(res$is_episode)
  expect_equal(res$peak_oni, -0.9)
  expect_equal(res$status, "provisional")
})

test_that("current year with no observed seasons and no CSV row is NA", {
  mock_oni()
  path <- events_csv("2099,,el_nino_strong,x")
  ctx <- list(current_season_year = 2020L, cache_dir = withr::local_tempdir(),
              refresh = FALSE, enso_events_path = path)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2020L, ctx)
  expect_true(is.na(res$is_episode))
  expect_true(is.na(res$peak_oni))
})

test_that("a past year missing its target season is NA but observed", {
  mock_oni()
  ctx <- list(current_season_year = 2099L, cache_dir = withr::local_tempdir(),
              refresh = FALSE)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2018L, ctx)
  expect_true(is.na(res$is_episode))
  expect_equal(res$status, "observed")
})

test_that("enso_episode is registered", {
  expect_true("enso_episode" %in% names(wc_trigger_registry()))
})

test_that("default events path resolves to the shipped CSV and the trigger runs without an override", {
  mock_oni()
  expect_true(file.exists(enso_events_default_path()))
  ctx <- list(current_season_year = 2018L, cache_dir = withr::local_tempdir(),
              refresh = FALSE)
  res <- trigger_enso_episode(list(min_oni = min_oni_test, season = "DJF"),
                              2016L, ctx)
  expect_true(res$is_episode)
})

test_that("valid chain parses with defaults", {
  ch <- read_chain(test_path("fixtures/chain_valid.yaml"), known_tests = c("weather_anomaly","revenue_change"))
  expect_s3_class(ch, "wc_chain")
  expect_equal(ch$id, "test-chain")
  expect_length(ch$links, 2)
  expect_equal(ch$years$from, 1951L)
  expect_true(is.na(ch$years$to))
})
test_that("unknown test type is rejected with its link id", {
  expect_error(read_chain(test_path("fixtures/chain_bad_test.yaml"), known_tests = "weather_anomaly"),
               "link 'revenue_miss'.*unknown test 'nope'")
})
test_that("duplicate link ids and missing expect are rejected", {
  mk_link <- function(id, expect = TRUE) {
    list(id = id, claim = "c", test = "weather_anomaly",
         params = if (expect) list(expect = "positive") else list())
  }
  mk_chain <- function(links) {
    path <- withr::local_tempfile(fileext = ".yaml", .local_envir = parent.frame())
    yaml::write_yaml(list(id = "x", trigger = list(type = "oni_event"), links = links), path)
    path
  }
  dup <- mk_chain(list(mk_link("a"), mk_link("a")))
  expect_error(read_chain(dup, known_tests = "weather_anomaly"), "duplicate link id")
  noexp <- mk_chain(list(mk_link("a", expect = FALSE)))
  expect_error(read_chain(noexp, known_tests = "weather_anomaly"), "needs params\\$expect")
})

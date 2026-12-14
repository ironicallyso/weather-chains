fake_trigger <- function(params, years, ctx) tibble::tibble(
  season_year = 2001:2008, peak_oni = 0,
  is_episode = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE),
  status = c(rep("observed", 7), "provisional"))
fake_link <- function(hits, yrs = 2001:2008) function(params, years, ctx) tibble::tibble(
  season_year = yrs, value = 0, baseline = 0, deviation = ifelse(hits, 1, -1),
  hit = hits, source_ref = "x", detail = list(NULL))

link1_hits <- c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, NA)
link2_hits <- c(TRUE, FALSE, NA, TRUE, FALSE, FALSE, TRUE, NA)

fake_registry <- list(
  t1 = fake_link(link1_hits),
  t2 = fake_link(link2_hits),
  # Only has data from 2005, like a ticker listed late.
  t3 = fake_link(c(TRUE, FALSE, TRUE, NA), yrs = 2005:2008)
)
fake_triggers <- list(fake_trig = fake_trigger)

make_chain <- function(tests = c("t1", "t2")) {
  structure(
    list(id = "c", title = "c", years = list(from = 2001L, to = 2008L),
         trigger = list(type = "fake_trig", params = list()),
         links = lapply(seq_along(tests), function(i) list(
           id = paste0("l", i), claim = "claim", test = tests[i],
           params = list(expect = "positive")))),
    class = "wc_chain")
}
run_fake <- function(tests = c("t1", "t2")) {
  evaluate_chain(make_chain(tests), list(current_season_year = 2008L),
                 registry = fake_registry, triggers = fake_triggers)
}

test_that("conditional uses upstream-held years and excludes pending/not_evaluable", {
  res <- run_fake()
  l1 <- res$links$l1
  expect_equal(c(l1$conditional$hits, l1$conditional$n), c(3, 4))
  expect_equal(c(l1$base_rate$hits, l1$base_rate$n), c(1, 3))
  expect_equal(l1$verdict, "held")
  expect_equal(l1$table$status[l1$table$season_year == 2008], "pending")

  l2 <- res$links$l2
  expect_equal(c(l2$conditional$hits, l2$conditional$n), c(2, 4))
  expect_equal(l2$verdict, "broke")
  expect_equal(l2$table$status[l2$table$season_year == 2003], "not_evaluable")
  expect_equal(names(l1$lift), c("mean", "lo80", "hi80"))
})

test_that("end_to_end counts observed episodes where every link up to here hit", {
  l2 <- run_fake()$links$l2
  # Observed episodes 2001, 2002, 2003, 2007. 2003 is not_evaluable for l2,
  # but l1 already missed it, so it is a resolved miss and stays in n.
  expect_equal(c(l2$end_to_end$hits, l2$end_to_end$n, l2$end_to_end$n_episodes),
               c(2, 4, 4))
  expect_equal(run_fake()$chain_prob$observed_end_to_end[[1]], l2$end_to_end)
})

test_that("an episode unscored before any miss is unresolved, not a failure (I4)", {
  l3 <- run_fake(c("t1", "t2", "t3"))$links$l3
  # 2001: l1, l2 hit, l3 has no data -> unresolved. 2002: l2 miss. 2003: l1
  # miss. 2007: all hit. So 1 hit of 3 resolved, 4 episodes.
  expect_equal(c(l3$end_to_end$hits, l3$end_to_end$n, l3$end_to_end$n_episodes),
               c(1, 3, 4))
  expect_equal(advance_e2e_state(c("open", "open", "open", "miss", "unresolved"),
                                 c("hit", "miss", "not_evaluable", "hit", "hit")),
               c("open", "miss", "unresolved", "miss", "unresolved"))
})

test_that("conditional_episodes is the conditional tally restricted to episodes (I4)", {
  res <- run_fake()
  # l1 upstream = episodes: same as the conditional tally.
  expect_equal(res$links$l1$conditional_episodes, list(hits = 3L, n = 4L))
  # l2 upstream = l1 hits 2001, 2002, 2005, 2007; episodes among them 2001,
  # 2002, 2007 with l2 hit, miss, hit.
  expect_equal(res$links$l2$conditional_episodes, list(hits = 2L, n = 3L))
})

test_that("years with no rows from a test are not_evaluable and not counted", {
  l3 <- run_fake(c("t1", "t2", "t3"))$links$l3
  early <- l3$table$season_year <= 2004
  expect_true(all(l3$table$status[early] == "not_evaluable"))
  expect_true(all(is.na(l3$table$hit[early])))
  # Upstream (link 2) hits are 2001, 2004, 2007: only 2007 is in range.
  expect_equal(l3$conditional$n, 1)
})

test_that("verdict is pending when every upstream-held year is pending", {
  reg <- list(t1 = fake_link(c(NA, NA, NA, NA, NA, NA, NA, NA)))
  trig <- function(params, years, ctx) tibble::tibble(
    season_year = 2001:2008, peak_oni = 0,
    is_episode = c(rep(FALSE, 7), TRUE), status = "observed")
  chain <- make_chain("t1")
  chain$years$from <- 2008L
  res <- evaluate_chain(chain, list(current_season_year = 2008L),
                        registry = reg, triggers = list(fake_trig = trig))
  expect_equal(res$links$l1$verdict, "pending")
})

test_that("flag fires when verdict and effect disagree", {
  eff <- function(lo, hi) tibble::tibble(lo95 = lo, hi95 = hi)
  expect_true(verdict_flag("held", eff(-1, 2), "positive"))
  expect_false(verdict_flag("held", eff(1, 2), "positive"))
  expect_true(verdict_flag("held", eff(1, 2), "negative"))
  expect_false(verdict_flag("held", eff(-2, -1), "negative"))
  expect_true(verdict_flag("broke", eff(1, 2), "positive"))
  expect_false(verdict_flag("broke", eff(-1, 2), "positive"))
  expect_true(verdict_flag("broke", eff(-2, -1), "negative"))
  expect_true(verdict_flag("held", eff(-1, 2), "present"))
  expect_false(verdict_flag("held", eff(NA_real_, NA_real_), "positive"))
  expect_false(verdict_flag("too_few", eff(1, 2), "positive"))
})

test_that("current_season_year defaults roll over in July", {
  expect_equal(default_current_season_year(as.Date("2026-12-11")), 2027L)
  expect_equal(default_current_season_year(as.Date("2026-06-30")), 2026L)
})

test_that("run_meta records the chain path when present", {
  chain <- make_chain()
  attr(chain, "path") <- "x.yml"
  res <- evaluate_chain(chain, list(current_season_year = 2008L),
                        registry = fake_registry, triggers = fake_triggers)
  expect_equal(res$run_meta$chain_file, "x.yml")
  expect_true(is.na(run_fake()$run_meta$chain_file))
})

test_that("read_chain validates against the registry by default", {
  local_mocked_bindings(wc_test_registry = function() list(fake_test = identity))
  path <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: c", "trigger:", "  type: enso_episode", "links:",
               "  - id: a", "    claim: x", "    test: fake_test",
               "    params:", "      expect: positive"), path)
  chain <- read_chain(path)
  expect_equal(chain$links[[1]]$test, "fake_test")
  expect_equal(attr(chain, "path"), path)
})

test_that("era_gap flags conditional and base years further apart than the window (I3)", {
  tb <- function(yrs, up, status) tibble::tibble(season_year = yrs, upstream_held = up,
                                                 status = status)
  # Conditional years 2015-2017 vs base 1995-1997: medians 2016 vs 1996.
  far <- tb(c(1995:1997, 2015:2017), rep(c(FALSE, TRUE), each = 3), "hit")
  e <- era_gap(far, window = 10L)
  expect_equal(c(e$cond_median_year, e$base_median_year), c(2016, 1996))
  expect_true(e$flagged)
  near <- tb(c(2010:2012, 2015:2017), rep(c(FALSE, TRUE), each = 3), "miss")
  expect_false(era_gap(near, window = 10L)$flagged)
  # Unscored years do not count, and an empty side cannot be flagged.
  none <- tb(c(1995, 2016), c(FALSE, TRUE), c("not_evaluable", "hit"))
  expect_false(era_gap(none, window = 10L)$flagged)
  expect_true(is.na(era_gap(none, window = 10L)$base_median_year))
  expect_false(run_fake()$links$l1$era$flagged)
})

test_that("every registered test has a method note, carried on its link (I5)", {
  notes <- wc_method_notes()
  expect_setequal(names(notes), names(wc_test_registry()))
  expect_match(notes$weather_anomaly, "1991-2020")
  expect_match(notes$revenue_change, "within 10 years")
  expect_match(notes$filing_mentions, "10,000 words")
  expect_match(notes$filing_mentions, "3 or more")
  expect_match(notes$abnormal_return, "1.96")
  # A test with no note (the fakes here) gets NA, never another test's note.
  expect_true(is.na(run_fake()$links$l1$method_note))
})

test_that("run_meta lists the cache files this run read (I7)", {
  reg <- list(t1 = function(params, years, ctx) {
    cache_fetch("oni", "table", function(dest) writeLines("x", dest), cache_dir = ctx$cache_dir)
    fake_link(link1_hits)(params, years, ctx)
  })
  dir <- withr::local_tempdir()
  # A file read by an earlier run must not leak into this run's table.
  cache_log_add(file.path(dir, "old", "stale__2020-01-01.txt"))
  res <- evaluate_chain(make_chain("t1"), list(current_season_year = 2008L, cache_dir = dir),
                        registry = reg, triggers = fake_triggers)
  v <- res$run_meta$data_vintage
  expect_named(v, c("source", "file", "fetch_date", "release"))
  expect_equal(v$source, "oni")
  expect_match(v$file, "^table__")
  expect_true(is.na(v$release))
})

test_that("run_meta records loaded package versions from the session (I13)", {
  # Run from a folder with no renv.lock: versions must still be recorded.
  withr::local_dir(withr::local_tempdir())
  v <- run_fake()$run_meta$package_versions
  expect_true(all(c("dplyr", "tibble") %in% names(v)))
  expect_equal(v[["dplyr"]], as.character(utils::packageVersion("dplyr")))
})

test_that("beta posterior matches closed form", {
  b <- beta_posterior(3, 4)
  expect_equal(b$mean, 4/6)
  expect_equal(b$lo95, qbeta(0.025, 4, 2))
  expect_equal(b$hi80, qbeta(0.90, 4, 2))
})
test_that("verdict rule: strict majority and n >= 3", {
  expect_equal(link_verdict(2, 3), "held")
  expect_equal(link_verdict(2, 4), "broke")   # 2/4 is not a majority
  expect_equal(link_verdict(2, 2), "too_few")
  expect_equal(link_verdict(0, 0), "too_few")
})
test_that("welch_effect is NA with <2 per group", {
  expect_true(is.na(welch_effect(c(1), c(1, 2, 3))$estimate))
})
test_that("chain probability is a reproducible product of link posteriors", {
  lc <- tibble::tibble(hits = c(4, 3), n = c(5, 4))
  a <- chain_probability(lc); b <- chain_probability(lc)
  expect_equal(a, b)
  expect_equal(a$mean, (5/7) * (4/6), tolerance = 0.01)
})
test_that("welch_effect is NA, not an error, when both groups are constant", {
  r <- welch_effect(c(1, 1), c(-1, -1))
  expect_true(is.na(r$estimate))
  expect_equal(c(r$n1, r$n2), c(2L, 2L))
})

test_that("welch_effect is NA, not an error, for near-constant float groups (m5)", {
  # Not exactly equal, so the both_constant shortcut misses them, but t.test
  # still finds them essentially constant.
  r <- welch_effect(c(0.1, 0.1 + 1e-17, 0.1), c(0.2, 0.2, 0.2 + 5e-17))
  expect_true(is.na(r$estimate))
  expect_equal(c(r$n1, r$n2), c(3L, 3L))
})

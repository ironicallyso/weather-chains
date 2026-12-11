test_that("wc_params exposes the spec's fixed values", {
  p <- wc_params()
  expect_equal(p$prior, c(1, 1))
  expect_equal(p$cred_levels, c(0.80, 0.95))
  expect_identical(p$min_evaluable, 3L)
  expect_identical(p$sec_ua_env, "WC_SEC_USER_AGENT")
})

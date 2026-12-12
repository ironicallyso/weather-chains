g <- function(vals, yrs) rlang::set_names(vals, yrs)

test_that("baseline uses only normal years within the window (I3)", {
  # Normal years 1990 (value 100) and 2000, 2002, 2004 (values 1, 2, 3).
  growth <- g(c(100, 1, 2, 3, 50), c(1990, 2000, 2002, 2004, 2003))
  normal <- c(1990, 2000, 2002, 2004)
  # 2003 +/- 10 years excludes 1990, so the 100 cannot drag the baseline.
  expect_equal(leave_one_out_baseline(growth, 2003, normal, window = 10L, min_years = 3L), 2)
  # A wide window lets the old year in.
  expect_equal(leave_one_out_baseline(growth, 2003, normal, window = 30L, min_years = 3L),
               mean(c(100, 1, 2, 3)))
  # The evaluated year never sets its own normal.
  expect_true(is.na(leave_one_out_baseline(growth, 2002, normal, window = 10L, min_years = 3L)))
})

test_that("fewer than min_baseline_years usable normal years gives NA (I3)", {
  growth <- g(c(1, 2, NA, 4), c(2000, 2001, 2002, 2003))
  normal <- 2000:2003
  # 2004: usable 2000, 2001, 2003 (2002 is NA) = 3 years.
  expect_equal(leave_one_out_baseline(growth, 2004, normal, window = 10L, min_years = 3L),
               mean(c(1, 2, 4)))
  expect_true(is.na(leave_one_out_baseline(growth, 2004, normal, window = 10L, min_years = 4L)))
})

test_that("the defaults come from wc_params (I3)", {
  p <- wc_params()
  expect_identical(p$baseline_window_years, 10L)
  expect_identical(p$min_baseline_years, 3L)
  growth <- g(c(5, 1, 2, 3), c(1980, 2000, 2001, 2002))
  # Default window drops 1980 for 2005; three years remain.
  expect_equal(leave_one_out_baseline(growth, 2005, c(1980, 2000:2002)), 2)
  # For 2012 only 2002 is within ten years: one year is below the minimum.
  expect_true(is.na(leave_one_out_baseline(growth, 2012, c(1980, 2000:2002))))
})

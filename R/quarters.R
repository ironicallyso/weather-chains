# Aligns fiscal periods to the winter that drives a season-year.

# Quarter-length window in days (inclusive): excludes 6/9/12-month cumulative
# periods that SEC facts mix in with true quarters.
quarter_min_days <- 80
quarter_max_days <- 100
winter_start_month_day <- "12-01"
# Winter ends the day before March 1, so Feb 29 in leap years needs no special case.
winter_end_next_month_day <- "03-01"
# A quarter must cover at least half the 90-day winter to stand for it. With
# any overlap at all, an Oct-Dec quarter (31 winter days) would be scored as
# the winter quarter whenever the real one is missing or not yet filed.
winter_min_overlap_days <- 45

winter_quarter <- function(periods, season_year) {
  win_start <- as.Date(paste0(season_year - 1, "-", winter_start_month_day))
  win_end <- as.Date(paste0(season_year, "-", winter_end_next_month_day)) - 1

  periods |>
    dplyr::mutate(days = as.numeric(end - start) + 1) |>
    dplyr::filter(days >= quarter_min_days, days <= quarter_max_days) |>
    dplyr::mutate(overlap = pmax(0, as.numeric(pmin(end, win_end) -
                                                 pmax(start, win_start)) + 1)) |>
    dplyr::filter(overlap >= winter_min_overlap_days) |>
    # Ties go to the earlier period.
    dplyr::arrange(dplyr::desc(overlap), start) |>
    dplyr::slice_head(n = 1) |>
    dplyr::select(-days, -overlap)
}

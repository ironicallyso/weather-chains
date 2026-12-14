# Shared by multi-ticker link tests: per-ticker leave-one-out baselines and the
# per-year roll-up, so every such link uses one definition of "normal".

# Mean value of the ticker's non-episode years near the evaluated year,
# leaving that year out so it never sets its own normal. NA episode flags are
# not usable. Too few usable years gives NA (not evaluable), not a thin mean.
leave_one_out_baseline <- function(growth, years, normal_years,
                                   window = wc_params()$baseline_window_years,
                                   min_years = wc_params()$min_baseline_years) {
  g_years <- as.integer(names(growth))
  vapply(years, function(y) {
    use <- g_years %in% setdiff(normal_years, y) & abs(g_years - y) <= window &
      !is.na(growth)
    if (sum(use) < min_years) NA_real_ else mean(growth[use])
  }, numeric(1))
}

# Season-years whose episode flag is a usable FALSE, within the evaluated years.
normal_season_years <- function(ctx, years) {
  eps <- ctx$episodes
  intersect(eps$season_year[!is.na(eps$is_episode) & !eps$is_episode], years)
}

# Empty result in the link-test contract shape.
empty_link_result <- function() {
  tibble::tibble(season_year = integer(), value = numeric(), baseline = numeric(),
                 deviation = numeric(), hit = logical(), source_ref = character(),
                 detail = list())
}

# per_ticker: one row per (ticker, season_year) with a `value_col` measure and
# a `ref_col` provenance string. Each ticker's deviation is its value minus its
# own leave-one-out baseline; the year's value, baseline and deviation are the
# means over tickers (NA baselines dropped, so a ticker lacking history does not
# erase the others). `detail_cols` (value_col and "baseline" included as
# wanted) become the per-year detail tibble. `hit` is left to the caller
# because its direction differs by link.
aggregate_ticker_years <- function(per_ticker, value_col, ref_col, detail_cols,
                                   normal_years) {
  if (nrow(per_ticker) == 0L) return(empty_link_result())
  per_ticker$.value <- per_ticker[[value_col]]
  per_ticker |>
    dplyr::mutate(
      baseline = purrr::map_dbl(seq_len(dplyr::n()), function(i) {
        g <- per_ticker[per_ticker$ticker == ticker[i], ]
        leave_one_out_baseline(rlang::set_names(g$.value, g$season_year),
                               season_year[i], normal_years)
      }),
      deviation = .value - baseline) |>
    dplyr::summarise(
      detail = list(dplyr::pick(dplyr::all_of(detail_cols))),
      source_ref = paste(.data[[ref_col]], collapse = "; "),
      value = mean(.value),
      mean_baseline = if (all(is.na(baseline))) NA_real_ else mean(baseline, na.rm = TRUE),
      deviation = if (all(is.na(deviation))) NA_real_ else mean(deviation, na.rm = TRUE),
      .by = season_year) |>
    dplyr::arrange(season_year) |>
    dplyr::select(season_year, value, baseline = mean_baseline, deviation,
                  source_ref, detail)
}

# Only "unknown ticker" is tolerated (the ticker simply has no filings); a
# missing User-Agent or network failure must surface.
cik_or_null <- function(ticker, ctx) {
  tryCatch(ticker_cik(ticker, refresh = ctx$refresh, cache_dir = ctx$cache_dir),
           error = function(e)
             if (grepl("No SEC CIK found", conditionMessage(e), fixed = TRUE)) NULL else stop(e))
}

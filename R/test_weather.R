# Link test: was the season warmer (or colder) than normal in a region?

regions_default_path <- function() {
  system.file("extdata/regions.csv", package = "weatherchains")
}

# With no threshold, any departure in the expected direction is a hit.
weather_default_threshold <- 0

read_regions <- function(path) {
  readr::read_csv(path, col_types = readr::cols(.default = "c"))
}

# A month belongs to the next season-year when the season wraps the new year
# and the month falls after the season's last month. For c(12, 1, 2) that is
# December only. Supports wrap-around seasons ending Jan-Mar (and non-wrapping
# ones); the season-year is named for the January it contains.
season_year_of <- function(year, month, months) {
  wraps <- months[1] > months[length(months)]
  year + as.integer(wraps & month > months[length(months)])
}

region_states <- function(regions, region_names) {
  unknown <- setdiff(region_names, regions$region)
  if (length(unknown) > 0L) {
    stop(sprintf("weather_anomaly: unknown region(s): %s",
                 paste(unknown, collapse = ", ")), call. = FALSE)
  }
  # Regions can overlap (midwest contains upper_midwest); a state must count
  # once or it would be over-weighted in the average.
  regions |>
    dplyr::filter(region %in% region_names) |>
    dplyr::distinct(state_code, state_name)
}

# One mean per state and season-year. A season with any month missing is NA:
# a partial winter must never stand in for a whole one.
state_season_means <- function(tavg, states, months) {
  tavg |>
    dplyr::filter(element == climdiv_tavg_element,
                  state_code %in% states$state_code,
                  month %in% months) |>
    dplyr::mutate(season_year = season_year_of(year, month, months)) |>
    dplyr::summarise(
      value = if (sum(!is.na(value)) == length(months)) mean(value)
              else NA_real_,
      .by = c(state_code, season_year))
}

test_weather_anomaly <- function(params, years, ctx) {
  metric <- params$metric %||% "tavg"
  if (!identical(metric, "tavg")) {
    stop(sprintf("weather_anomaly: only metric 'tavg' is supported, got '%s'",
                 metric), call. = FALSE)
  }
  regions <- read_regions(ctx$regions_path %||% regions_default_path())
  states <- region_states(regions, params$regions)
  months <- as.integer(params$months)
  # season_year_of() and the all-months-present rule assume the months run in
  # calendar order (wrapping Dec -> Jan); c(1, 12, 2) would silently mislabel.
  if (length(months) == 0L || any(!months %in% 1:12) ||
      !all(diff(months) %% 12L == 1L)) {
    stop(sprintf(paste0("weather_anomaly: params$months must be consecutive calendar ",
                        "months in order (e.g. 12, 1, 2), got %s"),
                 paste(params$months, collapse = ", ")), call. = FALSE)
  }
  normal <- as.integer(params$normal_period %||% wc_params()$normal_period)
  threshold <- params$threshold %||% weather_default_threshold

  tavg <- fetch_climdiv_tavg(refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  source_ref <- climdiv_source_ref(tavg)

  # Every state x season-year is listed so a state with no rows at all shows
  # up as NA rather than being silently dropped from the average.
  wanted <- sort(unique(c(years, seq.int(normal[1], normal[2]))))
  per_state <- tidyr::expand_grid(state_code = states$state_code,
                                  season_year = wanted) |>
    dplyr::left_join(state_season_means(tavg, states, months),
                     by = c("state_code", "season_year")) |>
    dplyr::left_join(states, by = "state_code")

  regional <- per_state |>
    dplyr::summarise(
      # detail is built first: inside summarise, `value` would otherwise
      # refer to the regional value just computed.
      detail = list(tibble::tibble(state_code, state_name, value)),
      value = if (anyNA(value)) NA_real_ else mean(value),
      .by = season_year)

  in_normal <- regional$season_year >= normal[1] & regional$season_year <= normal[2]
  baseline <- mean(regional$value[in_normal], na.rm = TRUE)
  if (is.nan(baseline)) baseline <- NA_real_

  regional |>
    dplyr::filter(season_year %in% years) |>
    dplyr::arrange(season_year) |>
    dplyr::mutate(
      baseline = baseline,
      deviation = value - baseline,
      hit = if (identical(params$expect, "negative")) deviation < -threshold
            else deviation > threshold,
      source_ref = source_ref) |>
    dplyr::select(season_year, value, baseline, deviation, hit, source_ref,
                  detail)
}

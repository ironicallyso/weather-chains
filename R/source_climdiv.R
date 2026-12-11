# NOAA nClimDiv statewide monthly average temperature (deg F), 1895-present.

# The /pub path redirects to the current monitoring-content location; httr2
# follows the redirect, so the documented URL stays the one we configure.
climdiv_dir_url <- "https://www.ncei.noaa.gov/pub/data/cirs/climdiv/"
climdiv_source <- "climdiv"
climdiv_cache_key <- "tmpcst"
climdiv_timeout_secs <- 120
# Files are versioned and dated; the newest date stamp is the current release.
climdiv_file_pattern <- "climdiv-tmpcst-v1\\.0\\.0-[0-9]{8}"

# Fixed-width layout from state-readme.txt: STATE-CODE 1-3, DIVISION 4,
# ELEMENT 5-6, YEAR 7-10, then 12 monthly values of 7 chars each.
climdiv_widths <- c(3L, 1L, 2L, 4L, rep(7L, 12L))
climdiv_columns <- c("state_code", "division", "element", "year", month.abb)
# Element 02 is average temperature.
climdiv_tavg_element <- "02"
# The readme's missing-value marker for temperature (latest, incomplete year).
climdiv_missing <- -99.90

newest_climdiv_file <- function(listing) {
  files <- unique(unlist(regmatches(
    listing, gregexpr(climdiv_file_pattern, listing))))
  if (length(files) == 0L) {
    stop("climdiv: no tmpcst file found in the NOAA directory listing",
         call. = FALSE)
  }
  # Date stamps are fixed-width YYYYMMDD, so lexical order is date order.
  sort(files, decreasing = TRUE)[1]
}

download_climdiv <- function(dest) {
  listing <- httr2::request(climdiv_dir_url) |>
    httr2::req_timeout(climdiv_timeout_secs) |>
    httr2::req_perform() |>
    httr2::resp_body_string()
  httr2::request(paste0(climdiv_dir_url, newest_climdiv_file(listing))) |>
    httr2::req_timeout(climdiv_timeout_secs) |>
    httr2::req_perform(path = dest)
  invisible(dest)
}

# Keeps every code in the file (states, regions, nation); callers select the
# state codes they want. Source file name rides along as an attribute so the
# link test can cite it without re-deriving the cache path.
parse_climdiv <- function(path) {
  readr::read_fwf(
    path, readr::fwf_widths(climdiv_widths, climdiv_columns),
    col_types = readr::cols(.default = "d", state_code = "c", division = "c",
                            element = "c", year = "i")) |>
    tidyr::pivot_longer(dplyr::all_of(month.abb), names_to = "month",
                        values_to = "value") |>
    dplyr::mutate(month = match(month, month.abb),
                  value = dplyr::if_else(value == climdiv_missing,
                                         NA_real_, value)) |>
    dplyr::select(state_code, element, year, month, value) |>
    structure(source_file = basename(path))
}

fetch_climdiv_tavg <- function(refresh = FALSE,
                               cache_dir = wc_params()$cache_dir) {
  path <- cache_fetch(climdiv_source, climdiv_cache_key, download_climdiv,
                      ext = "txt", refresh = refresh, cache_dir = cache_dir)
  parse_climdiv(path)
}

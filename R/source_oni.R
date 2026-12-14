# NOAA CPC Oceanic Nino Index: 3-month running-mean Nino-3.4 anomalies.

oni_url <- "https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt"
oni_source <- "oni"
oni_cache_key <- "table"
oni_timeout_secs <- 60

# Column names of the NOAA file after its header row is skipped.
oni_columns <- c("season", "year", "total", "anom")

download_oni <- function(dest) {
  httr2::request(oni_url) |>
    httr2::req_timeout(oni_timeout_secs) |>
    httr2::req_perform(path = dest)
  invisible(dest)
}

# The cache file name (key + fetch date) rides along so the trigger can cite
# exactly which ONI vintage decided the episodes.
parse_oni <- function(path) {
  readr::read_table(path, skip = 1, col_names = oni_columns,
                    col_types = readr::cols(season = "c", year = "i",
                                            total = "d", anom = "d")) |>
    dplyr::select(season, year, anom) |>
    structure(source_file = basename(path))
}

fetch_oni <- function(refresh = FALSE, cache_dir = wc_params()$cache_dir) {
  cache_fetch(oni_source, oni_cache_key, download_oni, ext = "txt",
              refresh = refresh, cache_dir = cache_dir) |>
    parse_oni()
}

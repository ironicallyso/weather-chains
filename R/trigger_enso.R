# El Nino trigger: decides which winters count as strong-ENSO episodes.

# Used when ctx$enso_events_path is not supplied. A function, not a value:
# system.file() at top level would be frozen at build time and break once the
# package is installed elsewhere.
enso_events_default_path <- function() {
  system.file("extdata/enso_events.csv", package = "weatherchains")
}
strong_note <- "el_nino_strong"

# The ONI labels a season by its middle-month year for JJA..NDJ, but the
# season-year is named for the January it contains, so these roll forward one
# year. DJF..MJJ already carry the January year.
oni_seasons <- c("DJF", "JFM", "FMA", "MAM", "AMJ", "MJJ",
                 "JJA", "JAS", "ASO", "SON", "OND", "NDJ")
prior_year_seasons <- c("JJA", "JAS", "ASO", "SON", "OND", "NDJ")
# Only these can end a season-year window (target must fall in Jan-year).
target_seasons <- setdiff(oni_seasons, prior_year_seasons)

# Seasons in season_year Y's window: JJA..NDJ of Y-1 then DJF..target of Y,
# in chronological order.
enso_window <- function(target) {
  c(prior_year_seasons, target_seasons[seq_len(match(target, target_seasons))])
}

with_season_year <- function(oni) {
  oni |>
    dplyr::mutate(season_year = year + as.integer(season %in% prior_year_seasons))
}

read_enso_events <- function(path) {
  readr::read_csv(path, col_types = readr::cols(.default = "c",
                                                 season_year = "i"),
                  na = character()) |>
    # na = character() keeps a blank status_note as "" (compared as text), so a
    # blank advisory date is converted here: "" -> NA, then parsed as Date.
    dplyr::mutate(season_year = as.integer(season_year),
                  first_advisory_date = as.Date(dplyr::na_if(first_advisory_date, "")))
}

# One year's result. The window's last observed season gives the provisional
# fallback, since a partial winter must not be averaged.
enso_year_row <- function(y, oni, target, min_oni, current_year, events,
                          oni_ref, events_path) {
  window <- enso_window(target)
  obs <- oni[oni$season_year == y & oni$season %in% window, ]
  obs <- obs[order(match(obs$season, window)), ]
  peak <- if (nrow(obs) > 0) max(obs$anom) else NA_real_
  target_anom <- obs$anom[obs$season == target]

  if (length(target_anom) == 1) {
    return(tibble::tibble(season_year = y, target_oni = target_anom, peak_oni = peak,
                          is_episode = target_anom >= min_oni,
                          status = "observed", source_ref = oni_ref))
  }
  if (y != current_year) {
    return(tibble::tibble(season_year = y, target_oni = NA_real_, peak_oni = peak,
                          is_episode = NA, status = "observed", source_ref = oni_ref))
  }
  # Current season, DJF not yet published: curated advisory note wins, else
  # the latest observed season is the best available evidence.
  row <- events[events$season_year == y, ]
  is_ep <- if (nrow(row) > 0) {
    row$status_note[1] == strong_note
  } else if (nrow(obs) > 0) {
    obs$anom[nrow(obs)] >= min_oni
  } else {
    NA
  }
  # A provisional call from the curated events file cites that file too.
  ref <- if (nrow(row) > 0) {
    paste0(oni_ref, "; ", basename(events_path), " (", row$status_note[1],
           if (nzchar(row$source_url[1])) paste0(", ", row$source_url[1]) else "", ")")
  } else oni_ref
  tibble::tibble(season_year = y, target_oni = NA_real_, peak_oni = peak,
                 is_episode = is_ep, status = "provisional", source_ref = ref)
}

trigger_enso_episode <- function(params, years, ctx) {
  target <- params$season
  if (!target %in% target_seasons) {
    stop(sprintf("enso_episode: season must be one of %s, got '%s'",
                 paste(target_seasons, collapse = ", "), target), call. = FALSE)
  }
  oni <- fetch_oni(refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  oni_ref <- paste0(oni_source, "/", attr(oni, "source_file") %||% "unknown file")
  oni <- with_season_year(oni)
  events_path <- ctx$enso_events_path %||% enso_events_default_path()
  events <- read_enso_events(events_path)

  purrr::map(years, enso_year_row, oni = oni, target = target,
             min_oni = params$min_oni, current_year = ctx$current_season_year,
             events = events, oni_ref = oni_ref, events_path = events_path) |>
    dplyr::bind_rows() |>
    dplyr::mutate(season_year = as.integer(season_year))
}

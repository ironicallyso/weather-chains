# Raw-download cache. Every source (NOAA, SEC, prices) fetches through
# cache_fetch(), so a run that is offline or rate-limited can still reuse the
# last good download instead of silently producing an empty result.

# Separates the key from the date stamp; a double underscore cannot appear in
# a plain key, so keys sharing a prefix ("table" vs "table_extra") never collide.
cache_sep <- "__"
cache_date_format <- "%Y-%m-%d"
cache_date_pattern <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
# Temp files are named with this prefix in the target dir so a crashed run
# leaves something obviously partial, and so they never match a key.
cache_tmp_prefix <- ".partial-"

# Wrapped so tests can mock the date and create an "older" file deterministically.
cache_today <- function() Sys.Date()

# Every file cache_fetch hands out during a run, so the report can list the
# exact vintage of each source. An environment because the namespace's own
# bindings are locked once the package loads.
cache_log_env <- new.env(parent = emptyenv())
cache_log_reset <- function() assign("paths", character(), envir = cache_log_env)
cache_log_add <- function(path) {
  assign("paths", unique(c(cache_log_env$paths, path)), envir = cache_log_env)
  path
}
# One row per file: its source folder, file name, and the fetch date from the
# key__YYYY-MM-DD stamp.
cache_log_files <- function() {
  paths <- cache_log_env$paths %||% character()
  file <- basename(paths)
  stamp <- sub(paste0("^.*", cache_sep, "(.*)\\.[^.]+$"), "\\1", file)
  tibble::tibble(source = basename(dirname(paths)), file = file,
                 fetch_date = as.Date(stamp, format = cache_date_format),
                 path = paths)
}

# Returns list(path, date) for the newest valid file for key, or NULL. Matching
# is done with exact prefix/suffix checks rather than a regex, so a key with
# regex metacharacters needs no escaping.
cache_newest <- function(dir, key, ext) {
  if (!dir.exists(dir)) return(NULL)
  files <- list.files(dir)
  prefix <- paste0(key, cache_sep)
  suffix <- paste0(".", ext)
  candidates <- files[startsWith(files, prefix) & endsWith(files, suffix)]
  stamps <- substring(candidates, nchar(prefix) + 1L,
                      nchar(candidates) - nchar(suffix))
  valid <- grepl(cache_date_pattern, stamps) &
    !is.na(as.Date(stamps, format = cache_date_format))
  if (!any(valid)) return(NULL)
  candidates <- candidates[valid]
  stamps <- stamps[valid]
  newest <- which.max(as.Date(stamps, format = cache_date_format))
  list(path = file.path(dir, candidates[newest]),
       date = stamps[newest])
}

# Writes to a temp file first and renames only on success, so a failed or
# partial fetch can never leave or replace a dated file.
cache_fetch <- function(source, key, fetch_fn, ext = "txt", refresh = FALSE,
                        cache_dir = wc_params()$cache_dir) {
  dir <- file.path(cache_dir, source)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  cached <- cache_newest(dir, key, ext)
  if (!refresh && !is.null(cached)) return(cache_log_add(cached$path))

  tmp <- tempfile(pattern = cache_tmp_prefix, tmpdir = dir,
                  fileext = paste0(".", ext))
  on.exit(unlink(tmp), add = TRUE)

  failure <- tryCatch({
    fetch_fn(tmp)
    if (!file.exists(tmp) || file.size(tmp) == 0) "fetch wrote an empty file"
    else NULL
  }, error = function(e) conditionMessage(e))

  if (is.null(failure)) {
    dated <- file.path(dir, paste0(key, cache_sep,
                                   format(cache_today(), cache_date_format),
                                   ".", ext))
    if (!file.rename(tmp, dated)) {
      stop(sprintf("%s/%s: could not move download into the cache", source, key),
           call. = FALSE)
    }
    return(cache_log_add(dated))
  }

  # A stale copy is better than nothing for a rate-limited or offline source,
  # but the warning keeps the fallback visible rather than silent.
  if (is.null(cached)) {
    stop(sprintf("%s/%s: fetch failed and no cached copy exists (%s)",
                 source, key, failure), call. = FALSE)
  }
  warning(sprintf("%s/%s: fetch failed, using cached copy from %s",
                  source, key, cached$date), call. = FALSE)
  cache_log_add(cached$path)
}

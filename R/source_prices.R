# Daily adjusted closing prices. Yahoo is tried first because it carries
# split/dividend-adjusted closes; Stooq is the keyless fallback when Yahoo is
# down or rate-limited (Review Focus 1), so a run never silently has no prices.
#
# As of 2026-12 Stooq answers scripted requests with a JavaScript bot-check
# page, not a CSV, so the fallback fails (the header check below catches it)
# and the cached copy is the effective fallback. The path is kept so it works
# again if Stooq lifts the check; the check is deliberately not worked around.

stooq_url_template <- "https://stooq.com/q/d/l/?s=%s.us&i=d"
# Generic agent string: Stooq needs none, and nothing identifying is sent.
prices_user_agent <- "weatherchains"
prices_default_from <- "1990-01-01"
prices_source_name <- "prices"
prices_csv_ext <- "csv"
# Stooq answers an unknown symbol or a blocked request with a non-CSV body.
stooq_header_prefix <- "Date,"

# Small and separate so tests can mock each source on its own.
fetch_yahoo_prices <- function(ticker, from) {
  x <- quantmod::getSymbols(ticker, src = "yahoo", from = from, auto.assign = FALSE)
  adj <- quantmod::Ad(x)
  tibble::tibble(date = as.Date(rownames(as.data.frame(adj))),
                 adjusted = as.numeric(adj[, 1]))
}

# Stooq's Close is split-adjusted but not dividend-adjusted; accepted for a
# fallback, and recorded in the message so it is never mistaken for Yahoo.
fetch_stooq_prices <- function(ticker, from) {
  url <- sprintf(stooq_url_template, tolower(ticker))
  resp <- httr2::request(url) |>
    httr2::req_user_agent(prices_user_agent) |>
    httr2::req_perform()
  body <- httr2::resp_body_string(resp)
  if (!startsWith(body, stooq_header_prefix)) {
    stop(sprintf("Stooq returned no price table for '%s'", ticker), call. = FALSE)
  }
  readr::read_csv(I(body), col_types = readr::cols(.default = "c"),
                  show_col_types = FALSE) |>
    dplyr::transmute(date = as.Date(Date), adjusted = as.numeric(Close)) |>
    dplyr::filter(date >= as.Date(from))
}

# Sources must yield rows; an empty frame counts as a failure so it falls through.
require_rows <- function(prices, source, ticker) {
  if (nrow(prices) == 0L) {
    stop(sprintf("%s returned no prices for '%s'", source, ticker), call. = FALSE)
  }
  prices
}

fetch_prices <- function(ticker, from = prices_default_from, refresh = FALSE,
                         cache_dir = wc_params()$cache_dir) {
  fetch_fn <- function(path) {
    prices <- tryCatch({
      p <- require_rows(fetch_yahoo_prices(ticker, from), "Yahoo", ticker)
      message(sprintf("prices/%s: using yahoo", ticker))
      p
    }, error = function(e) {
      message(sprintf("prices/%s: yahoo failed (%s); using stooq",
                      ticker, conditionMessage(e)))
      require_rows(fetch_stooq_prices(ticker, from), "Stooq", ticker)
    })
    readr::write_csv(prices, path)
  }
  path <- cache_fetch(prices_source_name, ticker, fetch_fn, ext = prices_csv_ext,
                      refresh = refresh, cache_dir = cache_dir)
  readr::read_csv(path, col_types = readr::cols(date = "D", adjusted = "d"),
                  show_col_types = FALSE) |>
    dplyr::filter(!is.na(adjusted), date >= as.Date(from)) |>
    dplyr::arrange(date)
}

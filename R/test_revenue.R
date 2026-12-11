# Link test: did winter-quarter revenue growth fall short of the company's own
# normal? Uses SEC XBRL facts, plus hand-extracted rows for pre-XBRL years.

# Several tags can report the same period; the first listed here wins, because
# it is the current standard and older tags are legacy duplicates.
revenue_tag_priority <- c("RevenueFromContractWithCustomerExcludingAssessedTax",
                          "Revenues", "SalesRevenueNet", "SalesRevenueGoodsNet")
# Day ranges (inclusive) that identify annual and nine-month-YTD periods, used
# to derive a fiscal Q4 that companyfacts omits.
annual_min_days <- 350
annual_max_days <- 380
ytd9_min_days <- 260
ytd9_max_days <- 285
# XBRL and manual period ends can differ by a few days (52/53-week years).
period_match_days <- 7
# The comparison quarter ends this many days before the evaluated one.
prior_lag_min_days <- 350
prior_lag_max_days <- 380
revenue_regex <- "(?i)net (sales|revenues?)|total revenues?"
revenue_number_regex <- "\\d[\\d,]*(\\.\\d+)?"
manual_revenue_cols <- c("ticker", "period_start", "period_end", "revenue_usd",
                         "method", "source_url")

period_days <- function(start, end) as.numeric(end - start) + 1

# Helper for a human filling manual_revenue.csv; never writes the file.
find_revenue_candidates <- function(text) {
  lines <- stringr::str_trim(stringr::str_split_1(text, "\n"))
  lines <- lines[stringr::str_detect(lines, revenue_regex)]
  nums <- purrr::map(lines, function(l) {
    as.numeric(gsub(",", "", stringr::str_extract_all(l, revenue_number_regex)[[1]]))
  })
  tibble::tibble(line = lines, numbers = nums) |>
    dplyr::filter(lengths(numbers) > 0L)
}

# Annual minus 9M YTD (same start) is the fiscal Q4, for companies whose
# winter quarter is Q4 and who never file it as a standalone period.
derive_q4 <- function(periods) {
  days <- period_days(periods$start, periods$end)
  annual <- periods[days >= annual_min_days & days <= annual_max_days, ]
  ytd9 <- periods[days >= ytd9_min_days & days <= ytd9_max_days, ]
  dplyr::inner_join(annual, ytd9, by = "start", suffix = c("_fy", "_9m")) |>
    dplyr::transmute(start = end_9m + 1, end = end_fy, val = val_fy - val_9m,
                     method = "xbrl-derived",
                     source_ref = paste(source_ref_9m, source_ref_fy, sep = "; "))
}

# One row per period: highest-priority tag, then latest filing.
clean_revenue_facts <- function(facts) {
  periods <- facts |>
    dplyr::filter(!is.na(start), !is.na(end)) |>
    dplyr::mutate(tag_rank = match(tag, revenue_tag_priority)) |>
    dplyr::filter(!is.na(tag_rank)) |>
    dplyr::arrange(tag_rank, dplyr::desc(filed)) |>
    dplyr::slice_head(n = 1, by = c(start, end)) |>
    dplyr::transmute(start, end, val, method = "xbrl", source_ref = accn)
  # Only a reported quarter blocks derivation; the annual row shares the end.
  reported <- dplyr::filter(periods, period_days(start, end) >= quarter_min_days,
                            period_days(start, end) <= quarter_max_days)
  derived <- dplyr::anti_join(derive_q4(periods), reported, by = "end")
  dplyr::bind_rows(periods, derived)
}

empty_periods <- function() {
  tibble::tibble(start = as.Date(character()), end = as.Date(character()),
                 val = numeric(), method = character(), source_ref = character())
}

read_manual_revenue <- function(path, ticker) {
  readr::read_csv(path, col_types = readr::cols(.default = "c")) |>
    dplyr::filter(.data$ticker == .env$ticker) |>
    dplyr::transmute(start = as.Date(period_start), end = as.Date(period_end),
                     val = as.numeric(revenue_usd), method = method,
                     source_ref = source_url)
}

# XBRL wins wherever it covers a period the manual rows also cover.
combine_revenue <- function(xbrl, manual) {
  is_quarter <- \(d) {
    days <- period_days(d$start, d$end)
    days >= quarter_min_days & days <= quarter_max_days
  }
  # Only quarter-length XBRL rows can displace a manual quarter: an annual or
  # 9M period ending the same day is filtered out later and must not win.
  xbrl_quarters <- xbrl[is_quarter(xbrl), ]
  dup <- purrr::map_lgl(manual$end, \(e) any(abs(as.numeric(xbrl_quarters$end - e)) <= period_match_days))
  dplyr::bind_rows(xbrl, manual[!dup, ]) |>
    dplyr::filter(is_quarter(dplyr::pick(start, end)))
}

# Prior-year quarter: ending 350-380 days earlier; the closest to a full year.
prior_quarter <- function(quarters, current_end) {
  lag <- as.numeric(current_end - quarters$end)
  cand <- quarters[lag >= prior_lag_min_days & lag <= prior_lag_max_days, ]
  target <- (prior_lag_min_days + prior_lag_max_days) / 2
  cand[order(abs(as.numeric(current_end - cand$end) - target)), ][seq_len(min(1L, nrow(cand))), ]
}

ticker_growth <- function(ticker, years, ctx) {
  cik <- tryCatch(ticker_cik(ticker, refresh = ctx$refresh, cache_dir = ctx$cache_dir),
                  # Only "unknown ticker" is tolerated; a missing User-Agent etc. must surface.
                  error = function(e) if (grepl("No SEC CIK found", conditionMessage(e), fixed = TRUE)) NULL else stop(e))
  # path resolved at call time: top-level system.file breaks at install time.
  manual_path <- ctx$manual_revenue_path %||%
    system.file("extdata/manual_revenue.csv", package = "weatherchains")
  xbrl <- if (is.null(cik)) empty_periods() else
    clean_revenue_facts(fetch_companyfacts(cik, refresh = ctx$refresh, cache_dir = ctx$cache_dir))
  quarters <- combine_revenue(xbrl, read_manual_revenue(manual_path, ticker))

  purrr::map(years, function(y) {
    cur <- winter_quarter(quarters, y)
    if (nrow(cur) == 0L) return(NULL)
    prior <- prior_quarter(quarters, cur$end)
    if (nrow(prior) == 0L) return(NULL)
    tibble::tibble(ticker = ticker, season_year = as.integer(y),
                   growth = cur$val / prior$val - 1, method = cur$method,
                   source_url = paste(unique(c(cur$source_ref, prior$source_ref)), collapse = "; "))
  }) |> dplyr::bind_rows()
}

# Mean growth of the ticker's non-episode years, leaving out the evaluated year
# so a year never sets its own normal. NA episode flags are not usable.
leave_one_out_baseline <- function(growth, years, normal_years) {
  vapply(years, function(y) {
    g <- growth[names(growth) %in% setdiff(normal_years, y)]
    if (all(is.na(g))) NA_real_ else mean(g, na.rm = TRUE)
  }, numeric(1))
}

test_revenue_change <- function(params, years, ctx) {
  normal_years <- ctx$episodes$season_year[!is.na(ctx$episodes$is_episode) &
                                             !ctx$episodes$is_episode]
  normal_years <- intersect(normal_years, years)

  per_ticker <- purrr::map(params$tickers, \(t) ticker_growth(t, years, ctx)) |>
    dplyr::bind_rows()
  if (nrow(per_ticker) == 0L) {
    return(tibble::tibble(season_year = integer(), value = numeric(), baseline = numeric(),
                          deviation = numeric(), hit = logical(), source_ref = character(),
                          detail = list()))
  }

  per_ticker |>
    dplyr::mutate(
      baseline = purrr::map_dbl(seq_len(dplyr::n()), function(i) {
        g <- per_ticker[per_ticker$ticker == ticker[i], ]
        leave_one_out_baseline(rlang::set_names(g$growth, g$season_year),
                               season_year[i], normal_years)
      }),
      deviation = growth - baseline) |>
    dplyr::summarise(
      detail = list(tibble::tibble(ticker, growth, baseline, method, source_url)),
      source_ref = paste(source_url, collapse = "; "),
      value = mean(growth),
      mean_baseline = if (all(is.na(baseline))) NA_real_ else mean(baseline, na.rm = TRUE),
      deviation = if (all(is.na(deviation))) NA_real_ else mean(deviation, na.rm = TRUE),
      .by = season_year) |>
    dplyr::arrange(season_year) |>
    dplyr::mutate(
      hit = if (identical(params$expect, "negative")) deviation < 0 else deviation > 0) |>
    dplyr::select(season_year, value, baseline = mean_baseline, deviation, hit,
                  source_ref, detail)
}

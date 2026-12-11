# Link test: did management cite the weather more than it normally does in the
# winter quarter's filings? Scores each season's 10-Q/10-K plus the earnings
# 8-K's press release for term mentions per 10,000 words.

# Transition reports (10-QT/10-KT) cover the stub period after a fiscal-year
# change, which can be the only filing for that winter (VFC, 2018).
filing_forms <- c("10-Q", "10-K", "10-QT", "10-KT")
amended_form_suffix <- "/A"
earnings_item <- "2.02"
# Quarter-end candidates are modelled as 3-month periods ending on report_date.
quarter_months <- 3L
# A period of N months ending on d starts the day after d minus N months.
period_start_offset_days <- 1L
# Rate denominator: mentions per this many words, so rates are readable.
words_per_rate <- 10000
# The earnings press release is the exhibit 99.1 (or, failing that, any 99);
# file names vary by filer (ex991, ex-99_1, exhibit991).
ex99_1_regex <- "(?i)ex(hibit)?-?99[-_.]?0*1(?!\\d)"
ex99_any_regex <- "(?i)ex(hibit)?-?99"
sentence_split_regex <- "(?<=[.!?])\\s+"
whitespace_regex <- "\\s+"

filing_dir_url <- function(cik, accession) {
  paste0(sec_archives_url, sprintf("%.0f", as.numeric(cik)), "/",
         gsub("-", "", accession), "/")
}

# Shared with stock-return event dates: the first 8-K reporting earnings (item
# 2.02) filed from the quarter end up to the configured number of days after it.
find_earnings_8k <- function(filings, quarter_end) {
  items <- stringr::str_split(filings$items, ",") |>
    purrr::map_lgl(\(i) earnings_item %in% stringr::str_trim(i))
  days_after <- as.numeric(filings$filing_date - quarter_end)
  in_window <- filings$form == "8-K" & items & !is.na(days_after) &
    days_after >= 0 & days_after <= wc_params()$earnings_8k_max_days
  filings[in_window %in% TRUE, ] |>
    dplyr::arrange(filing_date) |>
    dplyr::slice_head(n = 1)
}

# Each 10-Q/10-K as the 3-month period ending on its report date.
quarter_candidates <- function(filings) {
  filings |>
    dplyr::filter(form %in% c(filing_forms, paste0(filing_forms, amended_form_suffix)),
                  !is.na(report_date)) |>
    # %m-% clips to month end (May 31 -> Feb 29), unlike seq(), which overflows.
    dplyr::mutate(start = lubridate::`%m-%`(report_date, lubridate::period(quarter_months, "months")) +
                    period_start_offset_days,
                  end = report_date)
}

# The season's winter quarter and its earnings 8-K (at most one row): the
# shared "season -> quarter end -> 8-K" step of the filing and return tests.
winter_earnings_8k <- function(filings, candidates, season_year) {
  q <- winter_quarter(candidates, season_year)
  list(quarter = q,
       k = if (nrow(q) > 0L) find_earnings_8k(filings, q$end) else filings[0, ])
}

# The original filing for a report date: unamended forms first, then earliest filed.
pick_periodic_filing <- function(candidates, end) {
  rows <- candidates[candidates$end == end, ]
  rows[order(endsWith(rows$form, amended_form_suffix), rows$filing_date), ][1, ]
}

# Full-submission text is the only document pre-2001 filings have.
filing_doc_url <- function(row, cik) {
  if (!is.na(row$url)) row$url
  else paste0(filing_dir_url(cik, row$accession), row$accession, ".txt")
}

# The press release, when the filing index lists one; otherwise the 8-K itself.
earnings_doc_url <- function(row, cik, ctx) {
  if (is.na(row$primary_doc)) return(filing_doc_url(row, cik))
  dir <- filing_dir_url(cik, row$accession)
  index <- sec_get_json(paste0(dir, "index.json"), "sec_index", row$accession,
                        refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  names <- purrr::map_chr(index$directory$item, \(i) i$name %||% NA_character_)
  types <- purrr::map_chr(index$directory$item, \(i) i$type %||% NA_character_)
  matches <- function(regex) names[stringr::str_detect(names, regex) |
                                    stringr::str_detect(types, regex) %in% TRUE]
  hit <- c(matches(ex99_1_regex), matches(ex99_any_regex))
  if (length(hit) > 0L) paste0(dir, hit[1]) else row$url
}

# (?i) makes every term case-insensitive; terms are regex fragments.
terms_regex <- function(terms) paste0("(?i)(", paste(terms, collapse = "|"), ")")

# A matched sentence found in this many distinct season-years of one ticker's
# filings is boilerplate (risk-factor and forward-looking wording), not news.
boilerplate_min_years <- 3L

# Lowercase, drop digits and punctuation, squeeze spaces: so "fiscal 2016" and
# "fiscal 2017" versions of the same sentence compare equal.
normalise_sentence <- function(x) {
  x |>
    stringr::str_to_lower() |>
    stringr::str_remove_all("[[:digit:][:punct:]]") |>
    stringr::str_squish()
}

# Words in all docs, and every matching sentence with its match count.
score_docs <- function(texts, regex) {
  words <- purrr::map_int(texts, \(t) {
    t <- stringr::str_trim(t)
    if (identical(t, "")) 0L else length(stringr::str_split_1(t, whitespace_regex))
  })
  sentences <- purrr::map(texts, \(t) stringr::str_trim(stringr::str_split_1(t, sentence_split_regex))) |>
    unlist()
  # Every occurrence counts toward the rate; display de-duplicates later.
  sentences <- sentences[stringr::str_detect(sentences, regex)]
  list(words = sum(words),
       matched = tibble::tibble(sentence = sentences,
                                n = stringr::str_count(sentences, regex),
                                norm = normalise_sentence(sentences)))
}

ticker_mentions <- function(ticker, years, regex, ctx) {
  cik <- cik_or_null(ticker, ctx)
  if (is.null(cik)) return(NULL)
  filings <- list_filings(cik, refresh = ctx$refresh, cache_dir = ctx$cache_dir)
  candidates <- quarter_candidates(filings)

  scored <- purrr::map(years, function(y) {
    ev <- winter_earnings_8k(filings, candidates, y)
    q <- ev$quarter
    if (nrow(q) == 0L) return(NULL)
    periodic <- pick_periodic_filing(candidates, q$end)
    k <- ev$k
    urls <- c(filing_doc_url(periodic, cik),
              if (nrow(k) > 0L) earnings_doc_url(k[1, ], cik, ctx))
    texts <- purrr::map_chr(urls, \(u) fetch_filing_text(u, refresh = ctx$refresh,
                                                        cache_dir = ctx$cache_dir))
    c(list(season_year = as.integer(y), urls = urls), score_docs(texts, regex))
  }) |> purrr::compact()
  if (length(scored) == 0L) return(NULL)

  # Boilerplate is judged within this call's years for the ticker.
  year_counts <- purrr::map(scored, \(s) unique(s$matched$norm)) |> unlist() |> table()
  boilerplate <- names(year_counts)[year_counts >= boilerplate_min_years]

  purrr::map(scored, function(s) {
    m <- dplyr::mutate(s$matched, boiler = norm %in% boilerplate)
    tibble::tibble(ticker = ticker, season_year = s$season_year,
                   rate = if (s$words > 0L) sum(m$n[!m$boiler]) / s$words * words_per_rate else NA_real_,
                   n_matches = sum(m$n), n_boilerplate = sum(m$n[m$boiler]),
                   sentences = list(unique(m$sentence[!m$boiler])), urls = list(s$urls),
                   source_url = paste(s$urls, collapse = "; "))
  }) |> dplyr::bind_rows()
}

test_filing_mentions <- function(params, years, ctx) {
  regex <- terms_regex(params$terms)
  per_ticker <- purrr::map(params$tickers, \(t) ticker_mentions(t, years, regex, ctx)) |>
    dplyr::bind_rows()
  # All tickers unknown or without quarter filings leaves a 0x0 tibble.
  if (nrow(per_ticker) == 0L) return(empty_link_result())
  per_ticker <- dplyr::filter(per_ticker, !is.na(rate))
  aggregate_ticker_years(per_ticker, "rate", "source_url",
                         c("ticker", "rate", "baseline", "n_matches", "n_boilerplate",
                           "sentences", "urls"),
                         normal_season_years(ctx, years)) |>
    dplyr::mutate(hit = deviation > 0, .after = deviation)
}

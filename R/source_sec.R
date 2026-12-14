# SEC EDGAR client. Every request carries the user's User-Agent (SEC blocks
# anonymous clients) and is spaced under the 10 req/s fair-access limit.

sec_throttle_secs <- 0.15
sec_timeout_secs <- 60
sec_tickers_url <- "https://www.sec.gov/files/company_tickers.json"
sec_submissions_url <- "https://data.sec.gov/submissions/"
sec_facts_url <- "https://data.sec.gov/api/xbrl/companyfacts/"
sec_archives_url <- "https://www.sec.gov/Archives/edgar/data/"
sec_cik_width <- 10
# Revenue XBRL tags, fetched and ranked from this one list (a link may
# override it with params$revenue_tags). When several tags report the same
# period in one filing, the earlier tag wins: the ASC 606 tag is the current
# standard, then the generic total, then the utility tags (ATO reports
# RegulatedAndUnregulatedOperatingRevenue for 2009-2020), then legacy
# pre-2018 sales tags.
revenue_tags_default <- c("RevenueFromContractWithCustomerExcludingAssessedTax",
                          "Revenues",
                          "RegulatedAndUnregulatedOperatingRevenue",
                          "RegulatedOperatingRevenue",
                          "OperatingRevenue",
                          "SalesRevenueNet",
                          "SalesRevenueGoodsNet")
sec_unsafe_key_chars <- "[^A-Za-z0-9.-]"

sec_user_agent <- function() {
  ua <- Sys.getenv(wc_params()$sec_ua_env)
  if (!nzchar(ua)) stop("Set WC_SEC_USER_AGENT in .Renviron", call. = FALSE)
  ua
}

# The only place that touches the network, so tests can mock it. HTTP 4xx/5xx
# (403/429 rate limits) raise errors, which lets cache_fetch fall back to a
# stale copy instead of retrying in a loop.
sec_http_get <- function(url, dest, ua) {
  Sys.sleep(sec_throttle_secs)
  httr2::request(url) |>
    httr2::req_user_agent(ua) |>
    httr2::req_timeout(sec_timeout_secs) |>
    httr2::req_perform(path = dest)
  invisible(dest)
}

# User-Agent is checked before the cache so a missing contact fails loudly even
# when a cached copy would have worked.
sec_cached <- function(url, source, key, ext, refresh,
                       cache_dir = wc_params()$cache_dir) {
  ua <- sec_user_agent()
  cache_fetch(source, key, function(dest) sec_http_get(url, dest, ua),
              ext = ext, refresh = refresh, cache_dir = cache_dir)
}

sec_get_json <- function(url, source, key, refresh = FALSE,
                         cache_dir = wc_params()$cache_dir) {
  sec_cached(url, source, key, "json", refresh, cache_dir) |>
    jsonlite::read_json(simplifyVector = FALSE)
}

# JSON nulls and empty strings both become NA.
sec_chr <- function(x) {
  vapply(x, function(v) if (is.null(v) || identical(v, "")) NA_character_
         else as.character(v), character(1))
}

sec_pad_cik <- function(cik) formatC(as.numeric(cik), width = sec_cik_width,
                                     flag = "0", format = "d")

ticker_cik <- function(ticker, refresh = FALSE, cache_dir = wc_params()$cache_dir) {
  tickers <- sec_get_json(sec_tickers_url, "sec", "company_tickers", refresh, cache_dir)
  hit <- purrr::detect(tickers, \(x) identical(toupper(x$ticker), toupper(ticker)))
  if (is.null(hit)) stop(sprintf("No SEC CIK found for ticker '%s'", ticker),
                         call. = FALSE)
  sec_pad_cik(hit$cik_str)
}

filings_block <- function(b, cik) {
  tibble::tibble(
    form = sec_chr(b$form),
    filing_date = as.Date(sec_chr(b$filingDate)),
    report_date = as.Date(sec_chr(b$reportDate)),
    accession = sec_chr(b$accessionNumber),
    primary_doc = sec_chr(b$primaryDocument),
    items = sec_chr(b$items)
  ) |>
    dplyr::mutate(url = dplyr::if_else(
      is.na(primary_doc), NA_character_,
      paste0(sec_archives_url, as.numeric(cik), "/",
             gsub("-", "", accession), "/", primary_doc)))
}

list_filings <- function(cik, refresh = FALSE, cache_dir = wc_params()$cache_dir) {
  main <- sec_get_json(paste0(sec_submissions_url, "CIK", cik, ".json"),
                       "sec", paste0("CIK", cik), refresh, cache_dir)
  pages <- purrr::map(main$filings$files, function(f) {
    key <- sub("\\.json$", "", f$name)
    filings_block(sec_get_json(paste0(sec_submissions_url, f$name), "sec", key, refresh, cache_dir),
                  cik)
  })
  dplyr::bind_rows(filings_block(main$filings$recent, cik), pages)
}

fetch_companyfacts <- function(cik, refresh = FALSE,
                              cache_dir = wc_params()$cache_dir,
                              tags = revenue_tags_default) {
  facts <- sec_get_json(paste0(sec_facts_url, "CIK", cik, ".json"),
                        "sec", paste0("CIK", cik, "-facts"), refresh, cache_dir)
  gaap <- facts$facts$`us-gaap`
  rows <- purrr::map(tags, function(tag) {
    purrr::map(gaap[[tag]]$units$USD, function(r) {
      tibble::tibble(tag = tag, start = as.Date(sec_chr(list(r$start))),
                     end = as.Date(sec_chr(list(r$end))),
                     val = as.numeric(r$val), form = sec_chr(list(r$form)),
                     filed = as.Date(sec_chr(list(r$filed))),
                     accn = sec_chr(list(r$accn)))
    })
  }) |> purrr::list_flatten()
  empty <- tibble::tibble(tag = character(), start = as.Date(character()),
                          end = as.Date(character()), val = numeric(),
                          form = character(), filed = as.Date(character()),
                          accn = character())
  dplyr::bind_rows(empty, rows)
}

# Key = accession + file name so two filings sharing a file name never collide;
# unsafe characters (and so "/" and "__") are mapped to "-".
filing_text_key <- function(url) {
  parts <- strsplit(sub("^https?://", "", url), "/")[[1]]
  n <- length(parts)
  gsub(sec_unsafe_key_chars, "-", paste(parts[n - 1], parts[n], sep = "-"))
}

# Archive documents never change once filed, so a cached copy is always
# reused, even on refresh = TRUE: re-downloading hundreds of filings would
# only spend the SEC rate limit. (The filing index JSON is treated the same.)
fetch_filing_text <- function(url, cache_dir = wc_params()$cache_dir) {
  sec_cached(url, "sec_text", filing_text_key(url), "html", refresh = FALSE, cache_dir) |>
    rvest::read_html() |>
    rvest::html_text2()
}

# Baseline arithmetic in these fixtures uses one or two normal years; the
# minimum-years rule (I3) is tested on its own in test-aggregate.R.
local_wc_params(min_baseline_years = 1L)

# Synthetic world: ticker T, CIK 123. Each season_year Y has a 10-Q for the
# quarter ending Y-02-28 and an earnings 8-K filed 10 days later whose EX-99.1
# sits beside the primary doc. Text is built so matches and words are exact.
archive_dir <- function(accn) paste0("https://www.sec.gov/Archives/edgar/data/123/",
                                     gsub("-", "", accn), "/")

filing_row <- function(form, filed, report, accn, doc = "main.htm", items = NA_character_) {
  tibble::tibble(form = form, filing_date = as.Date(filed), report_date = as.Date(report),
                 accession = accn, primary_doc = doc, items = items,
                 url = if (is.na(doc)) NA_character_ else paste0(archive_dir(accn), doc))
}

# n_words words in total; the matched sentences come first, filler after, and
# filler carries no full stop so it never joins a sentence.
make_text <- function(n_words, sentences = character()) {
  used <- sum(lengths(strsplit(sentences, " ")))
  paste(c(sentences, rep("filler", n_words - used)), collapse = " ")
}

warm <- "Management noted warm weather hurt demand."
terms_params <- list(tickers = "T", terms = c("warm weather", "unseasonabl"), expect = "present")

# texts: named list keyed by url; index_names: file names offered by the filing index.
mock_filings <- function(filings, texts, index_names = list(), env = parent.frame()) {
  testthat::local_mocked_bindings(
    ticker_cik = function(ticker, ...) {
      if (ticker == "T") "0000000123"
      else stop(sprintf("No SEC CIK found for ticker '%s'", ticker), call. = FALSE)
    },
    list_filings = function(cik, ...) filings,
    fetch_filing_text = function(url, ...) {
      if (is.null(texts[[url]])) stop("unexpected url ", url)
      texts[[url]]
    },
    sec_get_json = function(url, source, key, ...) {
      dir <- sub("index\\.json$", "", url)
      nm <- index_names[[key]] %||% character()
      list(directory = list(item = purrr::map(nm, \(n) list(name = n, type = "text.gif"))))
    },
    .env = env)
}

filings_ctx <- function(env = parent.frame()) {
  list(cache_dir = withr::local_tempdir(.local_envir = env), refresh = FALSE,
       current_season_year = 2030L,
       episodes = tibble::tibble(season_year = 2015:2018, is_episode = 2015:2018 == 2016L))
}

# One year: 10-Q (1000 words, q_matches matches) + 8-K EX-99.1 (1000 words,
# k_matches matches). Matches are spread so rate = (q + k) / 2000 * 10,000.
year_world <- function(y, q_matches, k_matches, sentence = warm) {
  q_acc <- sprintf("0000000123-%02d-000001", y %% 100)
  k_acc <- sprintf("0000000123-%02d-000002", y %% 100)
  list(
    filings = dplyr::bind_rows(
      filing_row("10-Q", paste0(y, "-03-30"), paste0(y, "-02-28"), q_acc),
      filing_row("8-K", paste0(y, "-03-10"), paste0(y, "-02-28"), k_acc,
                 items = "2.02,9.01")),
    texts = rlang::set_names(
      list(make_text(1000, rep(sentence, q_matches)),
           make_text(1000, rep(sentence, k_matches))),
      c(paste0(archive_dir(q_acc), "main.htm"), paste0(archive_dir(k_acc), "ex991.htm"))),
    index = rlang::set_names(list(c("main.htm", "ex991.htm")), k_acc))
}

test_that("rate is matches per 10,000 words across the season's documents", {
  w <- year_world(2016, 1, 2)  # 3 matches in 2,000 words
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  expect_equal(res$value, 15)
  expect_equal(res$detail[[1]]$rate, 15)
})

test_that("matched sentences are returned verbatim and de-duplicated", {
  w <- year_world(2016, 2, 1)  # same sentence 3 times across both documents
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  expect_equal(res$detail[[1]]$sentences[[1]], warm)
  expect_length(res$detail[[1]]$urls[[1]], 2L)
  expect_match(res$source_ref, "ex991.htm", fixed = TRUE)
})

test_that("terms are case-insensitive regex fragments", {
  w <- year_world(2016, 0, 0)
  w$texts[[2]] <- make_text(1000, "An UNSEASONABLY mild February.")
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  expect_equal(res$value, 1 / 2000 * 10000)
})

test_that("the 8-K is the first 2.02 filing inside the window; day 80 is ignored", {
  w <- year_world(2016, 1, 0)
  late <- filing_row("8-K", "2016-05-18", "2016-02-28", "0000000123-16-000009",
                     items = "2.02")  # day 80
  other <- filing_row("8-K", "2016-03-02", "2016-02-28", "0000000123-16-000008",
                      items = "5.02")  # in window, wrong item
  texts <- c(w$texts, rlang::set_names(list(make_text(1000, rep(warm, 50))),
                                       paste0(archive_dir("0000000123-16-000009"), "main.htm")))
  mock_filings(dplyr::bind_rows(w$filings[1, ], late, other), texts)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  # Only the 10-Q counts: 1 match / 1,000 words.
  expect_equal(res$value, 10)
  expect_equal(length(res$detail[[1]]$urls[[1]]), 1L)
})

test_that("find_earnings_8k boundary: day 75 is in, day 80 is out", {
  f <- function(days, items = "2.02", form = "8-K")
    filing_row(form, as.Date("2016-02-28") + days, "2016-02-28",
               sprintf("0000000123-16-%06d", days), items = items)
  q_end <- as.Date("2016-02-28")
  expect_equal(find_earnings_8k(f(75), q_end)$accession, "0000000123-16-000075")
  expect_equal(nrow(find_earnings_8k(f(80), q_end)), 0L)
  expect_equal(nrow(find_earnings_8k(f(10, items = "5.02"), q_end)), 0L)
  expect_equal(nrow(find_earnings_8k(f(10, form = "10-Q"), q_end)), 0L)
  expect_equal(nrow(find_earnings_8k(f(10, items = NA_character_), q_end)), 0L)
  # "12.02" must not count as item 2.02; the earliest qualifying filing wins.
  both <- dplyr::bind_rows(f(30), f(5), f(2, items = "12.02"))
  expect_equal(find_earnings_8k(both, q_end)$accession, "0000000123-16-000005")
  expect_equal(nrow(find_earnings_8k(f(-3), q_end)), 0L)
})

test_that("a year with no matching 10-Q/10-K is absent", {
  w <- year_world(2016, 1, 1)
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2015:2018, filings_ctx())
  expect_equal(res$season_year, 2016L)
  expect_type(res$season_year, "integer")
})

test_that("a quarter without an earnings 8-K still scores from the 10-Q alone", {
  w <- year_world(2016, 2, 0)
  mock_filings(w$filings[1, ], w$texts)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  expect_equal(res$value, 2 / 1000 * 10000)
})

test_that("amendments share a report_date: the earliest original is used", {
  w <- year_world(2016, 1, 0)
  amend <- filing_row("10-Q/A", "2016-04-30", "2016-02-28", "0000000123-16-000007")
  later <- filing_row("10-Q", "2016-04-15", "2016-02-28", "0000000123-16-000006")
  texts <- c(w$texts, rlang::set_names(list("x"), paste0(archive_dir("0000000123-16-000007"), "main.htm")),
             rlang::set_names(list("y"), paste0(archive_dir("0000000123-16-000006"), "main.htm")))
  mock_filings(dplyr::bind_rows(amend, later, w$filings[1, ]), texts)
  res <- test_filing_mentions(terms_params, 2016L, filings_ctx())
  expect_equal(res$value, 10)
})

test_that("EX-99 fallbacks: any EX-99, then primary doc; pre-2001 uses the .txt", {
  w <- year_world(2016, 0, 1)
  k_acc <- "0000000123-16-000002"
  k_url <- function(n) paste0(archive_dir(k_acc), n)
  texts <- w$texts
  # Real-world naming: exhibit 99.1 listed after 99.2 and the primary doc.
  names(texts)[2] <- k_url("x8kexhibit991.htm")
  mock_filings(w$filings, texts, rlang::set_names(
    list(c("main.htm", "x8kexhibit992.htm", "x8kexhibit991.htm")), k_acc))
  expect_equal(test_filing_mentions(terms_params, 2016L, filings_ctx())$value, 5)
  # No EX-99.1 but an EX-99.2 -> that one.
  names(texts)[2] <- k_url("ex992.htm")
  mock_filings(w$filings, texts, rlang::set_names(list(c("main.htm", "ex992.htm")), k_acc))
  expect_equal(test_filing_mentions(terms_params, 2016L, filings_ctx())$value, 5)
  # No EX-99 at all -> the primary doc.
  names(texts)[2] <- k_url("main.htm")
  mock_filings(w$filings, texts, rlang::set_names(list("main.htm"), k_acc))
  expect_equal(test_filing_mentions(terms_params, 2016L, filings_ctx())$value, 5)
  # Pre-2001: no primary doc and no index -> full-submission text.
  old <- dplyr::bind_rows(
    filing_row("10-K", "1999-04-30", "1999-02-28", "0000000123-99-000001", doc = NA),
    filing_row("8-K", "1999-03-10", "1999-02-28", "0000000123-99-000002", doc = NA,
               items = "2.02"))
  txt <- function(a) paste0("https://www.sec.gov/Archives/edgar/data/123/",
                            gsub("-", "", a), "/", a, ".txt")
  mock_filings(old, rlang::set_names(
    list(make_text(1000, warm), make_text(1000)),
    c(txt("0000000123-99-000001"), txt("0000000123-99-000002"))))
  expect_equal(test_filing_mentions(terms_params, 1999L, filings_ctx())$value, 5)
})

test_that("baseline is the leave-one-out mean of non-episode years; hit follows the deviation", {
  # Matches per filing pair 1, 4, 3 -> rates 10, 40, 30; 2018 has no filings.
  # A distinct sentence per year, so none is boilerplate (it would need 3 years).
  uniq <- c("alpha", "beta", "gamma")
  w <- purrr::pmap(list(c(2015, 2016, 2017), c(1, 4, 3), uniq), \(y, m, u)
    year_world(y, m, m, paste("Management noted warm weather", u, "hurt demand.")))
  filings <- dplyr::bind_rows(purrr::map(w, "filings"))
  texts <- purrr::flatten(purrr::map(w, "texts"))
  idx <- purrr::flatten(purrr::map(w, "index"))
  mock_filings(filings, texts, idx)
  res <- test_filing_mentions(terms_params, 2015:2018, filings_ctx())
  expect_equal(res$value, c(10, 40, 30))
  # 2015 baseline = 2017 only (2016 is an episode, itself excluded) = 30.
  expect_equal(res$baseline, c(30, 20, 10))
  expect_equal(res$deviation, c(-20, 20, 20))
  expect_equal(res$hit, c(FALSE, TRUE, TRUE))
})

test_that("hit is NA when there is no baseline", {
  w <- year_world(2016, 1, 1)
  mock_filings(w$filings, w$texts, w$index)
  ctx <- filings_ctx()
  ctx$episodes <- tibble::tibble(season_year = 2015:2018, is_episode = NA)
  res <- test_filing_mentions(terms_params, 2016L, ctx)
  expect_true(is.na(res$baseline))
  expect_true(is.na(res$hit))
})

test_that("an unknown ticker is absent and the registry has filing_mentions", {
  w <- year_world(2016, 1, 1)
  mock_filings(w$filings, w$texts, w$index)
  p <- list(tickers = c("T", "NOPE"), terms = "warm weather", expect = "present")
  res <- test_filing_mentions(p, 2016L, filings_ctx())
  expect_equal(res$detail[[1]]$ticker, "T")
  expect_identical(wc_test_registry()$filing_mentions, test_filing_mentions)
})

# Per-year worlds with a chosen sentence per filing pair (10-Q holds it).
sentence_world <- function(sentences_by_year) {
  w <- purrr::imap(sentences_by_year, function(sent, y) {
    y <- as.integer(y)
    ww <- year_world(y, 0, 0)
    ww$texts[[1]] <- make_text(1000, sent)
    ww
  })
  list(filings = dplyr::bind_rows(purrr::map(w, "filings")),
       texts = purrr::flatten(purrr::map(w, "texts")),
       index = purrr::flatten(purrr::map(w, "index")))
}

test_that("a sentence in 3 distinct years is boilerplate; one in 2 years is kept", {
  common <- "Our results depend on warm weather patterns."
  twice <- "Warm weather lifted spring sales."
  w <- sentence_world(list("2015" = c(common, twice), "2016" = c(common, twice),
                           "2017" = common, "2018" = "Nothing here."))
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2015:2018, filings_ctx())
  d <- function(y) res$detail[[which(res$season_year == y)]]
  expect_equal(d(2015)$sentences[[1]], twice)
  expect_equal(d(2015)$n_matches, 2L)
  expect_equal(d(2015)$n_boilerplate, 1L)
  # Only the kept match counts; the denominator is the full 2,000 words of both docs.
  expect_equal(res$value[res$season_year == 2015], 1 / 2000 * 10000)
  expect_equal(res$value[res$season_year == 2017], 0)
  expect_length(d(2017)$sentences[[1]], 0L)
})

test_that("boilerplate normalisation ignores digits, case, punctuation", {
  w <- sentence_world(list("2015" = "In fiscal 2015, warm weather hurt us.",
                           "2016" = "In FISCAL 2016 warm weather hurt us!",
                           "2017" = "In fiscal 2017, warm weather hurt us."))
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2015:2017, filings_ctx())
  expect_equal(res$value, c(0, 0, 0))
  expect_equal(purrr::map_int(res$detail, \(d) d$n_boilerplate), c(1L, 1L, 1L))
})

test_that("boilerplate is judged only within the evaluated years", {
  common <- "Our results depend on warm weather patterns."
  w <- sentence_world(list("2015" = common, "2016" = common, "2017" = common))
  mock_filings(w$filings, w$texts, w$index)
  res <- test_filing_mentions(terms_params, 2015:2016, filings_ctx())
  expect_equal(res$value, c(5, 5))
})

test_that("no per-ticker data gives an empty result, not an error", {
  w <- year_world(2016, 1, 1)
  mock_filings(w$filings, w$texts, w$index)
  unknown <- list(tickers = c("NOPE", "ALSO_NOPE"), terms = "warm weather", expect = "present")
  res <- test_filing_mentions(unknown, 2016L, filings_ctx())
  expect_equal(nrow(res), 0L)
  expect_named(res, c("season_year", "value", "baseline", "deviation", "hit", "source_ref", "detail"))
  none <- test_filing_mentions(terms_params, 2000:2001, filings_ctx())
  expect_equal(nrow(none), 0L)
  expect_named(none, names(res))
})

test_that("quarter start clips at month end instead of overflowing", {
  f <- dplyr::bind_rows(filing_row("10-Q", "2016-07-05", "2016-05-31", "a"),
                        filing_row("10-Q", "2016-03-05", "2016-02-29", "b"))
  q <- quarter_candidates(f)
  expect_equal(q$start, as.Date(c("2016-03-01", "2015-11-30")))
})

test_that("a 10-QT transition report covering Jan-Mar is the winter quarter (C1)", {
  # VFC 2018: after a fiscal-year change the Jan-Mar stub was filed as a
  # 10-QT; the only other candidate is the Oct-Dec 10-Q, which must lose.
  f <- dplyr::bind_rows(
    filing_row("10-Q", "2018-02-05", "2017-12-30", "0000000123-18-000001"),
    filing_row("10-QT", "2018-05-01", "2018-03-31", "0000000123-18-000002"))
  q <- winter_quarter(quarter_candidates(f), 2018L)
  expect_equal(q$end, as.Date("2018-03-31"))
  expect_equal(pick_periodic_filing(quarter_candidates(f), q$end)$form, "10-QT")
})

test_that("a refresh run still reads the filing index from cache (I10)", {
  w <- year_world(2016, 1, 1)
  mock_filings(w$filings, w$texts, w$index)
  seen <- new.env()
  local_mocked_bindings(sec_get_json = function(url, source, key, refresh = FALSE, ...) {
    seen$refresh <- c(seen$refresh, refresh)
    list(directory = list(item = list(list(name = "ex991.htm", type = "text.gif"))))
  })
  ctx <- filings_ctx()
  ctx$refresh <- TRUE
  test_filing_mentions(terms_params, 2016L, ctx)
  expect_identical(seen$refresh, FALSE)
})

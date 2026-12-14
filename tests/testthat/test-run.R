# Fakes mirror test-evaluate.R but carry a detail tibble with list columns, so
# the report's generic detail rendering and Mermaid escaping are exercised.
run_trigger <- function(params, years, ctx) tibble::tibble(
  season_year = 2001:2008,
  # 2004 (1.42) is a near miss of the 1.5 threshold; 2005 (1.2) is not.
  target_oni = c(1.6, 1.7, 1.8, 1.42, 1.2, 0, 2.1, NA), peak_oni = 0,
  is_episode = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE),
  status = c(rep("observed", 7), "provisional"),
  source_ref = "oni/table__2026-01-01.txt")
run_link <- function(hits) function(params, years, ctx) {
  # Reads one cached file, so the report's data-vintage table has a row.
  cache_fetch("oni", "table", function(dest) writeLines("x", dest), cache_dir = ctx$cache_dir)
  tibble::tibble(
  season_year = 2001:2008, value = ifelse(is.na(hits), NA_real_, 0), baseline = 0,
  deviation = ifelse(is.na(hits), NA_real_, ifelse(hits, 1, -1)), hit = hits,
  source_ref = "cache/a.json; https://example.com/x",
  # 2002 has NULL detail; 2003 has NA text/url; every other year is full.
  detail = lapply(2001:2008, function(y) if (y == 2002L) NULL else tibble::tibble(
    ticker = "AAA", rate = 0.5, earnings_date = as.Date("2005-02-01"),
    source_url = if (y == 2003L) NA_character_ else "https://example.com/d",
    sentences = list(c("Cold [sic] weather <b>hurt</b> sales.", "Second one.")),
    urls = list("https://example.com/f"))))
}
run_registry <- list(
  # Named as the real weather test so its method note and partial-season
  # wording are exercised in the report.
  weather_anomaly = run_link(c(TRUE, TRUE, FALSE, FALSE, TRUE, FALSE, TRUE, NA)),
  # 2006 is a non-episode year t2 cannot score: it goes in the collapsed block.
  t2 = run_link(c(TRUE, FALSE, NA, TRUE, FALSE, NA, TRUE, NA)))
run_triggers <- list(fake_trig = run_trigger)

run_fixture_chain <- function() {
  path <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "fake-chain.yml")
  writeLines(c("id: fake-chain", "title: 'Fake \"quoted\" chain'",
               "years:", "  from: 2001", "  to: 2008",
               "trigger:", "  type: fake_trig", "  params:", "    min_oni: 1.5", "links:",
               "  - id: l1", "    claim: 'Cold [sic] winter (really) \"yes\"'",
               "    test: weather_anomaly", "    params:", "      expect: positive",
               "  - id: l2", "    claim: Sales fall", "    test: t2",
               "    params:", "      expect: positive"), path)
  path
}
run_it <- function(root, render, now = NULL) {
  local_mocked_bindings(wc_params = function() utils::modifyList(
    wc_params_real(), list(output_root = root)))
  run_chain(run_fixture_chain(), render = render,
            ctx_overrides = list(current_season_year = 2008L,
                                 cache_dir = withr::local_tempdir()),
            registry = run_registry, triggers = run_triggers)
}
wc_params_real <- weatherchains:::wc_params

test_that("two runs in the same second get separate directories", {
  tmp <- withr::local_tempdir()
  t0 <- as.POSIXct("2026-12-11 10:00:00", tz = "UTC")
  a <- new_output_dir("x", root = tmp, now = t0)
  b <- new_output_dir("x", root = tmp, now = t0)
  expect_false(a == b)
  expect_true(dir.exists(a) && dir.exists(b))
  expect_match(b, "-2$")
  expect_match(basename(a), "^[0-9]{8}-[0-9]{6}$")
  expect_match(new_output_dir("x", root = tmp, now = t0), "-3$")
})

test_that("new_output_dir gives up after the attempt cap rather than looping", {
  tmp <- withr::local_tempdir()
  t0 <- as.POSIXct("2026-12-11 10:00:00", tz = "UTC")
  for (i in seq_len(output_dir_max_attempts)) new_output_dir("x", root = tmp, now = t0)
  expect_error(new_output_dir("x", root = tmp, now = t0), "output director")
})

test_that("render = FALSE writes results and the chain YAML copy only", {
  root <- withr::local_tempdir()
  dir <- run_it(root, render = FALSE)
  expect_true(startsWith(normalizePath(dir), normalizePath(root)))
  expect_setequal(list.files(dir), c("results.rds", "fake-chain.yml"))
  res <- readRDS(file.path(dir, "results.rds"))
  expect_named(res$links, c("l1", "l2"))
  expect_equal(res$run_meta$current_season_year, 2008L)
})

test_that("a failed render errors with Quarto's message", {
  skip_if(Sys.which("quarto") == "")
  root <- withr::local_tempdir()
  local_mocked_bindings(report_template = function() {
    p <- withr::local_tempfile(fileext = ".qmd", .local_envir = globalenv())
    writeLines(c("---", "title: x", "---", "```{r}", "stop('boom-marker')", "```"), p)
    p
  })
  expect_error(run_it(root, render = TRUE), "boom-marker")
})

test_that("the rendered report has the diagram and chain probability", {
  skip_if(Sys.which("quarto") == "")
  root <- withr::local_tempdir()
  dir <- run_it(root, render = TRUE)
  html_path <- file.path(dir, "report.html")
  expect_true(file.exists(html_path))
  html <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
  expect_match(html, "flowchart LR", fixed = TRUE)
  expect_match(html, "Chain probability", fixed = TRUE)
  expect_match(html, "#quot;", fixed = TRUE)
  expect_match(html, "Data vintage", fixed = TRUE)
  expect_match(html, "Cold \\[sic\\] weather", fixed = FALSE)
  expect_match(html, "2005-02-01", fixed = TRUE)
  expect_no_match(html, "<li>NA</li>", fixed = TRUE)
})

# One render shared by the report-content tests below (rendering is slow).
rendered_html <- local({
  html <- NULL
  function() {
    if (is.null(html)) {
      root <- withr::local_tempdir(.local_envir = globalenv())
      dir <- run_it(root, render = TRUE)
      html <<- paste(readLines(file.path(dir, "report.html"), warn = FALSE), collapse = "\n")
    }
    html
  }
})

test_that("the report has a Trigger section with episodes, near misses and the ONI file (I6)", {
  skip_if(Sys.which("quarto") == "")
  html <- rendered_html()
  expect_match(html, "id=\"trigger\"")
  expect_match(html, "Near misses", fixed = TRUE)
  # Two decimals, as published: 1.49 must not read as "1.5".
  expect_match(html, "2004 (1.42)", fixed = TRUE)
  expect_no_match(html, "2005 (1.20)", fixed = TRUE)
  expect_match(html, "oni/table__2026-01-01.txt", fixed = TRUE)
})

test_that("the report reads cleanly: vintage table, collapsed extras, dashes, chain title (I7)", {
  skip_if(Sys.which("quarto") == "")
  html <- rendered_html()
  # Quarto curls the quotes; the title text is the chain's, not a fixed one.
  expect_match(html, "<title>Fake .quoted. chain</title>")
  expect_match(html, "<summary>\\s*Other years \\(1, not scored\\)")
  expect_match(html, "<summary>\\s*Sources \\(")
  expect_match(html, "<td[^>]*>NOAA CPC ONI</td>")
  expect_match(html, "table__[0-9-]+\\.txt")
  expect_no_match(html, "<td[^>]*>NA</td>")
  expect_match(html, "–", fixed = TRUE)
})

test_that("warnings during evaluation are kept in run_meta, re-emitted, and shown (I8)", {
  root <- withr::local_tempdir()
  local_mocked_bindings(wc_params = function() utils::modifyList(
    wc_params_real(), list(output_root = root)))
  warn_link <- function(params, years, ctx) {
    warning("prices/XRT: fetch failed, using cached copy from 2026-01-01", call. = FALSE)
    run_registry$weather_anomaly(params, years, ctx)
  }
  render <- Sys.which("quarto") != ""
  expect_warning(
    dir <- run_chain(run_fixture_chain(), render = render,
                     ctx_overrides = list(current_season_year = 2008L,
                                          cache_dir = withr::local_tempdir()),
                     registry = list(weather_anomaly = warn_link, t2 = run_registry$t2),
                     triggers = run_triggers),
    "using cached copy")
  res <- readRDS(file.path(dir, "results.rds"))
  expect_equal(res$run_meta$warnings,
               "prices/XRT: fetch failed, using cached copy from 2026-01-01")
  if (render) {
    html <- paste(readLines(file.path(dir, "report.html"), warn = FALSE), collapse = "\n")
    expect_match(html, "Warnings during this run", fixed = TRUE)
    expect_match(html, "prices/XRT: fetch failed", fixed = TRUE)
  }
})

test_that("the current-episode panel shows what data is already in (I12)", {
  skip_if(Sys.which("quarto") == "")
  html <- rendered_html()
  expect_match(html, "What.s in so far")
  # 2008 is pending for both links: weather has no value yet (partial
  # season); the other link has detail data to show.
  expect_match(html, "partial season", fixed = TRUE)
  expect_match(html, "rate 0.5; earnings_date 2005-02-01", fixed = TRUE)
})

test_that("each link states how it is scored (I5)", {
  skip_if(Sys.which("quarto") == "")
  html <- rendered_html()
  expect_match(html, "How this link is scored:", fixed = TRUE)
  expect_match(html, "fixed 1991-2020 regional normal", fixed = TRUE)
  expect_no_match(html, "mean of non-episode years excluding the year being evaluated", fixed = TRUE)
})

test_that("the diagram counts the provisional episode apart (m3)", {
  skip_if(Sys.which("quarto") == "")
  # Fixture: 4 observed episodes (2001-2003, 2007) and provisional 2008.
  expect_match(rendered_html(), "4 episodes + 1 provisional", fixed = TRUE)
})

test_that("the chain probability is annotated when a link has too few years (m4)", {
  skip_if(Sys.which("quarto") == "")
  html <- rendered_html()
  # Both fixture links have n >= 3, so no caution here.
  expect_no_match(html, "prior dominates", fixed = TRUE)
  root <- withr::local_tempdir()
  local_mocked_bindings(wc_params = function() utils::modifyList(
    wc_params_real(), list(output_root = root, min_evaluable = 10L)))
  dir <- run_chain(run_fixture_chain(), render = TRUE,
                   ctx_overrides = list(current_season_year = 2008L,
                                        cache_dir = withr::local_tempdir()),
                   registry = run_registry, triggers = run_triggers)
  thin <- paste(readLines(file.path(dir, "report.html"), warn = FALSE), collapse = "\n")
  expect_match(thin, "l1, l2 have fewer than 10 evaluable years", fixed = TRUE)
  expect_match(thin, "prior dominates", fixed = TRUE)
})

test_that("the report lists the loaded package versions (I13)", {
  skip_if(Sys.which("quarto") == "")
  expect_match(rendered_html(), "loaded for this run", fixed = TRUE)
})

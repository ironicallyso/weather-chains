# weather-chains v1 Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Run a YAML-defined weather → outcome causal chain (first: strong El Niño → warm winter → outerwear revenue → management cites weather → stock reaction), test each link against free public data, and render a versioned, readable Quarto report with episode tallies and chained conditional probabilities.

**Architecture:** A small local R package (`weatherchains`) loaded with `pkgload`. Chain files (`chains/*.yaml`) name a trigger and an ordered list of links. Each link names a test type from a registry. A test returns one row per season-year. A generic evaluator adds the upstream/episode bookkeeping, the tallies, the Beta-Binomial probabilities and the verdicts. `run_chain()` saves the results and renders `inst/report/chain_report.qmd` into a new timestamped folder under `outputs/`.

**Tech Stack:** R 4.5, tidyverse, yaml, httr2, jsonlite, rvest/xml2, quantmod (Yahoo prices) with a Stooq CSV fallback, testthat 3e (`testthat::test_local()`), Quarto CLI 1.9 (called with `system2`), renv.

**Spec:** `docs/superpowers/specs/2026-12-11-weather-chains-design.md` (read it before starting any task).

## Global Constraints

- Free/public data only: NOAA CPC ONI, NOAA nClimDiv, SEC EDGAR (`data.sec.gov`, `www.sec.gov/Archives`), Yahoo/Stooq daily prices.
- tidyverse style. **Parameters go at the top of each file** as named constants, or in `wc_params()`. No magic numbers in function bodies.
- Comments explain *why*, not *what*.
- Generated outputs go to `outputs/` and are **never overwritten**. Each run gets a new folder.
- The SEC User-Agent comes from the env var `WC_SEC_USER_AGENT` (set in a git-ignored `.Renviron`). It is never hard-coded or committed, and no request goes to the SEC without it.
- The tally unit is the **episode (season-year)**, not ticker × year. Multi-ticker links average the per-ticker deviations into one row per year.
- Season-year convention: the winter of Dec 2015–Feb 2016 is `season_year = 2016` (the year containing January).
- Prior: Beta(1, 1). Credible levels: 0.80 and 0.95. A link is **held** when the conditional hits are > half of the evaluable n **and** n ≥ 3; it is **too_few** when n < 3; otherwise it is **broke**.
- Every link reports both the **conditional tally** (years where upstream held; this one decides the verdict) and the **end-to-end tally** (trigger episodes where this link and every earlier one hit).
- Hit rules compare against the subject's own baseline: the mean of non-episode years, excluding the year being evaluated.
- Pre-2009 revenue is text-extracted into `inst/extdata/manual_revenue.csv` for the worked-example tickers only. Each row is flagged `method = "text-extracted"` and has a `source_url`.
- The current season is **provisional** until the DJF ONI is published. Missing data in the current season means `pending`. Missing data in a past season means `not_evaluable`. Neither one ever counts as a `miss`.
- No `devtools`/`roxygen2` (they're not installed). NAMESPACE is hand-written with `exportPattern("^[^.]")`.

## Review Focus

1. **A source is down or rate-limited** (SEC returns 403/429, Yahoo fails). Expected: the cached copy is used with a warning, or the Stooq fallback is used for prices. Never a silent empty result → tests in Task 5 and Task 11.
2. **`WC_SEC_USER_AGENT` is unset.** Expected: a clear error naming the env var before any HTTP call → test in Task 8.
3. **A ticker has no data for early years** (BURL before 2013, COLM before 1998). Expected: those years are `not_evaluable`, do not count toward n, and are not misses → test in Task 4.
4. **The current winter is only partly observed** (December data only). Expected: the weather link is `pending` for the current year and doesn't use a partial-season average → test in Task 7.
5. **Two runs in the same second, or a re-run of the same chain.** Expected: a second, separate output folder is created. Nothing is overwritten → test in Task 12.

---

## File Structure

```
DESCRIPTION, NAMESPACE, .gitignore, .Rbuildignore, README.md, renv.lock
R/params.R            wc_params(): all tunable constants
R/chain_spec.R        read_chain(): parse + validate YAML
R/probability.R       beta_posterior(), link_verdict(), welch_effect(), chain_probability()
R/evaluate.R          test registry, evaluate_chain(), tally helpers
R/cache.R             cache_fetch(): dated raw-download cache
R/source_oni.R        fetch_oni(), parse_oni()
R/trigger_enso.R      trigger_enso_episode()
R/source_climdiv.R    fetch_climdiv_tavg(), parse_climdiv()
R/test_weather.R      test_weather_anomaly()
R/source_sec.R        sec_user_agent(), sec_get_json(), ticker_cik(), list_filings(), fetch_companyfacts(), fetch_filing_text()
R/quarters.R          winter_quarter(): fiscal-quarter ↔ season alignment
R/test_revenue.R      test_revenue_change(), find_revenue_candidates()
R/test_filings.R      test_filing_mentions()
R/source_prices.R     fetch_prices()
R/test_returns.R      test_abnormal_return()
R/run.R               run_chain(), new_output_dir()
inst/extdata/regions.csv            region → NOAA state codes
inst/extdata/enso_events.csv        curated: season_year, first_advisory_date, status_note, source_url
inst/extdata/manual_revenue.csv     curated pre-XBRL revenue
inst/report/chain_report.qmd        report template
chains/elnino-winter-apparel.yaml
chains/elnino-gas-utilities.yaml    second chain, YAML only
tests/testthat/fixtures/            small synthetic sample files per source
tests/testthat/test-*.R
```

The curated CSVs are a deliberate choice. CPC advisory dates and pre-2009 revenue can't be scraped reliably, so a small hand-checked file with source URLs is more inspectable than a fragile scraper.

---

### Task 1: Package scaffold and parameters

**Files:**
- Create: `DESCRIPTION`, `NAMESPACE`, `.gitignore`, `.Rbuildignore`, `README.md`, `R/params.R`, `tests/testthat.R`, `tests/testthat/test-params.R`, `outputs/.gitkeep`, `data/raw/.gitkeep`

**Interfaces:**
- Produces: `wc_params() -> list` with exactly these names and values: `prior = c(1, 1)`, `cred_levels = c(0.80, 0.95)`, `min_evaluable = 3L`, `prob_draws = 10000L`, `seed = 20261211L`, `normal_period = c(1991L, 2020L)`, `cache_dir = "data/raw"`, `output_root = "outputs"`, `sec_ua_env = "WC_SEC_USER_AGENT"`, `default_first_year = 1951L`, `earnings_8k_max_days = 75L`, `ar_estimation_days = 250L`, `ar_z = 1.96`.

- [ ] **Step 1: Write the failing test** `tests/testthat/test-params.R`

```r
test_that("wc_params exposes the spec's fixed values", {
  p <- wc_params()
  expect_equal(p$prior, c(1, 1))
  expect_equal(p$cred_levels, c(0.80, 0.95))
  expect_identical(p$min_evaluable, 3L)
  expect_identical(p$sec_ua_env, "WC_SEC_USER_AGENT")
})
```

- [ ] **Step 2: Run it and verify it fails.** Run: `Rscript -e 'testthat::test_local(filter="params")'`. Expected: FAIL (no package or function yet).
- [ ] **Step 3: Create the scaffold.** `DESCRIPTION`: Package `weatherchains`, Version 0.0.1, Imports dplyr, tidyr, purrr, readr, stringr, tibble, lubridate, yaml, httr2, jsonlite, rvest, xml2, quantmod. Suggests testthat (>= 3.0.0), withr. `Config/testthat/edition: 3`. `NAMESPACE`: `exportPattern("^[^.]")` only; call imported functions as `pkg::fn` rather than writing importFrom lines. `.gitignore`: `.Renviron`, `.Rhistory`, `.Rproj.user/`, `data/raw/*`, `!data/raw/.gitkeep`, `outputs/*`, `!outputs/.gitkeep`, `renv/library/`. Implement `wc_params()` in `R/params.R`. README: what it is, how to set `WC_SEC_USER_AGENT` in `.Renviron` (format `"your-name your-email"`), and the `run_chain()` usage line.
- [ ] **Step 4: Run it and verify it passes** (same command). Expected: PASS.
- [ ] **Step 5: Initialise renv.** Run `Rscript -e 'renv::init(bare = TRUE); renv::install(c("tidyverse","yaml","httr2","jsonlite","rvest","xml2","quantmod","testthat","withr","pkgload")); renv::snapshot(type = "explicit")'`. Expected: `renv.lock` exists. Re-run the tests: PASS.
- [ ] **Step 6: Commit.** `git add -A && git commit -m "feat: package scaffold and parameters"`

### Task 2: Chain file reader and validator

**Files:** Create `R/chain_spec.R`, `tests/testthat/test-chain_spec.R`, `tests/testthat/fixtures/chain_valid.yaml`, `tests/testthat/fixtures/chain_bad_test.yaml`

**Interfaces:**
- Consumes: `wc_test_registry()` from Task 4. For this task, validate against a `known_tests` argument.
- Produces: `read_chain(path, known_tests = names(wc_test_registry())) -> list(id, title, years = list(from, to), trigger = list(type, params), links = list of list(id, claim, test, params))`, with class `"wc_chain"`. `years$to` defaults to `NA` (meaning the current season). `years$from` defaults to `wc_params()$default_first_year`.

- [ ] **Step 1: Write the failing tests.**

```r
test_that("valid chain parses with defaults", {
  ch <- read_chain(test_path("fixtures/chain_valid.yaml"), known_tests = c("weather_anomaly","revenue_change"))
  expect_s3_class(ch, "wc_chain")
  expect_equal(ch$id, "test-chain")
  expect_length(ch$links, 2)
  expect_equal(ch$years$from, 1951L)
})
test_that("unknown test type is rejected with its link id", {
  expect_error(read_chain(test_path("fixtures/chain_bad_test.yaml"), known_tests = "weather_anomaly"),
               "link 'revenue_miss'.*unknown test 'nope'")
})
test_that("duplicate link ids and missing expect are rejected", {
  # build in a temp file via withr::local_tempfile + yaml::write_yaml
  # expect_error(..., "duplicate link id") ; expect_error(..., "needs params\\$expect")
})
```

(The third test writes two small YAMLs into temp files. Fill in the two `expect_error` calls exactly as commented.)

- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="chain_spec")'`
- [ ] **Step 3: Implement `read_chain()`.** Required fields: `id`, `trigger$type`, at least one link. Each link needs `id`, `claim`, `test`, and `params$expect` ∈ {positive, negative, present}. Errors name the link id.
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.** `git commit -am "feat: chain YAML reader and validation"` (add the new files first).

### Task 3: Probability and verdict functions

**Files:** Create `R/probability.R`, `tests/testthat/test-probability.R`

**Interfaces:**
- Produces:
  - `beta_posterior(hits, n, prior = wc_params()$prior, levels = wc_params()$cred_levels) -> tibble(hits, n, mean, lo80, hi80, lo95, hi95)`. Uses Beta(prior[1] + hits, prior[2] + n − hits), with equal-tailed intervals from `qbeta`.
  - `link_verdict(hits, n, min_evaluable = wc_params()$min_evaluable) -> chr` ∈ {"held","broke","too_few"}.
  - `welch_effect(dev_upstream, dev_other) -> tibble(estimate, lo95, hi95, n1, n2)`. This is the mean difference from `t.test(var.equal = FALSE)`. It returns NA columns when either group has fewer than 2 values.
  - `chain_probability(link_counts, draws = wc_params()$prob_draws, seed = wc_params()$seed) -> tibble(mean, lo80, hi80, lo95, hi95)`. `link_counts` is a tibble(hits, n) with one row per link. It draws each link's posterior and multiplies across links, per draw.

- [ ] **Step 1: Write the failing tests.**

```r
test_that("beta posterior matches closed form", {
  b <- beta_posterior(3, 4)
  expect_equal(b$mean, 4/6)
  expect_equal(b$lo95, qbeta(0.025, 4, 2))
  expect_equal(b$hi80, qbeta(0.90, 4, 2))
})
test_that("verdict rule: strict majority and n >= 3", {
  expect_equal(link_verdict(2, 3), "held")
  expect_equal(link_verdict(2, 4), "broke")   # 2/4 is not a majority
  expect_equal(link_verdict(2, 2), "too_few")
  expect_equal(link_verdict(0, 0), "too_few")
})
test_that("welch_effect is NA with <2 per group", {
  expect_true(is.na(welch_effect(c(1), c(1, 2, 3))$estimate))
})
test_that("chain probability is a reproducible product of link posteriors", {
  lc <- tibble::tibble(hits = c(4, 3), n = c(5, 4))
  a <- chain_probability(lc); b <- chain_probability(lc)
  expect_equal(a, b)
  expect_equal(a$mean, (5/7) * (4/6), tolerance = 0.01)
})
```

- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="probability")'`
- [ ] **Step 3: Implement the four functions.** `chain_probability` uses `withr::with_seed(seed, ...)`.
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 4: Test registry and chain evaluator

**Files:** Create `R/evaluate.R`, `tests/testthat/test-evaluate.R`

**Interfaces:**
- Consumes: `read_chain()` (Task 2) and all of Task 3.
- **Test-function contract** (every `test_*` in Tasks 7, 9, 10 and 11 follows it): `function(params, years, ctx) -> tibble(season_year <int>, value <dbl>, baseline <dbl>, deviation <dbl>, hit <lgl>, source_ref <chr>, detail <list>)`. It returns one row per season-year in `years` that has data. A year with no data is either omitted or has `hit = NA`. `ctx` is `list(cache_dir, refresh, current_season_year, episodes)`, where `episodes` is the trigger output, so tests can compute non-episode baselines.
- **Trigger contract:** `function(params, years, ctx) -> tibble(season_year <int>, peak_oni <dbl>, is_episode <lgl>, status <chr: "observed"|"provisional">)`.
- Produces:
  - `wc_test_registry() -> named list` with test name → function. In this task it holds only names. Tasks 7–11 register `weather_anomaly`, `revenue_change`, `filing_mentions` and `abnormal_return`. Triggers come from `wc_trigger_registry()` (`enso_episode`).
  - `evaluate_chain(chain, ctx_overrides = list(), registry = wc_test_registry(), triggers = wc_trigger_registry()) -> list(chain, episodes, links = list of link results, chain_prob, run_meta)`.
  - Each **link result** is `list(id, claim, test, params, table, conditional, end_to_end, base_rate, lift, verdict, effect, flag)`:
    - `table` is all years: `season_year, is_episode, upstream_held, value, baseline, deviation, hit, status, source_ref, detail`.
    - `status` ∈ {hit, miss, pending, not_evaluable}.
    - `conditional` = `beta_posterior()` over years where `upstream_held & status %in% c("hit","miss")`.
    - `base_rate` = the same, over years where `!upstream_held`.
    - `lift` is a tibble(mean, lo80, hi80) of `conditional − base_rate`, from posterior draws with the shared seed.
    - `end_to_end` = tibble(hits, n): the number of trigger episodes where this link and every earlier link hit, out of all observed trigger episodes.
    - `verdict` = `link_verdict()` on the conditional counts. It is "pending" if every conditional year is pending.
    - `effect` = `welch_effect(deviation | upstream_held, deviation | !upstream_held)`.
    - `flag` = TRUE when the verdict and the statistics disagree. That means verdict "held" and the effect 95% CI includes 0 or has the wrong sign, or verdict "broke" and the 95% CI excludes 0 in the expected direction.
  - `upstream_held` for link 1 is `is_episode`. For link k it is link k−1's `hit` (NA → FALSE).
  - `status`: `hit` / `miss` from `hit`. A NA hit in `ctx$current_season_year` is `pending`, otherwise `not_evaluable`.
  - `chain_prob` = `chain_probability()` over the links' conditional (hits, n), plus `observed_end_to_end` = the last link's `end_to_end`.

- [ ] **Step 1: Write the failing tests** with a fake registry (closures returning fixed tibbles):

```r
fake_trigger <- function(params, years, ctx) tibble::tibble(
  season_year = 2001:2008, peak_oni = 0, is_episode = c(T,T,T,F,F,F,T,T),
  status = c(rep("observed", 7), "provisional"))
fake_link <- function(hits) function(params, years, ctx) tibble::tibble(
  season_year = 2001:2008, value = 0, baseline = 0, deviation = ifelse(hits, 1, -1),
  hit = hits, source_ref = "x", detail = list(NULL))
# link1 hits: T,T,F, F,T,F, T,NA(current) ; link2 hits: T,F,NA, T,F,F, T,NA
test_that("conditional uses upstream-held years and excludes pending/not_evaluable", { ... })
```

Exact assertions for this fixture (with `ctx_overrides = list(current_season_year = 2008L)` and the chain built in-memory as a `wc_chain` with the two fake links):
  - link1 conditional: upstream = episodes {2001,2002,2003,2007} evaluable (2008 pending) → hits 3, n 4. base_rate over {2004,2005,2006} → hits 1, n 3. verdict "held".
  - link2 conditional: upstream = link1 hits {2001,2002,2005,2007}. Their link2 hits are T,F,F,T → hits 2, n 4 → verdict "broke". 2003 is not upstream, and NA there means `not_evaluable`.
  - link2 `end_to_end`: episodes where both hit, {2001,2007} → hits 2. n = 4 observed episodes (2001, 2002, 2003, 2007; provisional 2008 excluded).
  - link1 table status for 2008 is "pending". Link2 table status for 2003 is "not_evaluable".
  - **Review Focus 3:** add a third fake link returning rows only for 2005–2008. Assert that years 2001–2004 have status "not_evaluable" and that its conditional n counts no year before 2005.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="evaluate")'`
- [ ] **Step 3: Implement the registries and `evaluate_chain()`.** `run_meta` = list(time, params = wc_params(), chain_file, R version, package versions from `renv::lockfile_read` if present).
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 5: Raw-download cache

**Files:** Create `R/cache.R`, `tests/testthat/test-cache.R`

**Interfaces:**
- Produces: `cache_fetch(source, key, fetch_fn, ext = "txt", refresh = FALSE, cache_dir = wc_params()$cache_dir) -> chr path`.
  - It writes to `<cache_dir>/<source>/<key>__<YYYY-MM-DD>.<ext>`. `fetch_fn(dest_path)` writes the file.
  - With `refresh = FALSE`, it returns the newest existing file without calling `fetch_fn`.
  - If `fetch_fn` errors and an older file exists, it warns `"<source>/<key>: fetch failed, using cached copy from <date>"` and returns that file. With no cached copy, it errors with the source and key in the message.

- [ ] **Step 1: Write the failing tests** (use `withr::local_tempdir()`):
  - The first call invokes `fetch_fn` once. The second call with `refresh = FALSE` doesn't invoke it (count with a closure counter).
  - `refresh = TRUE` with a failing `fetch_fn` and an existing file: `expect_warning(..., "fetch failed, using cached copy")`, and the returned path is the old file. *(Review Focus 1)*
  - A failing `fetch_fn` with no file: `expect_error(..., "oni/table")` when called with source `"oni"` and key `"table"`.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="cache")'`
- [ ] **Step 3: Implement it.** If two files exist on the same date, the newer one replaces it. A raw cache is not an "output" under the never-overwrite rule.
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 6: ONI source and the El Niño trigger

**Files:** Create `R/source_oni.R`, `R/trigger_enso.R`, `inst/extdata/enso_events.csv`, `tests/testthat/fixtures/oni_sample.txt`, `tests/testthat/test-oni.R`

**Interfaces:**
- Consumes: `cache_fetch()`.
- Produces:
  - `parse_oni(path) -> tibble(season <chr>, year <int>, anom <dbl>)`. The source is `https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt`, with whitespace-separated columns `SEAS YR TOTAL ANOM`.
  - `fetch_oni(refresh = FALSE) -> tibble` (the parsed version).
  - `trigger_enso_episode(params, years, ctx)` follows the trigger contract.
    - `params`: `min_oni` (dbl) and `season` (e.g. "DJF").
    - A year is an episode when that season's `anom >= min_oni` in `season_year`. DJF in the file is labelled with the January year, which matches the season-year convention.
    - `peak_oni` = the max `anom` across the seasons from JJA (prior year) to the target season.
    - For `ctx$current_season_year`, when the target season is absent: `status = "provisional"`, and `is_episode` comes from `enso_events.csv` (`status_note == "el_nino_strong"`). If there's no CSV row, the latest observed season's anom is compared with `min_oni`.
- `enso_events.csv` columns: `season_year, first_advisory_date, status_note, source_url`. Seed it with one row per strong episode in the EDGAR era (1998, 2010, 2016, 2024) and the current 2027 row. The implementer looks up each first "El Niño Advisory" date in the CPC ENSO diagnostic discussion archive (`https://www.cpc.ncep.noaa.gov/products/analysis_monitoring/enso_disc_*`) and records the URL. Leave the date blank where none is found.

- [ ] **Step 1: Write the failing tests** on a synthetic fixture (don't use real values in assertions). The fixture has rows for 2014–2017 with DJF anom 0.5, 0.6, 2.5, −0.3, plus 2018 with only OND −0.9.
  - `parse_oni` returns 5+ rows with the right types.
  - The trigger with `min_oni = 1.5, season = "DJF"`, years 2014:2017 → `is_episode` F,F,T,F, all "observed".
  - With `current_season_year = 2018` and a temp events CSV containing `2018,,el_nino_strong,x` → the 2018 row is `is_episode = TRUE, status = "provisional"`.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="oni")'`
- [ ] **Step 3: Implement it** and register `enso_episode` in `wc_trigger_registry()`. The events-CSV path is a parameter at the top of `trigger_enso.R` (default `system.file("extdata/enso_events.csv", package = "weatherchains")`), and tests can override it through `ctx$enso_events_path`.
- [ ] **Step 4: Run them and verify they pass.** Then do a live smoke check: `Rscript -e 'pkgload::load_all(); print(tail(fetch_oni()))'`. Expected: recent seasons through late 2026.
- [ ] **Step 5: Fill in `enso_events.csv`** from the CPC archive (dates and URLs), then commit.

### Task 7: nClimDiv weather and `weather_anomaly`

**Files:** Create `R/source_climdiv.R`, `R/test_weather.R`, `inst/extdata/regions.csv`, `tests/testthat/fixtures/climdiv_sample.txt`, `tests/testthat/test-weather.R`

**Interfaces:**
- Produces:
  - `parse_climdiv(path) -> tibble(state_code <chr>, element <chr>, year <int>, month <int>, value <dbl>)`, in long format with `-99.90` → NA. The source is the newest `climdiv-tmpcst-v1.0.0-*` file listed at `https://www.ncei.noaa.gov/pub/data/cirs/climdiv/`. **Confirm the fixed-width layout against `state-readme.txt` in that directory** before coding: expected 3-char state code, 1-char division, 2-char element, 4-char year, then 12 × 7-char monthly values.
  - `fetch_climdiv_tavg(refresh = FALSE)`.
  - `test_weather_anomaly(params, years, ctx)` follows the test contract.
    - `params`: `regions` (names from `regions.csv`), `months` (e.g. 12, 1, 2), `expect`, and optional `threshold` (default 0).
    - December belongs to the following season-year.
    - `value` = the mean over the region's states of the seasonal mean temperature.
    - `baseline` = the mean of `value` over `wc_params()$normal_period`.
    - `deviation = value − baseline`. `hit` = deviation > threshold (positive) or < −threshold (negative).
    - A season with any month missing gets `hit = NA`.
    - `source_ref` = the cached file name.
- `regions.csv`: `region, state_code, state_name`, covering `northeast`, `midwest`, `upper_midwest`, `southeast`, `south_central`, `west`, using NOAA's state codes from the readme.

- [ ] **Step 1: Write the failing tests** on a synthetic fixture with two states and a few years, including a year that has only December.
  - `parse_climdiv` gives the right row count and NA handling.
  - The anomaly sign is correct for a warm year (constructed so the deviation is +2) → `hit = TRUE` with expect positive.
  - **Review Focus 4:** the year with only December present → `hit` is NA, not computed from December alone.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="weather")'`
- [ ] **Step 3: Implement it and register `weather_anomaly`.** (For the fixture test only, the normal-period param can be overridden through `params$normal_period`.)
- [ ] **Step 4: Run them and verify they pass.** Live smoke: `fetch_climdiv_tavg()` returns data back to 1895.
- [ ] **Step 5: Commit.**

### Task 8: SEC EDGAR client and winter-quarter alignment

**Files:** Create `R/source_sec.R`, `R/quarters.R`, `tests/testthat/fixtures/submissions_sample.json`, `tests/testthat/fixtures/companyfacts_sample.json`, `tests/testthat/test-sec.R`

**Interfaces:**
- Produces:
  - `sec_user_agent() -> chr`. It errors with `"Set WC_SEC_USER_AGENT in .Renviron"` when the variable is unset or empty.
  - `sec_get_json(url, source, key, refresh = FALSE) -> list`. It calls `sec_user_agent()` **first**, then fetches through `cache_fetch()` with an httr2 request that sets the user agent and a 0.15 s throttle (SEC limit is 10 req/s, set as a constant at the top of the file).
  - `ticker_cik(ticker) -> chr` (10-digit, zero-padded) from `https://www.sec.gov/files/company_tickers.json`.
  - `list_filings(cik) -> tibble(form, filing_date <date>, report_date <date>, accession, primary_doc, items, url)` from `https://data.sec.gov/submissions/CIK<cik>.json`, including the paged `filings$files` entries for older history.
  - `fetch_companyfacts(cik) -> tibble(tag, start <date>, end <date>, val <dbl>, form, filed <date>, accn)` for the USD revenue tags `Revenues`, `RevenueFromContractWithCustomerExcludingAssessedTax`, `SalesRevenueNet` and `SalesRevenueGoodsNet`.
  - `fetch_filing_text(url) -> chr`: main-document plain text (rvest `html_text2`), cached under `sec_text/`.
  - `winter_quarter(periods, season_year) -> one row of periods`. `periods` has `start` and `end` columns and contains only ~3-month periods (80–100 days). It picks the period with the greatest day-overlap with Dec 1 (season_year − 1) through the end of Feb (season_year). Ties go to the earlier period.

- [ ] **Step 1: Write the failing tests.**
  - **Review Focus 2:** `withr::local_envvar(WC_SEC_USER_AGENT = "")`, then `expect_error(sec_get_json("https://data.sec.gov/x", "t", "k"), "WC_SEC_USER_AGENT")`, and assert no HTTP call was made. Pass `fetch_fn` through a mockable internal (`local_mocked_bindings`) whose call count stays 0.
  - `list_filings` on the fixture parses forms, dates and items.
  - `winter_quarter`: given periods (Oct 1–Dec 31, Jan 1–Mar 31) for season 2016, it picks Jan–Mar (59 overlap days vs 31). Given a retailer-style (Nov 1–Jan 31, Feb 1–Apr 30), it picks Nov–Jan.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="sec")'`
- [ ] **Step 3: Implement it.**
- [ ] **Step 4: Run them and verify they pass.** Live smoke (needs `.Renviron`): `ticker_cik("COLM")` returns `"0001050797"`.
- [ ] **Step 5: Commit.**

### Task 9: `revenue_change`, including pre-2009 text-extracted revenue

**Files:** Create `R/test_revenue.R`, `inst/extdata/manual_revenue.csv`, `tests/testthat/test-revenue.R`

**Interfaces:**
- Consumes: Task 8, and `ctx$episodes`.
- Produces:
  - `find_revenue_candidates(text) -> tibble(line, numbers <list>)`. These are lines matching `(?i)net (sales|revenues?)|total revenues?` together with at least one number. It's a helper for a human to fill `manual_revenue.csv`. It never writes the file itself.
  - `manual_revenue.csv` columns: `ticker, period_start, period_end, revenue_usd, method, source_url`, where `method` is always `"text-extracted"`.
  - `test_revenue_change(params, years, ctx)` follows the test contract.
    - `params`: `tickers` and `expect`.
    - Per ticker: combine the XBRL periods with the manual rows. XBRL wins where both exist. Keep only ~3-month periods, then take `winter_quarter()` for each season-year.
    - Growth = YoY change vs the same quarter one year earlier, using the period ending 350–380 days before.
    - The per-ticker `baseline` = the mean growth over non-episode years, excluding the evaluated year. Per-ticker deviation = growth − baseline.
    - Row `value` = the mean growth across tickers with data that year. `baseline` = the mean baseline. `deviation` = the mean of the per-ticker deviations.
    - `hit` = deviation < 0 for negative (> 0 for positive).
    - `detail` = per-ticker tibble(ticker, growth, baseline, method, source_url).
    - `source_ref` lists the accessions or URLs.

- [ ] **Step 1: Write the failing tests** using mocked `fetch_companyfacts` / `ticker_cik` (`local_mocked_bindings`) with two synthetic tickers. Ticker B has no data before 2005.
  - The per-year deviation is the mean of the per-ticker deviations (hand-computed numbers in the test).
  - Years before 2005 use ticker A only. A year with neither ticker is absent from the output.
  - A manual CSV row fills a pre-XBRL year, and its `detail$method` is `"text-extracted"`.
  - `find_revenue_candidates("Net sales  $ 1,234.5  $ 1,100.0\nOther")` returns 1 line, with the numbers 1234.5 and 1100.0.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="revenue")'`
- [ ] **Step 3: Implement it and register `revenue_change`.**
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Populate `manual_revenue.csv`** for COLM and VFC, covering every winter quarter from the first EDGAR filing until XBRL quarterly revenue is available (check `fetch_companyfacts` coverage for each ticker), plus the comparison quarter one year earlier. Use `find_revenue_candidates()` on each 10-Q/10-K and record the source URL. Commit with message `data: text-extracted pre-XBRL revenue for COLM, VFC`.

### Task 10: `filing_mentions`

**Files:** Create `R/test_filings.R`, `tests/testthat/test-filings.R`

**Interfaces:**
- Consumes: Task 8, `winter_quarter()`, and `ctx$episodes`.
- Produces: `test_filing_mentions(params, years, ctx)` following the test contract.
  - `params`: `tickers`, `terms` (regex fragments, case-insensitive), `expect` ("present").
  - Per ticker and season-year, the documents are:
    - the 10-Q/10-K whose `report_date` equals the winter quarter's end. Quarter ends come from `list_filings` report dates of 10-Q/10-K filings, treated as 3-month periods ending on those dates.
    - the first 8-K with `items` containing `2.02` filed within `wc_params()$earnings_8k_max_days` after that date. Use its EX-99.1 if one is in the filing index; otherwise use the primary doc.
  - `rate` = matches per 10,000 words across those documents.
  - Per-ticker `baseline` = the mean rate in non-episode years, excluding this year.
  - The row aggregates as in Task 9. `hit` = mean deviation > 0.
  - `detail` = tibble(ticker, rate, baseline, sentences <list of chr>, urls). Sentences are split on `(?<=[.!?])\s+` and kept only where a term matches.

- [ ] **Step 1: Write the failing tests** with mocked `list_filings` and `fetch_filing_text`:
  - Rate arithmetic on a 2,000-word synthetic text with 3 matches gives 15 per 10k.
  - The matched sentences are returned verbatim.
  - The 8-K is chosen by item 2.02 within the window. One filed at day 80 is ignored.
  - A year with no matching filing is absent.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="filings")'`
- [ ] **Step 3: Implement it and register `filing_mentions`.**
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 11: Prices and `abnormal_return`

**Files:** Create `R/source_prices.R`, `R/test_returns.R`, `tests/testthat/test-returns.R`

**Interfaces:**
- Consumes: `cache_fetch`, `list_filings`, `winter_quarter`, `enso_events.csv`, and `ctx$episodes`.
- Produces:
  - `fetch_prices(ticker, from = "1990-01-01", refresh = FALSE) -> tibble(date, adjusted)`. It tries `quantmod::getSymbols(src = "yahoo")` first. On error it falls back to Stooq `https://stooq.com/q/d/l/?s=<ticker lower>.us&i=d` (Close column) and emits a message saying which source was used. Both go through `cache_fetch("prices", ticker, ...)`.
  - `test_abnormal_return(params, years, ctx)` follows the test contract.
    - `params`: `tickers`, `benchmark`, `benchmark_fallback` (default "SPY", used for dates before the benchmark's first price), `windows$forecast` and `windows$earnings` (trading-day offsets [a, b]), and `expect`.
    - Earnings event = the Task 10 rule's 8-K 2.02 filing date. Forecast event = `first_advisory_date` from `enso_events.csv` (NA if blank).
    - The abnormal return over a window = cumulative log return of the ticker minus the benchmark.
    - Significance: |AR| > `wc_params()$ar_z` × sd(daily AR over the `ar_estimation_days` before the window) × sqrt(window length).
    - Per year: `value` = the mean earnings-window AR across tickers. `baseline` = 0. `deviation` = value.
    - `hit` = expected sign **and** significant for the mean, where the mean's sd = sqrt(mean of the per-ticker variances / k).
    - `detail` = per-ticker tibble(ticker, ar_forecast, ar_earnings, significant, earnings_date, forecast_date).
- [ ] **Step 1: Write the failing tests** with a mocked `fetch_prices` (synthetic series: flat benchmark, ticker drops 10% on the event day, low noise before):
  - `ar_earnings` ≈ log(0.9) and significant → hit for expect negative.
  - A year with no advisory date has `ar_forecast` NA but still evaluates the earnings window.
  - **Review Focus 1:** a mocked Yahoo failure with a Stooq success → `expect_message(..., "stooq")` and a non-empty tibble.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="returns")'`
- [ ] **Step 3: Implement it and register `abnormal_return`.**
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 12: Report template and `run_chain()`

**Files:** Create `R/run.R`, `inst/report/chain_report.qmd`, `tests/testthat/test-run.R`

**Interfaces:**
- Consumes: `read_chain`, `evaluate_chain`.
- Produces:
  - `new_output_dir(chain_id, root = wc_params()$output_root, now = Sys.time()) -> chr`. It creates `<root>/<chain_id>/<YYYYmmdd-HHMMSS>`. If that exists, it appends `-2`, `-3`, … and never reuses a directory.
  - `run_chain(path, refresh = FALSE, render = TRUE) -> chr` (the output dir).
    - It reads and evaluates the chain, then saves `results.rds` and a copy of the chain YAML into the dir.
    - It copies the qmd in and runs `system2("quarto", c("render", "chain_report.qmd", "-P", "results:results.rds"))` in that dir.
    - It returns the dir. It errors with Quarto's stderr if the render fails.
- Report contents (spec 6.5), in order:
  1. Title, run time and data vintage.
  2. A Mermaid `flowchart LR` of the trigger → links. Each node is classed `held` (green), `broke` (red), `too_few` (grey) or `pending` (amber). Each label reads `claim<br/>cond k/n`.
  3. Chain probability vs observed end-to-end, with a one-line note that a big gap means the effect isn't flowing only through this chain.
  4. Per link:
     - the claim and verdict
     - conditional tally and end-to-end tally
     - P(step | upstream) with 80/95% intervals, base rate, lift
     - the classical effect and CI, and the disagreement flag text if set
     - the episode table (all years, episode years bolded)
     - per-ticker detail and matched sentences where present
     - parameters and sources
  5. A current-episode panel: each link's status for `current_season_year`.
  6. Method notes: prior, hit rules, baselines, small-sample caveat with the n's.
  7. Run metadata.

- [ ] **Step 1: Write the failing tests.**
  - **Review Focus 5:** two `new_output_dir("x", root = tmp, now = fixed_time)` calls return different paths, both exist, and the second ends in `-2`.
  - `run_chain(fixture_chain, render = FALSE)` with the fake registries from Task 4 (exposed through an internal `ctx_overrides`/`registry` arg passthrough) writes `results.rds` and the YAML copy.
  - A render test guarded by `skip_if(Sys.which("quarto") == "")`: `report.html` exists and contains the `flowchart LR` and "Chain probability" strings.
- [ ] **Step 2: Run them and verify they fail.** `Rscript -e 'testthat::test_local(filter="run")'`
- [ ] **Step 3: Implement `run.R` and the template.** The template reads `params$results` and uses only tidyverse + knitr tables. Node labels are escaped for Mermaid quotes.
- [ ] **Step 4: Run them and verify they pass.**
- [ ] **Step 5: Commit.**

### Task 13: Worked chain end to end, second chain, acceptance

**Files:** Create `chains/elnino-winter-apparel.yaml`, `chains/elnino-gas-utilities.yaml`. Modify `README.md` (add the usage walkthrough).

**Interfaces:** Consumes everything. Adds no new R code. If a chain needs code to run, that is a bug in an earlier task: fix it there, with a test.

- [ ] **Step 1: Write `elnino-winter-apparel.yaml`.** Start from spec 6.1 verbatim: trigger `enso_episode {min_oni: 1.5, season: DJF}`; links `warm_winter`, `revenue_miss`, `mgmt_blames_weather`, `stock_reaction`; tickers COLM, VFC, BURL; benchmark XRT, `benchmark_fallback` SPY. Then edit it to the real interface:
  - Remove the spec's `quarter_alignment` param. Alignment is automatic.
  - Change the `stock_reaction` windows to `forecast: [-1, 5]` and `earnings: [-1, 3]`.
  - Set `years: {from: 1951}`.
- [ ] **Step 2: Run it.** `Rscript -e 'pkgload::load_all(); run_chain("chains/elnino-winter-apparel.yaml")'`. Expected: a new `outputs/elnino-winter-apparel/<timestamp>/report.html`. Open it and check:
  - every link has a tally, an episode table, probabilities and sources
  - 2027 shows as provisional, with pending links
  - BURL years before 2013 don't appear in its detail
- [ ] **Step 3: Assumption change.** Edit the regions to `[northeast]` only, re-run, and confirm a second, separate output folder is created with different weather numbers.
- [ ] **Step 4: Second chain from YAML only.** `elnino-gas-utilities.yaml`: same trigger; `warm_winter` (regions northeast, midwest); `revenue_change` on gas utilities ATO, NJR and SWX with expect negative; `filing_mentions` with terms `["warmer than normal", "weather", "heating degree days"]`. Run it. Expected: a report, with no R changes.
- [ ] **Step 5: Run the full suite.** `Rscript -e 'testthat::test_local()'`. Expected: 0 failures.
- [ ] **Step 6: Commit and push.** `git add chains README.md && git commit -m "feat: worked El Niño apparel chain and gas-utility chain" && git push`

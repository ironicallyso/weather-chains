# weather-chains — Design

Date: 2026-12-11
Status: approved 2026-12-11

## 1. Intent and why

A personal research workbench for turning a weather-driven hunch into an
explicit causal chain, and testing each link of that chain against free,
public data.

The workflow it serves:

1. **Trigger** — a headline, a search, a hunch ("super El Niño could hurt winter apparel").
2. **Hypothesis** — written out as a chain of links, each a checkable claim.
   *Strong El Niño → warm northern-US winter → lower cold-weather apparel sales →
   revenue miss at outerwear-heavy companies → management blames weather → stock underperforms.*
3. **Test** — the workbench pulls data per link and shows which links held and which broke.
4. **Output** — a blog post, a trade idea, or a dead end worth knowing about.

The tool covers steps 2 and 3, and produces a readable report that feeds step 4.

Why now: the El Niño/outerwear-earnings story sparked curiosity, and a
super El Niño is under way this winter (2026–27), so chains can be written
*before* their effects land and watched as they unfold. It is meant to be a
fun build, used for real by its owner; a public portfolio piece is a bonus.

## 2. Goals, non-goals, anti-goals

**Goals**
- Express a hypothesis as an explicit chain of links (1st, 2nd, 3rd, 4th order) in a small, human-editable file.
- For each link, show an **episode tally** first ("4 of 5 strong El Niños moved the expected way"), with every episode inspectable, and **statistics underneath** (effect size, confidence interval) as a cross-check.
- Change an assumption (region, threshold, lag, tickers) and re-run quickly.
- Every step readable and checkable: data source, transformation, test, result.
- Handle the **current, in-progress episode**: show which links already have data and which are still pending.
- For market endpoints, separate *did it happen?* from *was it a surprise when it happened?* (the forecast is public months ahead, so effects may be priced in early).
- Use management discussion (filing text) as evidence, not only numbers.

**Non-goals (for now)**
- Black-box ranking or ML.
- Automated trading or order execution.
- Prediction-market integration.
- Wide coverage of every weather pattern. v1 is El Niño only, with the trigger built to be swappable.
- Automating the trigger step (headline scraping, news ingestion).
- Deciding whether the eventual use is trading or prediction markets.

**Anti-goals** (failure even if it technically works)
- Results that look rigorous but hide how few cases they rest on.
- A link that "passes" with no way to see why.
- Each new chain needing new bespoke code rather than mostly a new chain file.
- Silently overwriting earlier results.

## 3. Constraints

- Free / public data only.
- R first (tidyverse style), Quarto for reports; Shiny later as the visual layer.
- Built on the owner's own time; public GitHub repo (`weather-chains`).
- Owner conventions: parameters at the top of scripts (no magic numbers in the body), comments explain *why*, generated outputs go to `outputs/` and are versioned, never overwritten.
- Small samples are the norm: roughly 6–8 strong El Niño episodes since 1950, fewer for filing-based links (EDGAR text from ~1996). The design must be honest about this.

## 4. Approaches considered

| Approach | What it is | Trade-off |
|---|---|---|
| **A. Chain files + reusable tests + rendered report** (chosen) | Hypotheses are YAML files; a library of R test functions, one per test type; running a chain renders a Quarto report; Shiny later reads the same files. | More setup before the first chain runs; afterwards a new chain is mostly a new YAML file. |
| B. Interactive app first (Shiny) | Build/edit chains on screen from day one. | Effort goes to UI rather than testing; harder to read every step than a top-to-bottom report. |
| C. One notebook per chain | Hand-written Quarto notebook per hypothesis. | Fastest start; nothing reusable; re-running with new assumptions depends on each notebook; drifts away from being a workbench. |

**Chosen: A**, by the owner. It matches "every step can be read and checked," puts
effort into the tests, and the visual layer can sit on top later without rework.

## 5. Design decided with the owner

- Starting point is a weather **event**; endpoints are any 2nd/3rd/4th-order outcome (company results, stock moves, and in principle commodities, energy demand, crop yields, insurance, shipping).
- v1 event type: **El Niño** (strong / super episodes), with the trigger as a swappable node.
- Link verdict: **episode tally first, statistics underneath**.
- **Chained conditional-probability framing** (owner's): each link is an estimate of
  P(this step | the step before held), e.g. P(warm winter | El Niño), then
  P(revenue falls | warm winter). The chain's end-to-end probability is built from those links.
- Every link shows **both** counts: "given the step before held" (decides held/broke)
  and "across all trigger episodes" (how often the story played out end to end up to here).
- **Held rule:** a link is *held* when its conditional tally is a majority **and** it has
  ≥ 3 evaluable episodes; fewer than 3 is *too few to say*. The statistics are shown alongside,
  and disagreements between tally and statistics are flagged, with neither overriding the other.
- **History:** use the full free history for every link (ONI from 1950, NOAA weather from 1895,
  prices from listing, filing text from ~1996), not just the 2009+ XBRL era.
- Management discussion in filings (10-Q / 10-K MD&A, 8-K earnings releases) counts as evidence alongside numbers.
- Current events matter: the 2026–27 episode is a first-class "in-progress" episode.
- Approach A as above.

## 6. Shape of the system

### 6.1 Chain file (YAML)

One file per hypothesis in `chains/`. Sketch:

```yaml
id: elnino-winter-apparel
title: Strong El Niño → warm winter → weak outerwear quarter
trigger:
  type: enso_episode
  params: { min_oni: 1.5, season: DJF }      # what counts as a "strong" episode
links:
  - id: warm_winter
    claim: Northern-US winter is warmer than normal
    test: weather_anomaly
    params: { regions: [northeast, midwest, upper_midwest], months: [12,1,2], metric: tavg, expect: positive }
  - id: revenue_miss
    claim: Outerwear-heavy companies show weaker winter-quarter revenue growth
    test: revenue_change
    params: { tickers: [COLM, VFC, BURL], quarter_alignment: winter, expect: negative }
  - id: mgmt_blames_weather
    claim: Management cites warm weather in the winter-quarter filing
    test: filing_mentions
    params: { tickers: [COLM, VFC, BURL], terms: ["warm weather", "unseasonabl", "mild winter"], expect: present }
  - id: stock_reaction
    claim: Stocks underperform, and the move is a surprise at earnings
    test: abnormal_return
    params: { tickers: [COLM, VFC, BURL], benchmark: XRT, windows: { forecast: [-1, 5], earnings: [-1, 3] }, expect: negative }
```

Each link names an upstream link implicitly by order (linear chains in v1).

### 6.2 Test types (R functions)

Each test takes the episode list and its params, and returns a standard
result object (see 6.4). v1 set:

| Test | Question | Source |
|---|---|---|
| `enso_episode` (trigger) | Which years are episodes? Is one under way? | NOAA CPC Oceanic Niño Index (ONI) |
| `weather_anomaly` | Was the region/season warmer/wetter than normal? | NOAA nClimDiv monthly state/region data |
| `revenue_change` | Did the relevant quarter's revenue growth deviate in the expected direction? | SEC EDGAR XBRL `companyfacts` API |
| `filing_mentions` | Did management cite weather in the relevant filing? Return the matching sentences. | SEC EDGAR filing text (10-Q, 10-K, 8-K ex-99) |
| `abnormal_return` | Did the stock under/over-perform a benchmark, and *when*: around the forecast/advisory dates or around earnings? | Daily prices (free source, see 7) + CPC advisory dates + earnings dates from 8-K filing dates |

Adding a test type = one new R function + its params documented. Adding a chain = one YAML file.

### 6.3 Episodes

- An **episode** is a winter (season-year) flagged by the trigger.
- Every link is evaluated per episode; the comparison set is non-episode years (for the statistics).
- The current season is an **in-progress** episode: links with no data yet are shown as *pending*, not failed.

### 6.4 Link result (standard shape)

For each link:
- **Episode table:** one row per episode, with the value, the expected direction, hit/miss/pending, whether the upstream link held that episode, and a source reference.
- **Conditional tally:** `hits / evaluable episodes where upstream held`. This decides held / broke / too few.
- **End-to-end tally:** `episodes where this and every earlier link held / all trigger episodes`.
- **Probability block (Claude's call):**
  - Conditional probability P(step | upstream) as a Beta-Binomial posterior (uniform Beta(1,1) prior), reported as a posterior mean and 80% / 95% credible intervals. With n ≈ 3–6 the width is the point: it makes small samples visible.
  - **Base rate** P(step | upstream did *not* hold), computed the same way from non-episode years, and the **lift** (conditional minus base rate). Without the base rate, "3 of 4 revenue fell" means little if revenue falls half the time anyway.
  - The effect size and CI from a classical test, as a cross-check.
- For `filing_mentions`: the matched sentences, with links to the filings.

**Chain probability:** P(final outcome | trigger) = the product of the link conditionals, propagated by sampling from each link's posterior to give a distribution, not just a point estimate. The report puts this next to the *observed* end-to-end rate. A large gap means the "each step depends only on the step before" assumption is not holding, for example because El Niño affects revenue through some other path as well.

### 6.5 Report

`run_chain("chains/elnino-winter-apparel.yaml")` renders a Quarto HTML report to
`outputs/<chain-id>/<timestamp>/report.html` (never overwritten) containing:
1. Chain diagram with each link coloured held / broke / pending.
2. Per link: claim, tally, episode table, statistics, data sources, parameters used.
3. Current-episode panel.
4. Run metadata: params, data vintage, package versions.

The report is written to be readable as-is and liftable into a blog post.

### 6.6 Data cache

Raw downloads cached under `data/raw/<source>/` with the fetch date; tests read
from the cache unless a refresh is requested. Re-running with changed
assumptions does not re-download.

### 6.7 Visual layer (later)

A Shiny app that lists chains, lets you edit params, and re-runs, reading the same
YAML and calling the same functions. Out of v1.

### 6.8 Testing rules (Claude's calls — owner to check)

- **Pre-2009 revenue** (where XBRL doesn't exist) is extracted from filing text for the worked-example tickers only. Each extracted value is marked as text-extracted and links to its source filing so it can be checked. Pre-EDGAR episodes (before ~1996) are *not evaluable* for the filing-based links.
- **Unit of the tally is the episode, not ticker × episode.** Multi-ticker links average across tickers into one row per episode, so n is not inflated; per-ticker detail is shown underneath.
- **Hit rule compares against the subject's own non-episode baseline.** `revenue_change`: winter-quarter YoY growth vs. that company's average in non-episode years. `filing_mentions`: weather-mention rate in episode filings vs. non-episode filings (management cites weather often, so mere presence is not a hit). `weather_anomaly`: departure from the NOAA normal.
- **Current episode before the DJF ONI exists:** the trigger uses the latest observed ONI season plus CPC's official ENSO status, and labels the episode *provisional* until the DJF value is published.
- **`abnormal_return` events:** the "forecast" event is the first CPC advisory declaring El Niño conditions for that episode (with episodes before the advisory archive marked not evaluable for that window). Forecast-window and earnings-window abnormal returns are reported side by side. A "surprise" means a significant earnings-window move in the expected direction.

## 7. Left to the builder

- Project layout (R package vs. `R/` + `renv`), and whether to use `targets` for caching/re-runs.
- Exact statistic per test (e.g. difference in means with bootstrap CI vs. regression on ONI strength); must be documented in the report's method note.
- Free daily price source and its fallback (Yahoo via `tidyquant`/`quantmod` is unofficial; Stooq or Tiingo free tier as alternatives).
- Aligning fiscal quarters to the winter season per company (fiscal years differ).
- How MD&A / earnings-release text is extracted from filings and how matches are de-duplicated.
- SEC requires a descriptive User-Agent with contact info: read it from a local, git-ignored config (e.g. `.Renviron`), never hard-coded or committed.
- The first chain (El Niño → winter apparel) as the end-to-end worked example and acceptance test.

## 8. Success (acceptance)

- The El Niño → winter apparel chain runs end to end from its YAML file and produces a report.
- Each link shows an episode tally, an episode table, and statistics, with sources.
- Changing a parameter (e.g. regions or tickers) and re-running produces a new, separately saved report.
- The 2026–27 episode appears as in progress with pending links marked.
- A second chain can be added by writing a YAML file only, using existing test types.

# weatherchains

A small local R package that tests whether weather events are followed by
measurable outcomes, one link at a time. A chain is a sequence such as
weather → upstream effect → outcome; each link is scored by how often the
subject's episodes (season-years) show the predicted deviation, with Beta(1, 1)
credible intervals.

Data is free and public: NOAA CPC ONI, NOAA nClimDiv, SEC EDGAR, and daily
prices from Yahoo or Stooq. Stooq currently answers scripted requests with a
bot-check page, so when Yahoo fails the cached price file is what is used (with
a warning, shown at the top of the report).

## Setup

1. Install the pinned packages with `renv::restore()`.
2. Set the SEC contact User-Agent in a git-ignored `.Renviron` file in the
   project root. The SEC requires a name and email, and the package refuses to
   contact the SEC without it:

   ```
   WC_SEC_USER_AGENT="Your Name you@example.com"
   ```

   Restart R after editing `.Renviron`.

## Usage

### Run a chain

From the project root, so R reads `.Renviron`:

```r
pkgload::load_all()
run_chain("chains/elnino-winter-apparel.yaml")
```

or from a shell:

```sh
Rscript -e 'pkgload::load_all(); run_chain("chains/elnino-winter-apparel.yaml")'
```

`run_chain()` returns the output folder path. The first run fetches many
filing texts under the SEC's rate limit, so expect several minutes; later runs
read from the cache in `data/raw/`.

### Where outputs land

Each run writes a new folder, `outputs/<chain-id>/<YYYYmmdd-HHMMSS>/`, holding
`results.rds`, a copy of the chain YAML as run, and `report.html`. A repeat
run in the same second gets a `-N` suffix. Existing folders are never
overwritten, so you can compare runs after changing an assumption.

### Picking up new data

Caches keep the newest copy at any age and are not refreshed on their own.
`run_chain(path, refresh = TRUE)` re-fetches the sources that change: the ONI
table, nClimDiv temperatures, SEC submissions (filing lists) and XBRL company
facts, and daily prices. Filing documents and filing indexes under the SEC
archive never change once filed, so they are cached permanently and never
re-downloaded.

Run with `refresh = TRUE` after new data is published (a new ONI month, a new
quarterly filing). Without it, the current episode stays pending and recent
price windows stay empty, because the cached copies predate them. If a source
is down or rate-limited, the cached copy is used with a warning, and the
warning is listed at the top of the report.

### Write a new chain

A chain is one YAML file in `chains/`; no R code is needed. Copy
`chains/elnino-gas-utilities.yaml` and edit it:

```yaml
id: my-chain                  # also the outputs/ folder name
title: Readable title
trigger:
  type: enso_episode
  params: { min_oni: 1.5, season: DJF }
years: { from: 1951 }         # optional
links:                        # linear: each link is conditional on the one above
  - id: warm_winter
    claim: What this link says
    test: weather_anomaly
    params: { regions: [northeast], months: [12, 1, 2], metric: tavg, expect: positive }
```

Test types and their params:

| `test` | params |
|---|---|
| `weather_anomaly` | `regions` (from `inst/extdata/regions.csv`: northeast, midwest, upper_midwest, southeast, south_central, west), `months`, `metric: tavg`, `expect`, optional `threshold` |
| `revenue_change` | `tickers`, `expect` (positive or negative), optional `revenue_tags` (XBRL tags in priority order; default covers ASC 606, generic, utility and legacy sales tags) |
| `filing_mentions` | `tickers`, `terms` (regex fragments, case-insensitive), `expect: present` |
| `abnormal_return` | `tickers`, `benchmark`, `benchmark_fallback`, `windows: {forecast: [a, b], earnings: [a, b]}`, `expect` |

The current season is provisional until the DJF ONI is published; its links
show as pending, never as misses. Years a ticker has no data for are
not evaluable and do not count toward n.

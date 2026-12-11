# weatherchains

A small local R package that tests whether weather events are followed by
measurable outcomes, one link at a time. A chain is a sequence such as
weather → upstream effect → outcome; each link is scored by how often the
subject's episodes (season-years) show the predicted deviation, with Beta(1, 1)
credible intervals.

Data is free and public: NOAA CPC ONI, NOAA nClimDiv, SEC EDGAR, and daily
prices from Yahoo or Stooq.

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

```r
pkgload::load_all()
run_chain(...)
```

Outputs are written to a new folder under `outputs/` on each run. Existing
output folders are never overwritten.

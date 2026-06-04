# BTC AED — Standalone EDA Shiny App

One-file Shiny app (`app.R`) for exploratory analysis of hourly Bitcoin prices. **Does not use MongoDB** — fully self-contained.

## Key Facts

- **Entrypoint**: `app.R` — run with `Rscript app.R` (no env vars needed)
- **Data source**: `https://www.cryptodatadownload.com/cdd/Bitstamp_BTCUSD_1h.csv` (Bitstamp BTC/USD hourly, columns: unix, date, symbol, open, high, low, close, VolumeBTC, VolumeUSD; CSV has 1 header row skipped)
- **Cache**: `btc_aed_data.rds` in CWD — **overwritten** on each download (not appended)
- **Price formula**: `(open + high + low + close) / 4`
- **Rolling windows**: 720 periods (30 days of hourly data) for volatility SD and Bollinger Bands via `zoo::rollapply`
- **App starts empty** — user must click "Download / Update Data" button to fetch and populate

## Required Packages

```r
install.packages(c("shiny", "shinydashboard", "dygraphs", "xts",
                   "ggplot2", "dplyr", "lubridate", "readr", "tidyr"))
# zoo, scales, RColorBrewer come as transitive deps
```

## Gotchas

- `.Rproj` has `BuildType: Package` but this is **not an R package** — just the RStudio project file
- `btc_aed_data.rds` is **not in .gitignore** — should not be committed (generated at runtime)
- No MongoDB, no config files, no secrets, no internet after data download
- `shiny::reactiveVal()` pattern used for data — `data()` returns the reactive value (not a function call)
- All timestamps in UTC (`ymd_hms(..., tz = "UTC")`)
- `showNotification()` `type` param only accepts `"default"`, `"message"`, `"warning"`, `"error"` in older Shiny — do not use `"info"` or `"success"`
- The parent repo has a root `AGENTS.md` covering the full monorepo — this file only documents `btc_aed/`

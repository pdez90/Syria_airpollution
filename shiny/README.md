# Shiny app: Air pollution in Syria's war, 2000–2024

Interactive companion to the paper. Four tabs:

- **Map explorer** – district map of any measure by month (with play/animation) or by
  conflict phase; click a district for its full monthly series, pre-war baseline,
  12-month mean, UCDP conflict events and the event periods of any case studies there.
- **Case studies** – C1–C12 with descriptions, key results, the monthly PM2.5 anomaly
  around each event period, and daily series for the three acute events.
- **Conflict events & pollution** – the district-month regressions of every satellite
  metric on UCDP events (Table S4), with leads, lags and multiple-comparison correction.
- **About** – data sources and caveats.

The app only needs `shiny`, `bslib`, `plotly`, `data.table`, `DT` and `jsonlite`;
all data are in `data/` (built by `analysis/17_shiny_data.R`), and the world map file
plotly needs is in `www/topojson/`, so nothing is fetched at run time.

## Run locally

```r
install.packages(c("shiny", "bslib", "plotly", "data.table", "DT", "jsonlite"))
shiny::runApp("shiny")          # from the repository root
```

## Update the data

```r
setwd("analysis"); source("00_config_v2.R"); source("17_shiny_data.R")
```

## Publish on Posit Connect Cloud

1. Write the dependency manifest (once, and again whenever packages change):
   ```r
   install.packages("rsconnect")
   rsconnect::writeManifest(appDir = "shiny", appPrimaryDoc = "app.R")
   ```
   This creates `shiny/manifest.json`. Commit and push it with the app.
2. Go to <https://connect.posit.cloud>, sign in with GitHub, and choose
   **Publish → Shiny**.
3. Pick the repository `pdez90/Syria_airpollution`, branch `main`, and the primary file
   `shiny/app.R`. Click **Publish**.
4. Connect Cloud republishes automatically when you push changes to `main`
   (turn on "Republish on push" in the content settings if it is off).

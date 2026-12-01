# Air Pollution in Conflict Landscapes: Syria

Code for *Understanding Air Pollution in Conflict Landscapes: Insights from the
Syrian Civil War*. The pipeline extracts satellite-derived air-pollution and
fire products for Syrian administrative units (2000–2025), builds
district–month panels, and reproduces the event-based figures, tables, and maps
in the paper and supplementary material.

## Repository layout

```
R/gee/        Google Earth Engine exports (rgee)
  01_gee_export_s5p_fire_daily.R     Sentinel-5P (NO2, SO2, CO, HCHO, CH4, O3, AI)
                                     + MODIS/VIIRS fire metrics, daily, admin 1-3
  02_gee_export_fire_long_archive.R  Archival fire series (MOD14A1/MYD14A1/VNP14A1,
                                     2000-present)
  03_gee_export_additional_layers.R  GHAP PM2.5, MERRA-2 aerosols, NDVI, nightlights

R/build/      Local data processing (NetCDF/CSV -> admin panels)
  04_read_join_gee_exports.R         Collect GEE exports from Google Drive
  05_build_daily_panels.R            Long/wide daily pollutant panels
  06_extract_fire_pm25_netcdf.R      Fire-sourced PM2.5 (Hu et al. 2025; GFED/QFED)
  07_extract_pm25_no2.R              ACAG PM2.5 (+uncertainty) and annual NO2
  08_extract_ozone.R                 Surface MDA8 ozone (Wang et al. 2025)
  09_extract_daily_no2.R             Daily HSTCM-NO2 (Qin et al. 2024, 2007-2022)
  10_join_admin_panels.R             Join everything into district daily/monthly panels

analysis/     Final analysis (start here if you already have the joined panels)
  00_config.R                        Paths, event definitions (Table S1), palettes
  01_build_event_panels.R            Climatology, anomalies, acute + long panels
  02_main_figures.R                  Paper Figures 2 and 3
  03_si_figures.R                    Figures S1-S4 (grid layout) and S5
  04_tables.R                        Tables 1, S1, S2 (CSV + Word)
  05_maps.R                          Figure 1 (conflict-phase change maps),
                                     Figures S6, S7, and the event-locations map
  figure4_typology.R                 Figure 4 typology + district-month classifier
                                     operationalizing it
  06_district_area_stats.R           District area statistics quoted in
                                     Section 2.3 / SI 2.2
  run_all.R                          Runs the full analysis stage
```

## Setup

1. Install R packages:
   `data.table, ggplot2, lubridate, stringr, patchwork, flextable, officer, sf,
   ggrepel` (analysis) plus `rgee, exactextractr, terra, raster, ncdf4, tidyverse,
   fs, zoo` (GEE + build stages).
2. Copy `.Renviron.example` to `~/.Renviron` and set:
   - `GEE_PROJECT` — your Earth Engine cloud project ID
   - `SYRIA_DATA_ROOT` — folder containing the `Syria/` data directory
   - `GDRIVE_ROOT` — your Google Drive root (for collecting rgee exports)
3. Authenticate Earth Engine once: `rgee::ee_Initialize()` (OAuth; no
   credentials are stored in this repository).

## Running

Full pipeline (only needed to rebuild the data from scratch): run `R/gee/`
scripts, wait for Drive exports, then `R/build/` in numeric order.

Analysis only (recommended; requires the joined panels):

```r
setwd("analysis")
source("run_all.R")
```

Outputs are written to `<SYRIA_DATA_ROOT>/Syria/joined_admin_panels/analysis_rerun/`.

Note on fire metrics: fire detections and FRP are summed across MODIS Terra,
Aqua, and VIIRS as a multi-sensor detection index (overlapping detections from
different sensors are counted separately, and VIIRS availability begins in
2012). Set `FIRE_SENSORS <- "modis"` in `analysis/00_config.R` for a
MODIS-only sensitivity run with consistent sensor availability from 2002.

## Data sources

Raw data are not distributed in this repository. Sources: ACAG surface PM2.5
(https://www.satpm.org/), HSTCM-NO2 (Qin et al. 2024), fire-sourced PM2.5
(Hu et al. 2025; GFED4.1s + QFED2.5), surface ozone (Wang et al. 2025),
Sentinel-5P TROPOMI, MODIS/VIIRS active fire (MOD14A1, MYD14A1, VNP14A1),
and Syrian admin boundary shapefiles (admin 1-3).

## Rebuilding from raw data (2026-09)

`rebuild_from_recovered_data.sh` runs the full build + analysis chain non-interactively
(installs missing packages, logs to `rebuild_logs/`); `rebuild_step09_onward.sh` and
`rebuild_step10_onward.sh` resume from the NO2 extraction or the join. Gridded inputs may
be pre-clipped to a Syria window (lat 31–38.5 N, lon 34.5–43.5 E) provided variable names,
dimension order and lat/lon ordering are preserved — the extraction scripts read
coordinates explicitly and are unaffected.

**Orientation note (fixed 2026-09-15):** HSTCM-NO2 NetCDFs store latitude ascending
(south → north). `09_extract_daily_no2.R` now uses `selected_no2_orientation <- "flip_vertical"`;
the earlier `"none"` setting mirrored the grid north–south. The ozone files store latitude
descending and are read correctly with `"none"`.

## Notes

- `<DATA_ROOT>` in code comments refers to the `SYRIA_DATA_ROOT` environment
  variable.
- The exploratory/QA plotting chunks from the original working notebook are not
  included; `analysis/` contains the final versions used in the paper.

## Revision analyses (ERL, December 2026)

Scripts added in response to the reviewers; run after `run_all_v2.R` with
`source("run_revision.R")` from `analysis/`. Extra downloads (UCDP GED, optional
ACLED and NASA FIRMS) are described in [DATA_DOWNLOAD.md](DATA_DOWNLOAD.md).

```
analysis/10_conflict_event_panel.R            UCDP GED / ACLED events -> district-month panel (point-in-polygon)
analysis/11_conflict_pollution_regression.R   District-month two-way FE regressions, lead + lags 0-2,
                                              district-clustered SEs, BH q-values (Table S4, Figure S9)
analysis/12_acute_events_native_resolution.R  Acute events at the event location: native 0.25-deg cell,
                                              FIRMS points within 5/10/25 km, 0.01-deg PM2.5 buffers (Table S5, Figure S10)
analysis/13_resolution_figure.R               Product grids vs district boundaries (Figure S11)
analysis/14_key_results_figure.R              Visual summary of the key numbers
analysis/15_product_table.R                   Product / sensor / resolution / cloud-aerosol table (Table S6)
analysis/16_website_data.R                    JSON for the website in docs/
analysis/run_revision.R                       Runs 10-16
```

## Website

`docs/` is a static site (MapLibre GL + Chart.js, vendored in `docs/vendor/`) served
by GitHub Pages at <https://pdez90.github.io/Syria_airpollution/>. It shows district
maps by month or conflict phase (with play/animation and a 3D view), district time
series, and the twelve case studies (C1-C12). Regenerate its data with
`analysis/16_website_data.R`. To preview locally: `cd docs && python3 -m http.server`
and open <http://localhost:8000>.

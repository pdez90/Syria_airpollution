# Air Pollution in Conflict Landscapes: Syria

Code for *Understanding Air Pollution in Conflict Landscapes: Insights from the
Syrian Civil War* (Danielak, deSouza and Koontz). The workflow extracts
satellite-derived air-pollution and fire products for Syrian administrative
units (2000-2024), builds district-month panels, links them to the UCDP
conflict-event record, and reproduces the figures, tables and numbers in the
paper and its Supplementary Material.

## Repository layout

```
R/gee/        Google Earth Engine exports (rgee)
  01_gee_export_s5p_fire_daily.R     Sentinel-5P TROPOMI (NO2, SO2, CO, HCHO; also CH4 and O3,
                                     not used in the paper), daily, admin 1-3
  02_gee_export_fire_long_archive.R  1 km gridded daily fire products (MOD14A1, MYD14A1, VNP14A1)

R/build/      Local data processing (NetCDF/CSV -> district panels)
  04_read_join_gee_exports.R         Collect the Earth Engine exports
  05_build_daily_panels.R            Daily pollutant panels
  06_extract_fire_pm25_netcdf.R      Fire-sourced PM2.5 (Hu et al. 2025; GFED4.1s and QFED2.5)
  07_extract_pm25_no2.R              ACAG PM2.5 and its uncertainty
  08_extract_ozone.R                 Surface MDA8 ozone (Wang et al. 2025)
  09_extract_daily_no2.R             Daily HSTCM-NO2 (Qin et al. 2024, 2007-2022)
  10_join_admin_panels.R             Join everything into district daily and monthly panels

analysis/     Analysis for the paper (start here if you have the joined panels)
  run_everything.R                   Runs all steps below, then checks the numbers in the paper
  run_case_studies.R                 Steps 00-06 and 09
  run_extended_analyses.R            Steps 10-18
  run_figures.R                      Regenerates the figures only
  00_config.R                        Paths, case studies (C1-C12), conflict phases, palettes
  09_firms_fire_series.R             NASA FIRMS detections (MODIS 1 km, VIIRS 375 m) ->
                                     district-day fire counts and fire radiative power
  01_build_event_panels.R            Pre-war climatology, anomalies, acute and long-duration panels
  02_main_figures.R                  Figure 4 (acute events) and Figure 5 (long-duration processes)
  03_si_figures.R                    Figures S1-S5 and S8
  04_tables.R                        Tables S1, S2, S3a and S3b
  05_maps.R                          Figure 2 (case-study map), Figure 3 (conflict phases),
                                     Figures S6 and S7
  06_district_area_stats.R           District areas quoted in Section 2.3
  10_conflict_event_panel.R          UCDP GED events -> district-month panel (point-in-polygon)
  11_conflict_pollution_regression.R District-month regressions with a lead and lags 0-2,
                                     district-clustered and two-way clustered standard errors,
                                     Benjamini-Hochberg q-values (Table S4, Figure S9)
  12_acute_events_native_resolution.R Acute events at the event location: native 0.25-degree
                                     cell, FIRMS detections within 5, 10 and 25 km, and
                                     0.01-degree PM2.5 buffers (Table S5, Figure S10)
  13_resolution_figure.R             Product grids against district boundaries (Figure S11)
  14_key_results_figure.R            Figure 6 (key results)
  15_product_table.R                 Table S6 (products, resolution, sensitivity)
  16_website_data.R                  Data for the website in docs/
  17_shiny_data.R                    Data for the Shiny app in shiny/
  18_case_ucdp_table.R               UCDP events by case study (Table S1 column)
  19_framework_figure.R              Figure 1 (conceptual framework)
  20_check_paper_numbers.R           Recomputes the numbers quoted in the text and compares
                                     them with the paper (writes paper_number_check.csv)

results/      Table_S4_conflict_regression.csv (all regression estimates, including each
              lag and two-way clustered standard errors)
docs/         Website (GitHub Pages)
shiny/        Shiny app
```

## Setup

1. Install R packages:
   `data.table, ggplot2, lubridate, stringr, patchwork, sf, ggrepel, fixest, terra,
   exactextractr, ncdf4, jsonlite` (analysis), optionally `flextable, officer` for
   Word tables, plus `rgee, raster, tidyverse, fs, zoo` (Earth Engine and build stages).
2. Copy `.Renviron.example` to `~/.Renviron` and set:
   - `GEE_PROJECT`: your Earth Engine cloud project ID
   - `SYRIA_DATA_ROOT`: folder containing the `Syria/` data directory
   - `GDRIVE_ROOT`: your Google Drive root (for collecting rgee exports)
3. Authenticate Earth Engine once with `rgee::ee_Initialize()`. No credentials are
   stored in this repository.
4. Download the UCDP Georeferenced Event Dataset (version 26.1) and the NASA FIRMS
   yearly fire files for Syria as described in [DATA_DOWNLOAD.md](DATA_DOWNLOAD.md).

## Running

To build the data from the raw products, run the `R/gee/` scripts, wait for the
Drive exports, then run the `R/build/` scripts in numeric order.

To run the analysis from the joined district panels:

```sh
cd analysis
Rscript run_everything.R
```

This takes about two minutes. It writes figures, tables and panels to
`<SYRIA_DIR>/joined_admin_panels/analysis_output/`, refreshes the data behind the
website and the app, and ends with a line reporting how many of the numbers quoted
in the paper the outputs reproduce. `SYRIA_DIR` defaults to `~/Downloads/Syria` and
can be set as an environment variable.

## Notes on methods

- PM2.5 anomalies are relative to each district's pre-war mean for the same calendar
  month. The PM2.5 panel starts in February 2000, so the baseline is February 2000 to
  February 2011.
- Fire detections and fire radiative power come from the NASA FIRMS archive: MODIS
  (1 km) and VIIRS S-NPP (375 m). Each detection is one fire pixel at one overpass, so
  the same fire can be counted by both instruments and at several overpasses. VIIRS
  begins on 20 January 2012. In `analysis/00_config.R`, `FIRE_SENSORS <- "modis"`
  gives a MODIS-only run, and `FIRE_SOURCE <- "gee"` uses the 1 km gridded fire
  products from `R/gee/02_gee_export_fire_long_archive.R` instead.
- The regressions use UCDP events only. `10_conflict_event_panel.R` can also read
  ACLED files if they are present, but ACLED is not used in the paper.
- HSTCM-NO2 NetCDF files store latitude ascending (south to north), and
  `R/build/09_extract_daily_no2.R` flips the grid accordingly. The ozone files store
  latitude descending and are read as they are.
- Gridded inputs may be pre-clipped to a Syria window (31-38.5 N, 34.5-43.5 E) as long
  as variable names, dimension order and latitude/longitude ordering are preserved.

## Data sources

Raw data are not distributed in this repository. Sources: ACAG surface PM2.5
V5.GL.06 (https://www.satpm.org/), HSTCM-NO2 (Qin et al. 2024), fire-sourced PM2.5
(Hu et al. 2025; GFED4.1s and QFED2.5), surface ozone (Wang et al. 2025),
Sentinel-5P TROPOMI, NASA FIRMS active-fire detections (MODIS and VIIRS S-NPP 375 m),
UCDP GED version 26.1 (https://ucdp.uu.se), and OCHA administrative boundaries
for Syria (admin 1-3).

## Website and app

`docs/` is a static site (MapLibre GL and Chart.js, vendored in `docs/vendor/`) served
by GitHub Pages at <https://pdez90.github.io/Syria_airpollution/>. It shows district
maps by month or conflict phase, district time series, and the twelve case studies
(C1-C12). Its data come from `analysis/16_website_data.R`. To preview it locally, run
`cd docs && python3 -m http.server` and open <http://localhost:8000>.

`shiny/` holds the Shiny app (case studies with a choice of pollutants, district
trends, and the regression results). Its data come from `analysis/17_shiny_data.R`.
Run it locally with `shiny::runApp("shiny")`.

## License

The code in this repository is released under the MIT License (see [LICENSE](LICENSE)).
The satellite, model and conflict-event data it uses are not covered by this licence
and remain subject to the terms of their providers. The JavaScript libraries vendored in
`docs/vendor/` and the world map file in `shiny/www/topojson/` keep their own licences,
included next to them.

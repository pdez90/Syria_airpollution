# Data downloads: UCDP conflict events and NASA FIRMS fire detections

The analysis (`analysis/run_everything.R`) needs two downloads in addition to the
joined district panels: the UCDP conflict events and the NASA FIRMS fire detections.
None of these files should be committed to this public repository (they are
listed in `.gitignore`).

Put everything under `~/Downloads/Syria/` (or point the environment variables
below somewhere else):

```
~/Downloads/Syria/conflict_data/   UCDP GED (+ ACLED, optional)   SYRIA_CONFLICT_DIR
~/Downloads/Syria/firms/           NASA FIRMS active-fire points  SYRIA_FIRMS_DIR
```

## 1. UCDP Georeferenced Event Dataset (required for the regressions)

1. Go to <https://ucdp.uu.se/downloads/> and find **UCDP Georeferenced Event
   Dataset (GED) Global**, version 26.1 (the version used in the paper).
2. Download the **CSV** zip (`ged261-csv.zip`), no login needed.
3. Move the zip (or the unzipped `GEDEvent_v26_1.csv`) into
   `~/Downloads/Syria/conflict_data/`. The script unzips it if needed and keeps
   Syria only.

Cite: Sundberg, R. and Melander, E. (2013) Introducing the UCDP Georeferenced
Event Dataset. *Journal of Peace Research* 50(4): 523–532, and the GED codebook
for the version you use.

## 2. ACLED (optional robustness check; Syria coverage starts January 2017)

1. Register at <https://acleddata.com> (free for academic use with an
   institutional email). Keep the login to yourself; nothing in this repository
   stores it.
2. Open the **Data Export Tool**, choose Country = Syria, dates
   2017-01-01 to 2024-12-31, all event types, and export CSV.
3. Save it as `~/Downloads/Syria/conflict_data/acled_syria_2017_2024.csv`
   (the file name must contain `acled` and end in `.csv`).

ACLED's terms do not allow redistributing the raw event data, so keep it out of
the repository; the scripts only write district-month counts.

Cite: Raleigh, C., Linke, A., Hegre, H. and Karlsen, J. (2010) Introducing ACLED.
*Journal of Peace Research* 47(5): 651–660.

## 3. NASA FIRMS active-fire detections (required: the fire series used in the paper)

Fire detections and fire radiative power come from the NASA FIRMS archive (standard
processing): MODIS Collection 6/6.1 at 1 km and VIIRS S-NPP at 375 m. Download the
yearly country files for Syria:

```
https://firms.modaps.eosdis.nasa.gov/data/country/modis/<year>/modis_<year>_Syria.csv            2000-2024
https://firms.modaps.eosdis.nasa.gov/data/country/viirs-snpp/<year>/viirs-snpp_<year>_Syria.csv  2012-2024
```

The page <https://firms.modaps.eosdis.nasa.gov/country/> lists the MODIS files. It no
longer lists VIIRS S-NPP, but the S-NPP files were still served at the addresses above
in December 2026. If they are withdrawn, request the same data from
<https://firms.modaps.eosdis.nasa.gov/download/> (Country: Syria; Source: VIIRS S-NPP
375 m; CSV), which needs a free NASA Earthdata login.

Put the CSVs in `~/Downloads/Syria/firms/` under their original names.
`analysis/09_firms_fire_series.R` turns them into district-day detections and FRP, and
`analysis/12_acute_events_native_resolution.R` counts detections within 5, 10 and 25 km
of the three acute events. VIIRS 375 m starts on 20 January 2012, so fire counts before
that date come from MODIS alone.

## 4. Sentinel-5P for the May 2019 attack (optional, Google Earth Engine)

No download: set `RUN_GEE=TRUE` before running `12_acute_events_native_resolution.R`
(uses the same `rgee` set-up and `GEE_PROJECT` as `R/gee/`).

## 5. Raw gridded files

`12_` and `13_` also read the gridded files used in `R/build/`
(`Monthly_PM_global/`, `GlobalNO2daily2007_2022/`, `Fire/GFED/`, `Fire/QFED/`,
`SchoolDistricts/ozone/`) from `SYRIA_DATA_ROOT` (default `~/Downloads`). Step 12 needs
the ACAG monthly files for the event months **and** for the same calendar months in
2000–2011 (to build each buffer's pre-war climatology).

## Running

```r
# R packages: fixest (or estimatr), sf, terra, exactextractr, jsonlite, flextable, officer
setwd("~/Downloads/Syria/Syria_airpollution/analysis")
source("run_everything.R")   # all steps, then the check of the numbers in the paper
```

Outputs go to `joined_admin_panels/analysis_output/{tables,figures,panels}`, and the
website data to `docs/data/`.

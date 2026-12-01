# Extra data for the ERL revision

The revision scripts (`analysis/10`–`16`, run with `analysis/run_revision.R`) need
two to three downloads in addition to the data already used by `run_all_v2.R`.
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
   Dataset (GED) Global**, version 25.1 (or the newest version; any version that
   covers 1989–2024 works).
2. Download the **CSV** zip (for 25.1: `ged251-csv.zip`), no login needed.
3. Move the zip (or the unzipped `GEDEvent_v25_1.csv`) into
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

## 3. NASA FIRMS active-fire points (for the event-location analysis)

Either of these works:

- **Country yearly files** (simplest): <https://firms.modaps.eosdis.nasa.gov/country/>
  → download *Syria* for **2012, 2014 and 2019**, for **VIIRS S-NPP (375 m)** and
  **MODIS C6.1**. Files look like `viirs-snpp_2019_Syria.csv` and `modis_2019_Syria.csv`.
- **Archive request**: <https://firms.modaps.eosdis.nasa.gov/download/> → Create
  New Request → Country: Syria; Source: VIIRS S-NPP 375 m (and MODIS C6.1);
  dates 2012-11-01 to 2012-11-30, 2014-01-25 to 2014-02-25, 2019-05-10 to
  2019-06-05; CSV. Needs a free NASA Earthdata login; the files arrive by email
  as `fire_archive_SV-C2_*.csv` / `fire_archive_M-C61_*.csv`.

Put the CSVs in `~/Downloads/Syria/firms/`. VIIRS 375 m starts on 20 January 2012,
so all three acute events are covered.

## 4. Sentinel-5P for the May 2019 attack (optional, Google Earth Engine)

No download: set `RUN_GEE=TRUE` before running `12_acute_events_native_resolution.R`
(uses the same `rgee` set-up and `GEE_PROJECT` as `R/gee/`).

## 5. Raw gridded files already on your computer

`12_` and `13_` also read the gridded files used in `R/build/`
(`Monthly_PM_global/`, `GlobalNO2daily2007_2022/`, `Fire/GFED/`, `Fire/QFED/`,
`SchoolDistricts/ozone/`) from `SYRIA_DATA_ROOT` (default `~/Downloads`). Step 12 needs
the ACAG monthly files for the event months **and** for the same calendar months in
2000–2011 (to build each buffer's pre-war climatology).

## Running

```r
# R packages: fixest (or estimatr), sf, terra, exactextractr, jsonlite, flextable, officer
setwd("~/Downloads/Syria/Syria_airpollution/analysis")
source("run_all_v2.R")      # if the v2 panels are not built yet
source("run_revision.R")    # steps 10-16
```

Outputs go to `joined_admin_panels/analysis_v2/{tables,figures,panels}`, and the
website data to `docs/data/`.

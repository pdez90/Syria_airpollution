#!/bin/bash
# Rebuild the Syria district panels and paper outputs from the recovered raw data (2026-09-15).
# Run on the Mac from this folder:   bash rebuild_from_recovered_data.sh
# Logs go to rebuild_logs/. Stops at the first failing step.
set -e
cd "$(dirname "$0")"
export SYRIA_DATA_ROOT=/Users/priyanka/Downloads
export GDRIVE_ROOT=/Users/priyanka/Downloads/GEE_exports
mkdir -p rebuild_logs
run() { echo "=== $(date '+%H:%M:%S') $1"; Rscript "$1" > "rebuild_logs/$(basename "$1" .R).log" 2>&1 || { echo "FAILED: $1 — see rebuild_logs/$(basename "$1" .R).log"; tail -30 "rebuild_logs/$(basename "$1" .R).log"; exit 1; }; }
Rscript -e 'pk <- c("data.table","ggplot2","lubridate","stringr","patchwork","flextable","officer","sf","ggrepel","exactextractr","terra","raster","ncdf4","tidyverse","fs","zoo","readr","purrr");
  miss <- pk[!sapply(pk, requireNamespace, quietly=TRUE)]; if (length(miss)) { message("Installing: ", paste(miss, collapse=", ")); install.packages(miss, repos="https://cloud.r-project.org") }'
run R/build/04_read_join_gee_exports.R      # collect GEE CSVs -> syria_all_sentinel_fire_daily.rds
run R/build/06_extract_fire_pm25_netcdf.R   # GFED/QFED fire PM2.5 -> admin daily
run R/build/07_extract_pm25_no2.R           # ACAG PM2.5 + uncertainty (annual NO2 tifs absent -> warning only)
run R/build/08_extract_ozone.R              # daily ozone
run R/build/09_extract_daily_no2.R          # HSTCM-NO2
run R/build/10_join_admin_panels.R          # -> Syria/joined_admin_panels/
( cd analysis && echo "=== $(date '+%H:%M:%S') analysis/run_all.R" && Rscript run_all.R > ../rebuild_logs/run_all.log 2>&1 ) || { echo "FAILED: analysis/run_all.R — see rebuild_logs/run_all.log"; tail -30 rebuild_logs/run_all.log; exit 1; }
echo "=== DONE. Outputs in $SYRIA_DATA_ROOT/Syria/joined_admin_panels/analysis_rerun/"

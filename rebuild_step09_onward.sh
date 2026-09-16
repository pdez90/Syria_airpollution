#!/bin/bash
# Re-run the HSTCM-NO2 extraction with the corrected orientation, then the join and analysis.
set -e; cd "$(dirname "$0")"
export SYRIA_DATA_ROOT=/Users/priyanka/Downloads
export GDRIVE_ROOT=/Users/priyanka/Downloads/GEE_exports
mkdir -p rebuild_logs
for s in R/build/09_extract_daily_no2.R R/build/10_join_admin_panels.R; do
  echo "=== $(date '+%H:%M:%S') $s"; Rscript "$s" > "rebuild_logs/$(basename "$s" .R).log" 2>&1 || { echo "FAILED: $s"; tail -30 "rebuild_logs/$(basename "$s" .R).log"; exit 1; }
done
echo "=== $(date '+%H:%M:%S') analysis/run_all.R"
( cd analysis && Rscript run_all.R > ../rebuild_logs/run_all.log 2>&1 ) || { echo "FAILED: run_all.R"; tail -30 rebuild_logs/run_all.log; exit 1; }
echo "=== DONE"

#!/bin/bash
# Resume the rebuild from step 10 (steps 04-09 already succeeded on 2026-09-15).
set -e; cd "$(dirname "$0")"
export SYRIA_DATA_ROOT=/Users/priyanka/Downloads
export GDRIVE_ROOT=/Users/priyanka/Downloads/GEE_exports
mkdir -p rebuild_logs
echo "=== $(date '+%H:%M:%S') R/build/10_join_admin_panels.R"
Rscript R/build/10_join_admin_panels.R > rebuild_logs/10_join_admin_panels.log 2>&1 || { echo "FAILED: step 10"; tail -30 rebuild_logs/10_join_admin_panels.log; exit 1; }
echo "=== $(date '+%H:%M:%S') analysis/run_all.R"
( cd analysis && Rscript run_all.R > ../rebuild_logs/run_all.log 2>&1 ) || { echo "FAILED: run_all.R"; tail -30 rebuild_logs/run_all.log; exit 1; }
echo "=== DONE. Outputs in $SYRIA_DATA_ROOT/Syria/joined_admin_panels/analysis_rerun/"

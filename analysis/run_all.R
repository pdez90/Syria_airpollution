# ============================================================
# run_all.R — re-run the final analysis stage end-to-end.
#
# Usage (from this folder, in R or RStudio):
#   source("run_all.R")
# Or from a terminal:
#   Rscript run_all.R
#
# Requires: data.table, ggplot2, lubridate, stringr, patchwork,
#           flextable, officer
# Inputs (set in 00_config.R):
#   joined_admin_panels/syria_district_joined_monthly_panel.csv
#   joined_admin_panels/syria_district_joined_daily_panel.csv
#   syria_all_sentinel_fire_daily.rds
# Outputs -> joined_admin_panels/analysis_rerun/{figures,tables,panels}
# ============================================================

# Run from inside the analysis_scripts folder
source("00_config.R")
source("01_build_event_panels.R")
source("02_main_figures.R")
source("03_si_figures.R")
source("04_tables.R")
source("05_maps.R")
source("06_district_area_stats.R")

message("\nAll done. Outputs in: ", out_dir)

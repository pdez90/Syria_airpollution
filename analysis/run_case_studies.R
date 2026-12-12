# ============================================================
# run_case_studies.R — FIRMS fire series, analysis panels, Figures 2-5,
# S1-S8 and Tables S1-S3. Run from this folder:
#   Rscript run_case_studies.R
# Outputs -> <Syria>/joined_admin_panels/analysis_output/{figures,tables,panels}
# ============================================================
source("00_config.R")
source("09_firms_fire_series.R")      # NASA FIRMS fire detections -> district-day series
source("01_build_event_panels.R")
source("02_main_figures.R")
source("03_si_figures.R")
source("04_tables.R")
source("05_maps.R")
source("06_district_area_stats.R")    # district areas quoted in Section 2.3
message("\nAll done. Outputs in: ", out_dir)

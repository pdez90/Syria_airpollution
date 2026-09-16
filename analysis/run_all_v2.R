# ============================================================
# run_all_v2.R — Sept 2026 revision (pre-war baseline, war-long span,
# daily acute events, revised event periods). Run from this folder:
#   Rscript run_all_v2.R
# Outputs -> <Syria>/joined_admin_panels/analysis_v2/{figures,tables,panels}
# The original analysis (run_all.R) is left untouched.
# ============================================================
source("00_config_v2.R")
source("01_build_event_panels_v2.R")
source("02_main_figures_v2.R")
source("03_si_figures_v2.R")
source("04_tables_v2.R")
source("05_maps_v2.R")
message("\nAll done. Outputs in: ", out_dir)

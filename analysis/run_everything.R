# ============================================================
# run_everything.R — reproduce every result, table and figure in the paper
# from the joined district panels, then check the numbers quoted in the text.
# Run from the analysis/ folder:   Rscript run_everything.R
#   1. run_case_studies.R       panels, Figures 2-5, S1-S8, Tables S1-S3
#   2. run_extended_analyses.R  UCDP panel, regression (Table S4, Figure S9), event-location
#                          analysis (Table S5, Figure S10), Figures 6 and S11, Table S6,
#                          website and app data, UCDP events by case study
#   3. 19_framework_figure.R   Figure 1
#   4. 20_check_paper_numbers.R  compares the numbers quoted in the text with the outputs
# Starts from <Syria>/joined_admin_panels/*.csv. Rebuilding those from the raw satellite
# files is a separate, much longer step (R/gee and R/build; see DATA_DOWNLOAD.md).
# ============================================================
t0 <- Sys.time()
source("run_case_studies.R")
source("run_extended_analyses.R")
source("19_framework_figure.R")
source("20_check_paper_numbers.R")
message("\nFinished in ", round(difftime(Sys.time(), t0, units = "mins"), 1), " minutes.")

# ============================================================
# run_extended_analyses.R — conflict-event panel and regressions, event-location
# analysis, Figures 6 and S11, Table S6, website and app data.
# Run from the analysis/ folder after run_case_studies.R:
#   setwd("analysis"); source("run_extended_analyses.R")
# Optional env vars: SYRIA_CONFLICT_DIR, SYRIA_FIRMS_DIR, SYRIA_DATA_ROOT, RUN_GEE.
# ============================================================
source("00_config.R")
steps <- c("10_conflict_event_panel.R",          # UCDP / ACLED -> district-month events
           "11_conflict_pollution_regression.R", # Table S4, Figure S9
           "12_acute_events_native_resolution.R",# Table S5, Figure S10
           "13_resolution_figure.R",             # Figure S11
           "14_key_results_figure.R",            # key-results figure
           "15_product_table.R",                 # Table S6
           "16_website_data.R",                  # docs/data/*.json for the website
           "17_shiny_data.R",                    # shiny/data/ for the Shiny app
           "18_case_ucdp_table.R")               # UCDP events by case study (Table S1 column)
for (s in steps) {
  message("\n==== ", s, " ====")
  ok <- tryCatch({ source(s, local = new.env()); TRUE },
                 error = function(e) { message("FAILED: ", s, " - ", conditionMessage(e)); FALSE })
  if (!ok && s %in% c("10_conflict_event_panel.R")) message("Skipping the regression until the UCDP file is in place.")
}
message("\nOutputs in ", out_dir)

# ============================================================
# run_figures.R — regenerate all figures. Run from the analysis/ folder:
#   setwd("analysis"); source("run_figures.R")
# Needs the panels from run_case_studies.R (01_) and, for S9-S11, run_extended_analyses.R.
#   Figure 1  19_framework_figure.R   (conceptual framework, no post-war boxes)
#   Figure 2  05_maps.R            (case-study map)       + Figures S6, S7
#   Figure 3  05_maps.R            (conflict phases)
#   Figure 4  02_main_figures.R    (acute events, daily)
#   Figure 5  02_main_figures.R    (long-duration processes)
#   Figure 6  14_key_results_figure.R (key results)
#   S1-S5, S8 03_si_figures.R;  S9 11_;  S10 12_;  S11 13_
# ============================================================
source("00_config.R")
for (s in c("19_framework_figure.R", "05_maps.R", "02_main_figures.R", "03_si_figures.R",
            "14_key_results_figure.R", "12_acute_events_native_resolution.R")) {
  message("\n==== ", s, " ====")
  tryCatch(source(s, local = new.env()), error = function(e) message("FAILED: ", s, " - ", conditionMessage(e)))
}
message("\nFigures in ", fig_dir)

# ============================================================
# 04_tables.R — Table S1 (event definitions), Table 1 (PM2.5
# before/during/after with anomalies), Table S2 (supporting
# pollutant z summary). CSVs + one Word file via flextable.
# ============================================================

# Sourcing: run from this folder (run_all.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

suppressPackageStartupMessages({
  library(flextable)
  library(officer)
})

acute_panel <- readRDS(file.path(panel_dir, "acute_panel.rds"))
long_panel  <- readRDS(file.path(panel_dir, "long_panel.rds"))

# ---------------- Table S1: event definitions ----------------
table_s1 <- events[, .(
  Pathway = event_type,
  Type = fifelse(analysis_type == "acute", "Acute", "Long"),
  `Event / process` = event_name,
  District = district,
  Start = format(event_start, "%Y-%m"),
  End = format(event_end, "%Y-%m"),
  `Focal date` = fifelse(analysis_type == "acute",
                         format(focal_date, "%Y-%m-%d"), "—")
)]
fwrite(table_s1, file.path(tab_dir, "Table_S1_event_definitions.csv"))

# ---------------- Table 1: before/during/after ----------------
fmt_cell <- function(m, a) sprintf("%.1f (%+.1f)", m, a)

acute_t <- acute_panel[, .(
  mean_pm25 = mean(pm25, na.rm = TRUE),
  mean_anom = mean(pm25_anomaly, na.rm = TRUE)
), by = .(event_type, event_name, district,
          period = fcase(event_period == "Before", "Before",
                         event_period == "Event month", "During",
                         event_period == "After", "After"))]

long_t <- long_panel[, .(
  mean_pm25 = mean(pm25, na.rm = TRUE),
  mean_anom = mean(pm25_anomaly, na.rm = TRUE)
), by = .(event_type, event_name, district,
          period = fcase(process_period == "Before process", "Before",
                         process_period == "Process window", "During",
                         process_period == "After process", "After"))]

t1 <- rbind(acute_t, long_t)
t1[, cell := fmt_cell(mean_pm25, mean_anom)]
table_1 <- dcast(t1, event_type + event_name + district ~ period,
                 value.var = "cell")
setnames(table_1,
         c("event_type", "event_name", "district"),
         c("Pathway", "Case study", "District"),
         skip_absent = TRUE)
setcolorder(table_1,
            intersect(c("Pathway", "Case study", "District",
                        "Before", "During", "After"), names(table_1)))
setorder(table_1, Pathway)
fwrite(table_1, file.path(tab_dir, "Table_1_pm25_before_during_after.csv"))

# ---------------- Table S2: supporting pollutant z summary ----------------
support_vars <- intersect(
  c("Daily NO2", "Daily O3", "Sentinel NO2", "Sentinel CO",
    "Sentinel SO2", "Sentinel HCHO", "Fire PM2.5", "FRP", "Fire count"),
  names(long_panel)
)
long_support <- melt(
  long_panel,
  id.vars = c("event_id", "event_type", "event_name"),
  measure.vars = support_vars,
  variable.name = "pollutant", value.name = "value"
)
long_support <- long_support[!is.na(value)]
long_support[, n_nonmiss := .N, by = .(event_id, pollutant)]
long_support <- long_support[n_nonmiss >= 4]
long_support[, value_z := z_within(value), by = .(event_id, pollutant)]
long_support <- long_support[!is.na(value_z)]

table_s2 <- long_support[, .(
  `Max z` = round(max(value_z), 2),
  `Min z` = round(min(value_z), 2),
  `n months` = .N
), by = .(Pathway = event_type, `Case study` = event_name,
          Pollutant = pollutant)]
setorder(table_s2, Pathway, `Case study`, Pollutant)
fwrite(table_s2, file.path(tab_dir, "Table_S2_supporting_pollutant_summary.csv"))

# ---------------- Word-ready file ----------------
doc <- read_docx()
doc <- body_add_par(doc, "Re-run analysis tables", style = "heading 1")
doc <- body_add_par(doc, "Table S1. Event definitions", style = "heading 2")
doc <- body_add_flextable(doc, autofit(theme_booktabs(flextable(table_s1))))
doc <- body_add_par(doc, "Table 1. District-level PM2.5 before, during, and after conflict events. Mean PM2.5 (ug/m3) with mean anomaly in parentheses.", style = "heading 2")
doc <- body_add_flextable(doc, autofit(theme_booktabs(flextable(table_1))))
doc <- body_add_par(doc, "Table S2. Supporting pollutant z-score summary (long-duration case studies)", style = "heading 2")
doc <- body_add_flextable(doc, autofit(theme_booktabs(flextable(table_s2))))
print(doc, target = file.path(tab_dir, "rerun_word_ready_tables.docx"))

message("Tables written to ", tab_dir)

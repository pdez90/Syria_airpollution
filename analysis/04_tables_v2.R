# ============================================================
# 04_tables_v2.R — revised tables
#   Table S1 : event definitions (event period vs analysis span, data used)
#   Table S3a: long-term processes — PM2.5 pre-war mean, and mean PM2.5
#              (anomaly vs pre-war) in the event period and in the rest of
#              the war (March 2011 - December 2024)
#   Table S3b: acute events — daily metric before / during / after
#   Table S2 : supporting pollutants, z-scores over the war span, with the
#              largest excursion inside the event period
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")

long_panel   <- readRDS(file.path(panel_dir, "long_panel.rds"))
acute_daily  <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
monthly      <- readRDS(file.path(panel_dir, "monthly_district_panel.rds"))
long_support <- readRDS(file.path(panel_dir, "long_support_z.rds"))

fmt_d <- function(d, unit = "month") if (unit == "day") format(d, "%d %b %Y") else format(d, "%b %Y")

# ---------------- Table S1 ----------------
table_s1 <- events[, .(
  Pathway = event_type,
  Type = fifelse(analysis_type == "acute", "Acute (daily)", "Long-term (monthly)"),
  `Event / process` = event_name,
  District = district,
  `Event period` = fifelse(analysis_type == "acute",
                           fifelse(event_start == event_end, format(event_start, "%d %b %Y"),
                                   paste0(format(event_start, "%d %b %Y"), " – ", format(event_end, "%d %b %Y"))),
                           paste0(format(event_start, "%b %Y"), " – ", format(event_end, "%b %Y"))),
  `Analysis span` = paste0(fifelse(analysis_type == "acute", format(analysis_start, "%d %b %Y"), format(analysis_start, "%b %Y")),
                           " – ",
                           fifelse(analysis_type == "acute", format(analysis_end, "%d %b %Y"), format(analysis_end, "%b %Y"))),
  `Primary metric` = fifelse(analysis_type == "acute",
                             fifelse(acute_metric == "Fire PM2.5", "Daily fire-attributable PM2.5", "Daily HSTCM tropospheric NO2"),
                             "Monthly PM2.5 (ACAG)")
)]
fwrite(table_s1, file.path(tab_dir, "Table_S1_event_definitions_v2.csv"))

# ---------------- Table S3a: long-term processes ----------------
fmt_cell <- function(m, a) sprintf("%.1f (%+.1f)", m, a)
prewar_mean <- monthly[month_date >= prewar_start & month_date <= prewar_end,
                       .(prewar_pm25 = mean(pm25, na.rm = TRUE)), by = district]
lp <- merge(long_panel, prewar_mean, by = "district")
s3a <- lp[, .(
  `Pre-war mean (2000–Feb 2011)` = sprintf("%.1f", prewar_pm25[1]),
  `Event period` = fmt_cell(mean(pm25[in_event]), mean(pm25_anomaly[in_event])),
  `Rest of war` = if (any(!in_event)) fmt_cell(mean(pm25[!in_event]), mean(pm25_anomaly[!in_event])) else "—",
  `Whole war (Mar 2011–Dec 2024)` = fmt_cell(mean(pm25), mean(pm25_anomaly)),
  `Event months` = sum(in_event),
  `Event-period months above pre-war (%)` = sprintf("%.0f", 100 * mean(pm25_anomaly[in_event] > 0)),
  event_anom = mean(pm25_anomaly[in_event]),
  rest_anom = if (any(!in_event)) mean(pm25_anomaly[!in_event]) else NA_real_,
  war_anom = mean(pm25_anomaly)
), by = .(Pathway = event_type, `Case study` = event_name, District = district)]
setorder(s3a, Pathway)
fwrite(s3a, file.path(tab_dir, "Table_S3a_long_processes_prewar_baseline.csv"))

# ---------------- Table S3b: acute events (daily) ----------------
s3b <- acute_daily[, .(mean = mean(value, na.rm = TRUE), max = max(value, na.rm = TRUE), n = sum(!is.na(value)),
                       fires = sum(`Fire count`, na.rm = TRUE), frp = sum(FRP, na.rm = TRUE)),
                   by = .(Pathway = event_type, `Case study` = event_name, Metric = metric, period)]
s3b_w <- dcast(s3b, Pathway + `Case study` + Metric ~ period,
               value.var = c("mean", "max", "n", "fires", "frp"))
s3b_w[, `Event vs before (%)` := round(100 * (mean_Event / mean_Before - 1))]
s3b_w[, `After vs before (%)` := round(100 * (mean_After / mean_Before - 1))]
fwrite(s3b_w, file.path(tab_dir, "Table_S3b_acute_events_daily.csv"))

# ---------------- Table S2 ----------------
table_s2 <- long_support[, {
  ie <- in_event
  im <- which.max(value_z)
  .(`Max z` = round(max(value_z), 2),
    `Month of max` = format(month_date[im], "%Y-%m"),
    `Min z` = round(min(value_z), 2),
    `Max z in event period` = if (any(ie)) round(max(value_z[ie]), 2) else NA_real_,
    `Mean z in event period` = if (any(ie)) round(mean(value_z[ie]), 2) else NA_real_,
    `n months` = .N)
}, by = .(Pathway = event_type, `Case study` = event_name, Pollutant = pollutant)]
setorder(table_s2, Pathway, `Case study`, Pollutant)
fwrite(table_s2, file.path(tab_dir, "Table_S2_supporting_pollutant_summary_v2.csv"))

# ---------------- Word file (optional) ----------------
if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  library(flextable); library(officer)
  s3a_out <- s3a[, !c("event_anom", "rest_anom", "war_anom")]
  doc <- read_docx()
  for (x in list(list("Table S1. Event definitions", table_s1),
                 list("Table S3a. Long-term processes vs pre-war baseline", s3a_out),
                 list("Table S3b. Acute events, daily", s3b_w),
                 list("Table S2. Supporting pollutants", table_s2))) {
    doc <- body_add_par(doc, x[[1]], style = "heading 2")
    doc <- body_add_flextable(doc, autofit(theme_booktabs(flextable(x[[2]]))))
  }
  print(doc, target = file.path(tab_dir, "v2_word_ready_tables.docx"))
}
message("v2 tables written to ", tab_dir)

# ============================================================
# 01_build_event_panels.R — final datasets -> analysis panels
# Reads the joined district panels + fire RDS, computes the
# PM2.5 climatology/anomaly, monthly supporting pollutants,
# and fire sums; builds acute_panel and long_panel.
# Saves panels to panel_dir for the figure/table scripts.
# ============================================================

# Sourcing: run from this folder (run_all.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

# ---------------- Read final datasets ----------------
district_monthly <- fread(monthly_panel_csv)
district_daily   <- fread(daily_panel_csv)

district_monthly[, month_date := as.Date(month_date)]
district_daily[, date := as.Date(date)]
district_daily[, month_date := floor_date(date, "month")]

# ---------------- PM2.5 monthly + climatology ----------------
pm_unc_col <- intersect(
  c("pm25_uncertainty", "pm25_uncertainty_monthly", "PM25_uncertainty"),
  names(district_monthly)
)[1]

pm <- district_monthly[, .(
  district = as.character(zone_name),
  month_date,
  pm25 = as.numeric(pm25_monthly)
)]

if (!is.na(pm_unc_col)) {
  pm[, pm25_unc := as.numeric(district_monthly[[pm_unc_col]])]
  pm[, pm25_lower := pm25 - pm25_unc]
  pm[, pm25_upper := pm25 + pm25_unc]
} else {
  pm[, `:=`(pm25_unc = NA_real_, pm25_lower = NA_real_, pm25_upper = NA_real_)]
}

pm[, month := month(month_date)]
# District x calendar-month climatology across all available years
pm[, pm25_clim := mean(pm25, na.rm = TRUE), by = .(district, month)]
pm[, pm25_anomaly := pm25 - pm25_clim]

# ---------------- Supporting pollutants (daily -> monthly means) ----------------
pollutant_candidates <- c(
  "global_no2_daily", "no2_daily", "daily_no2",
  "ozone_daily", "o3_daily", "daily_o3",
  "sentinel_s5p_no2", "sentinel_s5p_hcho",
  "sentinel_s5p_co", "sentinel_s5p_so2",
  "wildfire_smoke_firepm25_mean",
  "wildfire_smoke_firepm25_mean.x",
  "wildfire_smoke_firepm25_mean.y"
)
support_cols <- intersect(pollutant_candidates, names(district_daily))

support <- district_daily[, lapply(.SD, function(x) {
  x <- as.numeric(x)
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}), by = .(district = as.character(zone_name), month_date),
   .SDcols = support_cols]

rename_map <- c(
  global_no2_daily = "Daily NO2", no2_daily = "Daily NO2", daily_no2 = "Daily NO2",
  ozone_daily = "Daily O3", o3_daily = "Daily O3", daily_o3 = "Daily O3",
  sentinel_s5p_no2 = "Sentinel NO2", sentinel_s5p_hcho = "Sentinel HCHO",
  sentinel_s5p_co = "Sentinel CO", sentinel_s5p_so2 = "Sentinel SO2",
  wildfire_smoke_firepm25_mean = "Fire PM2.5",
  wildfire_smoke_firepm25_mean.x = "Fire PM2.5",
  wildfire_smoke_firepm25_mean.y = "Fire PM2.5"
)
for (old in names(rename_map)) {
  if (old %in% names(support)) setnames(support, old, rename_map[[old]])
}

# ---------------- Fire counts + FRP (daily -> monthly sums) ----------------
if (file.exists(fire_rds)) {
  fire_raw <- as.data.table(readRDS(fire_rds))
  fire_raw[, date := as.Date(date)]
  fire_raw[, month_date := floor_date(date, "month")]

  fire_cols <- intersect(
    c("fire_count_all", "frp_sum_all", "fire_count_highconf", "frp_sum_highconf"),
    names(fire_raw)
  )
  sensor_regex <- if (FIRE_SENSORS == "modis") "MODIS" else "MODIS|VIIRS"
  fire <- fire_raw[
    admin_level == "district" & str_detect(dataset, sensor_regex),
    lapply(.SD, function(x) sum(as.numeric(x), na.rm = TRUE)),
    by = .(district = as.character(zone_id), month_date),
    .SDcols = fire_cols
  ]
  if ("frp_sum_all" %in% names(fire))   setnames(fire, "frp_sum_all", "FRP")
  if ("fire_count_all" %in% names(fire)) setnames(fire, "fire_count_all", "Fire count")
} else {
  warning("Fire RDS not found: ", fire_rds)
  fire <- data.table(district = character(), month_date = as.Date(character()))
}

monthly <- Reduce(
  function(x, y) merge(x, y, by = c("district", "month_date"), all.x = TRUE),
  list(pm, support, fire)
)

# Conceptual process end (event_end, reported in Table S1) vs the
# end usable for analysis: min(event_end, last available month).
# event_end itself is never mutated.
events[, analysis_end := pmin(event_end, max(monthly$month_date, na.rm = TRUE))]

# ---------------- Acute panel (focal month +/- 3) ----------------
acute_events <- events[analysis_type == "acute"]

acute_panel <- rbindlist(lapply(seq_len(nrow(acute_events)), function(i) {
  ev <- acute_events[i]
  focal_month <- floor_date(ev$focal_date, "month")
  d <- copy(monthly[
    district == ev$district &
      month_date >= focal_month %m-% months(3) &
      month_date <= focal_month %m+% months(3)
  ])
  if (nrow(d) == 0) return(NULL)
  d[, `:=`(
    event_id = ev$event_id, event_type = ev$event_type,
    event_name = ev$event_name, focal_month = focal_month,
    months_from_event = interval(focal_month, month_date) %/% months(1),
    event_label = paste0(ev$event_name, "\n", ev$district, ", ",
                         format(focal_month, "%Y-%m"))
  )]
  d
}), use.names = TRUE, fill = TRUE)

acute_panel <- acute_panel[!is.na(pm25)]
acute_panel[, event_period := fifelse(
  months_from_event < 0, "Before",
  fifelse(months_from_event == 0, "Event month", "After"))]

# ---------------- Long panel (window +/- 12 months) ----------------
long_events <- events[analysis_type == "long"]

long_panel <- rbindlist(lapply(seq_len(nrow(long_events)), function(i) {
  ev <- long_events[i]
  d <- copy(monthly[
    district == ev$district &
      month_date >= ev$event_start %m-% months(12) &
      month_date <= ev$analysis_end %m+% months(12)
  ])
  if (nrow(d) == 0) return(NULL)
  d[, `:=`(
    event_id = ev$event_id, event_type = ev$event_type,
    event_name = ev$event_name,
    event_start = ev$event_start, event_end = ev$analysis_end,
    event_label = paste0(ev$event_name, "\n", ev$district, ", ",
                         format(ev$event_start, "%Y-%m"), " to ",
                         format(ev$event_end, "%Y-%m")),
    process_period = fifelse(
      month_date < ev$event_start, "Before process",
      fifelse(month_date > ev$analysis_end, "After process", "Process window"))
  )]
  d
}), use.names = TRUE, fill = TRUE)

long_panel <- long_panel[!is.na(pm25)]

# ---------------- Save ----------------
saveRDS(monthly,     file.path(panel_dir, "monthly_district_panel.rds"))
saveRDS(acute_panel, file.path(panel_dir, "acute_panel.rds"))
saveRDS(long_panel,  file.path(panel_dir, "long_panel.rds"))
fwrite(events,       file.path(panel_dir, "event_definitions_used.csv"))

message("Panels built: ", nrow(acute_panel), " acute rows, ",
        nrow(long_panel), " long rows, ",
        uniqueN(monthly$district), " districts in monthly panel.")

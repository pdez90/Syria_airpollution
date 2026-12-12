# ============================================================
# 01_build_event_panels.R — joined district panels -> analysis
# panels (pre-war baseline, war-long span, daily acute).
# ============================================================
if (!exists("war_start")) source("00_config.R")

district_monthly <- fread(monthly_panel_csv)
district_daily   <- fread(daily_panel_csv)
district_monthly[, month_date := as.Date(sprintf("%04d-%02d-01", as.integer(year), as.integer(month)))]
district_daily[, date := as.Date(date)]
# The joined daily panel carries two rows per district-day (fire/active-fire
# columns on one, NO2/ozone/Sentinel on the other). Collapse to one row,
# keeping the first non-missing value of each column.
first_nonmiss <- function(x) { x <- as.numeric(x); x <- x[!is.na(x)]; if (length(x)) x[1] else NA_real_ }
num_cols <- setdiff(names(district_daily), c("zone_id", "zone_name", "date", "admin_level",
                                             "zone_uid", "zone_code", "zone_label", "year", "month", "yyyymm"))
district_daily <- district_daily[, lapply(.SD, first_nonmiss),
                                 by = .(zone_name, date), .SDcols = num_cols]
district_daily[, month_date := floor_date(date, "month")]

# ---------------- PM2.5 monthly, pre-war climatology, anomalies ----------------
pm <- district_monthly[, .(district = as.character(zone_name), month_date,
                           pm25 = as.numeric(pm25_monthly),
                           pm25_unc = as.numeric(pm25_uncertainty))]
# The joined monthly panel carries a second, empty row per district-month
# (zone_uid spelled DIS_* and district_*); keep only rows with PM2.5.
pm <- unique(pm[!is.na(pm25)], by = c("district", "month_date"))
pm[, `:=`(pm25_lower = pm25 - pm25_unc, pm25_upper = pm25 + pm25_unc, month = month(month_date))]
# (a) all-years climatology (for reference)
pm[, pm25_clim_all := mean(pm25, na.rm = TRUE), by = .(district, month)]
# (b) PRE-WAR climatology 2000-02..2011-02 (the panel starts in February 2000)
prewar <- pm[month_date >= prewar_start & month_date <= prewar_end,
             .(pm25_clim_prewar = mean(pm25, na.rm = TRUE), n_prewar_years = .N), by = .(district, month)]
pm <- merge(pm, prewar, by = c("district", "month"), all.x = TRUE)
pm[, pm25_anomaly := pm25 - pm25_clim_prewar]         # anomaly vs pre-war baseline (used throughout)
pm[, pm25_anomaly_allyears := pm25 - pm25_clim_all]

# ---------------- Supporting pollutants (daily -> monthly means) ----------------
support_map <- c(global_no2_daily = "Daily NO2", ozone_daily = "Daily O3",
                 sentinel_s5p_no2 = "Sentinel NO2", sentinel_s5p_hcho = "Sentinel HCHO",
                 sentinel_s5p_co = "Sentinel CO", sentinel_s5p_so2 = "Sentinel SO2",
                 wildfire_smoke_firepm25_mean = "Fire PM2.5")
support_cols <- intersect(names(support_map), names(district_daily))
support <- district_daily[, lapply(.SD, function(x) { x <- as.numeric(x); if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE) }),
                          by = .(district = as.character(zone_name), month_date), .SDcols = support_cols]
setnames(support, support_cols, support_map[support_cols])

# ---------------- Fire counts + FRP: daily sensor sums -> monthly sums ----------------
cnt_cols <- grep("^activefire_.*_fire_count_all$", names(district_daily), value = TRUE)
frp_cols <- grep("^activefire_.*_frp_sum_all$",   names(district_daily), value = TRUE)
if (FIRE_SENSORS == "modis") { cnt_cols <- grep("modis", cnt_cols, value = TRUE); frp_cols <- grep("modis", frp_cols, value = TRUE) }
fire_daily <- district_daily[, .(district = as.character(zone_name), date, month_date,
                                 `Fire count` = rowSums(as.matrix(.SD[, cnt_cols, with = FALSE]), na.rm = TRUE),
                                 FRP = rowSums(as.matrix(.SD[, frp_cols, with = FALSE]), na.rm = TRUE))]
if (FIRE_SOURCE == "firms") {
  # Fire series used in the paper: NASA FIRMS detections, MODIS (1 km) plus VIIRS S-NPP (375 m),
  # built by 09_firms_fire_series.R. Set FIRE_SOURCE <- "gee" in 00_config.R to use the 1 km gridded series instead.
  fd <- readRDS(file.path(panel_dir, "firms_district_daily.rds"))
  if (FIRE_SENSORS == "modis") fd <- fd[sensor == "MODIS 1 km"]
  if (FIRE_SENSORS == "viirs") fd <- fd[sensor == "VIIRS 375 m"]
  fd <- fd[, .(`Fire count` = as.numeric(sum(detections)), FRP = sum(frp),
               `Fire count (no static)` = as.numeric(sum(detections_ns)), `FRP (no static)` = sum(frp_ns)), by = .(district, date)]
  fire_daily <- merge(fire_daily[, .(district, date, month_date)], fd, by = c("district", "date"), all.x = TRUE)
  for (v in c("Fire count", "FRP", "Fire count (no static)", "FRP (no static)")) set(fire_daily, which(is.na(fire_daily[[v]])), v, 0)
}
fire <- fire_daily[, lapply(.SD, sum), by = .(district, month_date), .SDcols = setdiff(names(fire_daily), c("district", "date", "month_date"))]

monthly <- Reduce(function(x, y) merge(x, y, by = c("district", "month_date"), all.x = TRUE), list(pm, support, fire))
setorder(monthly, district, month_date)

# ---------------- Long panel: common war-long span, event period flagged ----------------
long_events <- events[analysis_type == "long"]
long_panel <- rbindlist(lapply(seq_len(nrow(long_events)), function(i) {
  ev <- long_events[i]
  d <- copy(monthly[district == ev$district & month_date >= ev$analysis_start & month_date <= ev$analysis_end])
  d[, `:=`(event_id = ev$event_id, event_type = ev$event_type, event_name = ev$event_name,
           event_start = floor_date(ev$event_start, "month"), event_end = floor_date(ev$event_end, "month"),
           event_label = paste0(ev$event_name, "\n", ev$district, "; event period ",
                                format(ev$event_start, "%Y-%m"), " to ", format(ev$event_end, "%Y-%m")))]
  d[, in_event := month_date >= event_start & month_date <= event_end]
  d[, war_period := fifelse(in_event, "Event period",
                     fifelse(month_date < event_start, "War, before event period", "War, after event period"))]
  d
}), use.names = TRUE, fill = TRUE)
long_panel <- long_panel[!is.na(pm25)]

# ---------------- Acute panel: DAILY, event days +/- 7 ----------------
acute_events <- events[analysis_type == "acute"]
daily_metric_cols <- c("Fire PM2.5" = "wildfire_smoke_firepm25_mean", "Daily NO2" = "global_no2_daily")
acute_daily <- rbindlist(lapply(seq_len(nrow(acute_events)), function(i) {
  ev <- acute_events[i]
  d <- district_daily[zone_name == ev$district & date >= ev$analysis_start & date <= ev$analysis_end,
                      .(district = as.character(zone_name), date,
                        `Fire PM2.5` = as.numeric(wildfire_smoke_firepm25_mean),
                        `Daily NO2`  = as.numeric(global_no2_daily))]
  fd <- fire_daily[district == ev$district, .(district, date, `Fire count`, FRP)]
  d <- merge(d, fd, by = c("district", "date"), all.x = TRUE)
  d[, `:=`(event_id = ev$event_id, event_type = ev$event_type, event_name = ev$event_name,
           metric = ev$acute_metric, event_start = ev$event_start, event_end = ev$event_end,
           days_from_event = as.integer(date - ev$event_start),
           period = fifelse(date < ev$event_start, "Before",
                     fifelse(date > ev$event_end, "After", "Event")),
           event_label = paste0(ev$event_name, "\n", ev$district, "; ",
                                if (ev$event_start == ev$event_end) format(ev$event_start, "%d %b %Y")
                                else paste(format(ev$event_start, "%d"), "–", format(ev$event_end, "%d %b %Y"))))]
  d[, value := if (ev$acute_metric == "Fire PM2.5") `Fire PM2.5` else `Daily NO2`]
  d
}), use.names = TRUE, fill = TRUE)
acute_daily[, period := factor(period, levels = c("Before", "Event", "After"))]

# Monthly PM2.5 context for the acute events (focal month +/- 3), kept for the SI
acute_monthly <- rbindlist(lapply(seq_len(nrow(acute_events)), function(i) {
  ev <- acute_events[i]; fm <- floor_date(ev$event_start, "month")
  d <- copy(monthly[district == ev$district & month_date >= fm %m-% months(3) & month_date <= fm %m+% months(3)])
  d[, `:=`(event_id = ev$event_id, event_type = ev$event_type, event_name = ev$event_name,
           focal_month = fm, months_from_event = interval(fm, month_date) %/% months(1),
           event_label = paste0(ev$event_name, "\n", ev$district, ", ", format(fm, "%Y-%m")))]
  d
}), use.names = TRUE, fill = TRUE)

saveRDS(monthly,       file.path(panel_dir, "monthly_district_panel.rds"))
saveRDS(long_panel,    file.path(panel_dir, "long_panel.rds"))
saveRDS(acute_daily,   file.path(panel_dir, "acute_daily_panel.rds"))
saveRDS(acute_monthly, file.path(panel_dir, "acute_monthly_panel.rds"))
fwrite(events,         file.path(panel_dir, "event_definitions_used.csv"))
message("panels: ", nrow(long_panel), " long rows, ", nrow(acute_daily), " acute daily rows, ",
        uniqueN(monthly$district), " districts; pre-war baseline years per month: ",
        paste(range(prewar$n_prewar_years), collapse = "-"))

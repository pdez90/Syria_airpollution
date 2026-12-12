# ============================================================
# 16_website_data.R — export compact JSON for the project website
# (docs/, served by GitHub Pages). Re-run after any change to the panels.
#   docs/data/districts.geojson  simplified OCHA admin-2 boundaries
#   docs/data/monthly.json       district x month series (2000-2024)
#   docs/data/cases.json         case studies C1-C12 (Table 1 / Table S1)
#   docs/data/acute_daily.json   daily series for the three acute events
#   docs/data/phases.json        conflict-phase change (Figure 3)
# ============================================================
if (!exists("war_start")) source("00_config.R")
suppressPackageStartupMessages({ library(sf); library(jsonlite) })
sf_use_s2(FALSE)

site_dir <- Sys.getenv("SYRIA_SITE_DIR", unset = normalizePath(file.path("..", "docs"), mustWork = FALSE))
dir.create(file.path(site_dir, "data"), recursive = TRUE, showWarnings = FALSE)
r2 <- function(x, d = 2) { x <- round(as.numeric(x), d); x[!is.finite(x)] <- NA; x }

# ---- boundaries ----
adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
adm2 <- adm2[, c("adm2_name", "adm1_name", "area_sqkm")]
names(adm2)[1:2] <- c("name", "governorate")
adm2s <- st_simplify(adm2, preserveTopology = TRUE, dTolerance = 0.004)
adm2s$area_sqkm <- round(adm2s$area_sqkm)
cent <- suppressWarnings(st_coordinates(st_point_on_surface(adm2)))
adm2s$lon <- round(cent[, 1], 4); adm2s$lat <- round(cent[, 2], 4)
gj <- file.path(site_dir, "data", "districts.geojson")
if (file.exists(gj)) file.remove(gj)
st_write(adm2s, gj, driver = "GeoJSON", quiet = TRUE, layer_options = "COORDINATE_PRECISION=4")

# ---- monthly series ----
m <- readRDS(file.path(panel_dir, "monthly_district_panel.rds"))
cf <- file.path(panel_dir, "conflict_district_month.rds")
if (file.exists(cf)) m <- merge(m, readRDS(cf)[, .(district, month_date, ucdp_events, ucdp_deaths)],
                                by = c("district", "month_date"), all.x = TRUE)
months <- seq(min(m$month_date), max(m$month_date), by = "month")
districts <- sort(unique(m$district))
grid <- CJ(district = districts, month_date = months)
m <- merge(grid, m, by = c("district", "month_date"), all.x = TRUE)
setorder(m, district, month_date)
vars <- list(
  pm25         = list(col = "pm25",          label = "PM2.5 (µg/m³)",                         digits = 1),
  pm25_anomaly = list(col = "pm25_anomaly",  label = "PM2.5 anomaly vs pre-war (µg/m³)",      digits = 1),
  no2          = list(col = "Daily NO2",     label = "Tropospheric NO2, HSTCM (10¹⁵ molec/cm²)", digits = 2),
  fire_pm25    = list(col = "Fire PM2.5",    label = "Fire-attributable PM2.5 (µg/m³)",       digits = 2),
  fire_count   = list(col = "Fire count",    label = "Active-fire detections (monthly sum)",  digits = 0),
  frp          = list(col = "FRP",           label = "Fire radiative power (MW, monthly sum)", digits = 0),
  o3           = list(col = "Daily O3",      label = "Surface O3, MDA8 (µg/m³)",              digits = 1),
  s5p_no2      = list(col = "Sentinel NO2",  label = "Sentinel-5P NO2 (mol/m²)",              digits = 6),
  s5p_co       = list(col = "Sentinel CO",   label = "Sentinel-5P CO (mol/m²)",               digits = 5),
  ucdp_events  = list(col = "ucdp_events",   label = "UCDP conflict events",                  digits = 0),
  ucdp_deaths  = list(col = "ucdp_deaths",   label = "UCDP fatalities (best estimate)",       digits = 0))
vars <- Filter(function(v) v$col %in% names(m), vars)
series <- lapply(vars, function(v) lapply(districts, function(d) r2(m[district == d][[v$col]], v$digits)))
clim <- m[month_date <= prewar_end, .(clim = mean(pm25, na.rm = TRUE)), by = .(district, mo = month(month_date))]
prewar_clim <- lapply(districts, function(d) r2(clim[district == d][order(mo)]$clim, 1))
# district summaries computed exactly as in Table S3a, so the website shows the same rounded values as the paper
prewar_mean <- sapply(districts, function(d) r2(mean(m[district == d & month_date <= prewar_end]$pm25, na.rm = TRUE), 2))
war_anom <- sapply(districts, function(d) r2(mean(m[district == d & month_date >= war_start & month_date <= war_end]$pm25_anomaly, na.rm = TRUE), 3))
write_json(list(months = format(months, "%Y-%m"), districts = districts,
                vars = lapply(vars, function(v) v[c("label")]), series = series, prewar_clim = prewar_clim,
                prewar_mean = unname(prewar_mean), war_anom = unname(war_anom),
                phases = list(list(name = "Pre-conflict", start = "2000-02", end = "2011-02"),
                              list(name = "Early conflict", start = "2011-03", end = "2013-12"),
                              list(name = "Fragmentation / ISIS expansion", start = "2014-01", end = "2016-12"),
                              list(name = "Reconsolidation / late conflict", start = "2017-01", end = "2019-12"),
                              list(name = "Post-2020 conflict period", start = "2020-01", end = "2024-12"))),
           file.path(site_dir, "data", "monthly.json"), auto_unbox = TRUE, na = "null", digits = NA)

# ---- case studies ----
case_ids <- c("Ma'arat al-Nu'man incendiary attack" = "C1", "Darayya incendiary attack" = "C2",
  "Homs civilian evacuations" = "C3", "Siege of Yarmouk Camp" = "C4",
  "Informal oil production, al-Malikiyah" = "C5", "Informal oil production, Deir-ez-Zor" = "C6",
  "Baniyas power station and refinery operations" = "C7", "Homs refinery operations" = "C8",
  "Essential services disrupted, Ma'arat al-Nu'man" = "C9", "ISIS occupation of Raqqa" = "C10",
  "Sugar production, Homs" = "C11", "Shaykh Najjar Industrial City operations" = "C12")
s3a <- fread(file.path(tab_dir, "Table_S3a_long_processes_prewar_baseline.csv"), encoding = "UTF-8")
s3b <- fread(file.path(tab_dir, "Table_S3b_acute_events_daily.csv"), encoding = "UTF-8")
ev <- copy(events)
ev[, id := case_ids[event_name]]
ev <- merge(ev, data.table(district = adm2s$name, lon = adm2s$lon, lat = adm2s$lat), by = "district", all.x = TRUE)
ev <- merge(ev, s3a[, .(event_name = `Case study`, event_anom = r2(event_anom, 3), rest_anom = r2(rest_anom, 3),
                        pct_above = `Event-period months above pre-war (%)`)], by = "event_name", all.x = TRUE)
ev <- merge(ev, s3b[, .(event_name = `Case study`, before = r2(mean_Before), during = r2(mean_Event), after = r2(mean_After),
                        fires_event = r2(fires_Event, 0), frp_event = r2(frp_Event, 0))], by = "event_name", all.x = TRUE)
ev[, num := as.integer(sub("C", "", id))]; setorder(ev, num)
cases <- ev[, .(id, name = event_name, pathway = as.character(event_type), type = analysis_type, district,
                start = format(event_start), end = format(event_end),
                analysis_start = format(analysis_start), analysis_end = format(analysis_end),
                metric = fifelse(is.na(acute_metric), "Monthly PM2.5 anomaly", acute_metric),
                lon, lat, event_anom, rest_anom, pct_above, before, during, after, fires_event, frp_event)]
write_json(cases, file.path(site_dir, "data", "cases.json"), auto_unbox = TRUE, na = "null", digits = NA)

# ---- acute daily ----
ad <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
ad[, id := case_ids[event_name]]
acute <- lapply(split(ad, ad$id), function(d) {
  setorder(d, date)
  list(id = d$id[1], metric = d$metric[1], dates = format(d$date), value = r2(d$value, 3),
       fire_pm25 = r2(d$`Fire PM2.5`, 3), no2 = r2(d$`Daily NO2`, 3),
       fire_count = r2(d$`Fire count`, 0), frp = r2(d$FRP, 0), period = as.character(d$period))
})
write_json(unname(acute), file.path(site_dir, "data", "acute_daily.json"), auto_unbox = TRUE, na = "null", digits = NA)

# ---- phase change (Figure 3): mean monthly anomaly within each phase (deseasonalised; see 05_maps.R) ----
ph <- m[!is.na(pm25_anomaly) & month_date >= war_start, .(pm25 = mean(pm25_anomaly)), by = .(district,
        phase = cut(month_date, breaks = as.Date(c("2000-01-01", "2011-03-01", "2014-01-01", "2017-01-01", "2020-01-01", "2025-01-01")),
                    labels = c("pre", "early", "frag", "recon", "post2020"), right = FALSE))]
ph <- dcast(ph, district ~ phase, value.var = "pm25")
phases <- ph[, .(district, early = r2(early, 3), frag = r2(frag, 3), recon = r2(recon, 3), post2020 = r2(post2020, 3))]
write_json(phases, file.path(site_dir, "data", "phases.json"), na = "null", digits = NA)
message("Website data written to ", file.path(site_dir, "data"))

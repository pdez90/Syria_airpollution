# ============================================================
# 17_shiny_data.R — data bundle for the Shiny app in ../shiny/
# (deployable to Posit Connect Cloud). Re-run after the panels change.
#   shiny/data/districts.geojson  simplified OCHA admin-2 boundaries
#   shiny/data/monthly.rds        district x month panel (pollution + UCDP)
#   shiny/data/cases.rds          case studies C1-C12 with key results
#   shiny/data/acute_daily.rds    daily series for C1-C3
#   shiny/data/phases.rds         PM2.5 change by conflict phase (Figure 3)
#   shiny/data/regression.rds     Table S4 (if 11_ has been run)
# ============================================================
if (!exists("war_start")) source("00_config.R")
suppressPackageStartupMessages({ library(sf); library(jsonlite) })
sf_use_s2(FALSE)

app_dir <- Sys.getenv("SYRIA_SHINY_DIR", unset = normalizePath(file.path("..", "shiny"), mustWork = FALSE))
dd <- file.path(app_dir, "data"); dir.create(dd, recursive = TRUE, showWarnings = FALSE)

# ---- boundaries (GeoJSON, read in the app with jsonlite only: no sf needed there) ----
adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
adm2 <- adm2[, c("adm2_name", "adm1_name", "area_sqkm")]
names(adm2)[1:2] <- c("name", "governorate")
adm2 <- suppressWarnings(st_simplify(adm2, preserveTopology = TRUE, dTolerance = 0.004))
pos <- suppressWarnings(st_coordinates(st_point_on_surface(adm2)))
adm2$lon <- round(pos[, 1], 4); adm2$lat <- round(pos[, 2], 4); adm2$area_sqkm <- round(adm2$area_sqkm)
gj <- file.path(dd, "districts.geojson"); if (file.exists(gj)) file.remove(gj)
st_write(adm2, gj, driver = "GeoJSON", quiet = TRUE, layer_options = "COORDINATE_PRECISION=4")
dinfo <- as.data.table(st_drop_geometry(adm2))

# ---- monthly panel ----
m <- readRDS(file.path(panel_dir, "monthly_district_panel.rds"))
cf <- file.path(panel_dir, "conflict_district_month.rds")
if (file.exists(cf)) m <- merge(m, readRDS(cf)[, .(district, month_date, ucdp_events, ucdp_deaths)],
                                by = c("district", "month_date"), all.x = TRUE)
keep <- intersect(c("district", "month_date", "pm25", "pm25_anomaly", "pm25_clim_prewar", "pm25_unc",
                    "Daily NO2", "Fire PM2.5", "Fire count", "FRP", "Daily O3",
                    "Sentinel NO2", "Sentinel CO", "Sentinel SO2", "Sentinel HCHO", "ucdp_events", "ucdp_deaths"), names(m))
m <- m[, ..keep]
setnames(m, c("Daily NO2", "Fire PM2.5", "Fire count", "FRP", "Daily O3", "Sentinel NO2", "Sentinel CO", "Sentinel SO2", "Sentinel HCHO"),
            c("no2", "fire_pm25", "fire_count", "frp", "o3", "s5p_no2", "s5p_co", "s5p_so2", "s5p_hcho"), skip_absent = TRUE)
num <- setdiff(names(m), c("district", "month_date"))
m[, (num) := lapply(.SD, function(x) signif(as.numeric(x), 5)), .SDcols = num]
setorder(m, district, month_date)
saveRDS(m, file.path(dd, "monthly.rds"))

# ---- case studies ----
case_ids <- c("Ma'arat al-Nu'man incendiary attack" = "C1", "Darayya incendiary attack" = "C2",
  "Homs civilian evacuations" = "C3", "Siege of Yarmouk Camp" = "C4",
  "Informal oil production, al-Malikiyah" = "C5", "Informal oil production, Deir-ez-Zor" = "C6",
  "Baniyas power station and refinery operations" = "C7", "Homs refinery operations" = "C8",
  "Essential services disrupted, Ma'arat al-Nu'man" = "C9", "ISIS occupation of Raqqa" = "C10",
  "Sugar production, Homs" = "C11", "Shaykh Najjar Industrial City operations" = "C12")
desc <- c(
  C1 = "On 24\u201325 May 2019, government forces used incendiary weapons in Khan Shaykhun sub-district, setting fires across the area.",
  C2 = "On 16 November 2012, the Syrian army used incendiary weapons in Darayya, and fires spread through residential areas.",
  C3 = "A brief truce in February 2014 let about 1,400 civilians leave the besieged Old City of Homs.",
  C4 = "From July 2013 to January 2014, about 18,000 people in Yarmouk Camp, Damascus, were cut off from food, medical care and the outside world.",
  C5 = "Al-Malikiyah is home to the Rumeilan oil fields and the al-Sweidiya refinery. Production fell during the war but carried on, much of it informally.",
  C6 = "Makeshift refineries spread around Deir-ez-Zor from 2013. ISIS took the oil fields in 2014, and the US-led coalition bombed oil infrastructure in 2016\u20132017.",
  C7 = "The Baniyas refinery and power station kept running throughout the war, the power station at reduced capacity. In June 2019, an explosion hit the refinery.",
  C8 = "Rebels damaged the main pipeline to the Homs refinery in December 2011 and again in March 2012. After that, the refinery barely operated.",
  C9 = "By early 2012, electricity in Ma'arat al-Nu'man was unreliable. After the battle for the city in October 2012, it was reportedly out for a year and people relied on generators.",
  C10 = "Rebels took Raqqa in March 2013, and ISIS took it in January 2014, making it their capital until October 2017. Electricity and basic services were scarce.",
  C11 = "By 2013, the Hassia sugar factory was running at a quarter of its capacity. In 2019, it reportedly stopped altogether for lack of raw materials.",
  C12 = "Shaykh Najjar Industrial City, just outside Aleppo, was fought over from 2011 onwards and largely destroyed.")
s3a <- fread(file.path(tab_dir, "Table_S3a_long_processes_prewar_baseline.csv"), encoding = "UTF-8")
s3b <- fread(file.path(tab_dir, "Table_S3b_acute_events_daily.csv"), encoding = "UTF-8")
ev <- copy(events)
ev[, `:=`(id = case_ids[event_name], pathway = as.character(event_type))]
ev[, description := desc[id]]
ev <- merge(ev, dinfo[, .(district = name, lon, lat)], by = "district", all.x = TRUE)
ev <- merge(ev, s3a[, .(event_name = `Case study`, event_anom, rest_anom, war_anom,
                        pct_above = `Event-period months above pre-war (%)`, months = `Event months`)], by = "event_name", all.x = TRUE)
ev <- merge(ev, s3b[, .(event_name = `Case study`, before = mean_Before, during = mean_Event, after = mean_After,
                        fires_before = fires_Before, fires_event = fires_Event, frp_event = frp_Event)], by = "event_name", all.x = TRUE)
ev[, num := as.integer(sub("C", "", id))]; setorder(ev, num)
# UCDP events in the case-study district during the event period vs the rest of the war
if ("ucdp_events" %in% names(m)) {
  u <- rbindlist(lapply(seq_len(nrow(ev)), function(i) {
    x <- ev[i]; s <- floor_date(x$event_start, "month"); e <- floor_date(x$event_end, "month")
    d <- m[district == x$district & month_date >= war_start & month_date <= war_end]
    inn <- d$month_date >= s & d$month_date <= e
    data.table(id = x$id, ucdp_event_pm = mean(d$ucdp_events[inn]), ucdp_rest_pm = if (any(!inn)) mean(d$ucdp_events[!inn]) else NA_real_,
               ucdp_deaths_event = sum(d$ucdp_deaths[inn]))
  }))
  ev <- merge(ev, u, by = "id", all.x = TRUE); setorder(ev, num)
} else ev[, `:=`(ucdp_event_pm = NA_real_, ucdp_rest_pm = NA_real_, ucdp_deaths_event = NA_real_)]
saveRDS(ev[, .(id, name = event_name, pathway, type = analysis_type, district, start = event_start, end = event_end,
               analysis_start, analysis_end, metric = fifelse(is.na(acute_metric), "Monthly PM2.5 anomaly", acute_metric),
               description, lon, lat, event_anom, rest_anom, war_anom, pct_above, months, before, during, after,
               fires_before, fires_event, frp_event, ucdp_event_pm, ucdp_rest_pm, ucdp_deaths_event)], file.path(dd, "cases.rds"))

# ---- acute daily ----
ad <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
ad[, id := case_ids[event_name]]
saveRDS(ad[, .(id, date, period = as.character(period), metric, value, fire_pm25 = `Fire PM2.5`,
               no2 = `Daily NO2`, fire_count = `Fire count`, frp = FRP)], file.path(dd, "acute_daily.rds"))

# ---- conflict phases ----
ph <- m[!is.na(pm25_anomaly) & month_date >= war_start, .(pm25 = mean(pm25_anomaly)), by = .(district,
        phase = cut(month_date, as.Date(c("2000-01-01", "2011-03-01", "2014-01-01", "2017-01-01", "2020-01-01", "2025-01-01")),
                    labels = c("pre", "early", "frag", "recon", "post2020"), right = FALSE))]
ph <- dcast(ph, district ~ phase, value.var = "pm25")
# phase change = mean monthly anomaly within the phase (deseasonalised; see 05_maps.R)
saveRDS(ph[, .(district, early, frag, recon, post2020)],
        file.path(dd, "phases.rds"))

# ---- regression results ----
rf <- file.path(tab_dir, "Table_S4_conflict_regression.csv")
if (file.exists(rf)) saveRDS(fread(rf), file.path(dd, "regression.rds"))
message("Shiny data written to ", dd)

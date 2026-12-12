# ============================================================
# 12_acute_events_native_resolution.R — acute events with less spatial
# averaging (Table S5, Figure S10).
#
# Figure 4 uses district-wide, area-weighted daily means. Here each acute
# event is re-examined around the event location itself:
#   (a) daily 0.25-degree products (HSTCM NO2; GFED- and QFED-based fire PM2.5,
#       reported separately): the native grid cell containing the event
#       location vs the district mean;
#   (b) active-fire detections from NASA FIRMS (VIIRS 375 m and MODIS 1 km),
#       the same files as the district fire series, counted within 5, 10 and
#       25 km of the event location, by day;
#   (c) monthly ACAG PM2.5 (0.01 degree) averaged within 5, 10 and 25 km
#       buffers, as anomalies from each buffer's own pre-war calendar-month mean;
#   (d) optional: Sentinel-5P NO2, CO and absorbing aerosol index for the
#       May 2019 attack (the only acute event within the TROPOMI record),
#       via Google Earth Engine (set RUN_GEE=TRUE; needs rgee as in R/gee/).
#
# Inputs (paths can be set with environment variables):
#   SYRIA_DATA_ROOT  folder holding Monthly_PM_global/, GlobalNO2daily2007_2022/,
#                    Fire/GFED/, Fire/QFED/ (as in R/build/)       default: parent of SYRIA_DIR
#   SYRIA_FIRMS_DIR  FIRMS archive CSVs for Syria (see DATA_DOWNLOAD.md)
# Outputs:
#   <tab_dir>/Table_S5_acute_events_native_resolution.csv
#   <fig_dir>/Figure_S10_acute_events_native_resolution.png/.pdf
# ============================================================
if (!exists("war_start")) source("00_config.R")
suppressPackageStartupMessages({ library(sf); library(terra); library(exactextractr) })
sf_use_s2(FALSE)

data_root <- Sys.getenv("SYRIA_DATA_ROOT", unset = dirname(syria_dir))
firms_dir <- Sys.getenv("SYRIA_FIRMS_DIR", unset = file.path(syria_dir, "firms"))
adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
buffers_km <- c(5, 10, 25)

# Event locations: town centroids from the OCHA populated-places layer
# (syr_populatedplaces.shp). The May 2019 attack was in Khan Shaykhun
# sub-district of Al Ma'ra district (Table 1).
acute_loc <- data.table(
  event_name = c("Ma'arat al-Nu'man incendiary attack", "Darayya incendiary attack", "Homs civilian evacuations"),
  place      = c("Khan Shaykun", "Darayya", "Homs"),
  lon        = c(36.65051, 36.23969, 36.71973),
  lat        = c(35.44373, 33.45709, 34.73010))
acute_ev <- merge(events[analysis_type == "acute"], acute_loc, by = "event_name")
pts <- st_as_sf(acute_ev, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
pts_utm <- st_transform(pts, 32637)                                   # UTM 37N, metres
buf <- rbindlist(lapply(buffers_km, function(k) {
  b <- st_transform(st_buffer(pts_utm, k * 1000), 4326)
  data.table(event_id = b$event_id, buffer_km = k, geometry = st_geometry(b))
}))
buf <- st_as_sf(buf)

days_of <- function(ev) seq(ev$analysis_start, ev$analysis_end, by = "day")
layer_for_dates <- function(r, dates) {
  tt <- time(r)
  if (all(is.na(tt))) tt <- seq(as.Date(paste0(format(dates[1], "%Y"), "-01-01")), by = "day", length.out = nlyr(r))
  idx <- match(as.Date(tt), dates); keep <- which(!is.na(idx))
  list(r = r[[keep]], dates = as.Date(tt[keep]))
}

# ---------------- (a) daily 0.25-degree products: native cell vs district ----------------
daily_files <- list(
  "HSTCM NO2"            = function(y) file.path(data_root, "GlobalNO2daily2007_2022", paste0(y, ".nc")),
  "Fire PM2.5 (GFED)"    = function(y) file.path(data_root, "Fire", "GFED", paste0(y, "gfedfirepm25.nc")),
  "Fire PM2.5 (QFED)"    = function(y) file.path(data_root, "Fire", "QFED", paste0(y, "qfedfirepm25.nc")))
daily_native <- rbindlist(lapply(seq_len(nrow(acute_ev)), function(i) {
  ev <- acute_ev[i]; dd <- days_of(ev); yr <- unique(format(dd, "%Y"))
  rbindlist(lapply(names(daily_files), function(prod) {
    f <- daily_files[[prod]](yr[1])
    if (!file.exists(f)) { message("missing ", f); return(NULL) }
    x <- layer_for_dates(rast(f), dd)
    p1 <- vect(pts[i, ])
    cell <- as.numeric(terra::extract(x$r, p1, ID = FALSE)[1, ])
    # 3 x 3 neighbourhood of native cells around the event (approx. 75 x 75 km)
    nb <- terra::focal(x$r, w = 3, fun = "mean", na.rm = TRUE)
    cell3 <- as.numeric(terra::extract(nb, p1, ID = FALSE)[1, ])
    dist <- as.numeric(exact_extract(x$r, adm2[adm2$adm2_name == ev$district, ], "weighted_mean",
                                     weights = cellSize(x$r[[1]]), progress = FALSE)[1, ])
    data.table(event_id = ev$event_id, event_name = ev$event_name, district = ev$district, product = prod,
               date = x$dates, native_cell = cell, cells_3x3 = cell3, district_mean = dist)
  }))
}))

# ---------------- (b) FIRMS active-fire points within buffers ----------------
read_firms <- function() {
  # FIRMS archive downloads (fire_archive_SV-C2_*.csv, fire_archive_M-C61_*.csv) or the
  # yearly country files (viirs-snpp_2012_Syria.csv, modis_2012_Syria.csv)
  f <- list.files(firms_dir, pattern = "(^fire_(archive|nrt)_.*|(modis|viirs).*syria.*)\\.csv$",
                  full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  if (!length(f)) { message("No FIRMS files in ", firms_dir, " (optional, see DATA_DOWNLOAD.md)"); return(NULL) }
  x <- unique(rbindlist(lapply(f, function(ff) {
    d <- fread(ff, colClasses = list(character = c("acq_time", "confidence")))
    d[, sensor := fifelse(grepl("_SV|_J1V|_J2V|viirs", basename(ff), ignore.case = TRUE), "VIIRS 375 m", "MODIS 1 km")]
    d
  }), fill = TRUE), by = c("latitude", "longitude", "acq_date", "acq_time", "sensor"))
  x[, acq_date := as.Date(acq_date)]
  # all FIRMS source types are kept, as in the district fire series (09_firms_fire_series.R)
  x
}
firms <- read_firms()
firms_daily <- NULL
if (!is.null(firms)) {
  firms_daily <- rbindlist(lapply(seq_len(nrow(acute_ev)), function(i) {
    ev <- acute_ev[i]; dd <- days_of(ev)
    f <- firms[acq_date %in% dd]
    if (!nrow(f)) return(CJ(event_id = ev$event_id, date = dd, buffer_km = buffers_km,
                            sensor = c("VIIRS 375 m", "MODIS 1 km"))[, `:=`(detections = 0L, frp = 0)])
    fp <- st_as_sf(f, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
    rbindlist(lapply(buffers_km, function(k) {
      b <- buf[buf$event_id == ev$event_id & buf$buffer_km == k, ]
      inside <- as.data.table(st_drop_geometry(fp[lengths(st_intersects(fp, b)) > 0, ]))
      g <- CJ(date = dd, sensor = c("VIIRS 375 m", "MODIS 1 km"))
      s <- if (nrow(inside)) inside[, .(detections = .N, frp = sum(frp, na.rm = TRUE)), by = .(date = acq_date, sensor)] else
        data.table(date = as.Date(character()), sensor = character(), detections = integer(), frp = numeric())
      s <- merge(g, s, by = c("date", "sensor"), all.x = TRUE)
      s[is.na(detections), `:=`(detections = 0L, frp = 0)]
      s[, `:=`(event_id = ev$event_id, buffer_km = k)]
    }))
  }), fill = TRUE)
}

# ---------------- (c) monthly ACAG PM2.5 in buffers, vs own pre-war climatology ----------------
pm_dir <- file.path(data_root, "Monthly_PM_global")
pm_file <- function(d) file.path(pm_dir, sprintf("V5GL06.HybridPM25.Global.%s-%s.nc", format(d, "%Y%m"), format(d, "%Y%m")))
buffer_pm <- rbindlist(lapply(seq_len(nrow(acute_ev)), function(i) {
  ev <- acute_ev[i]; fm <- floor_date(ev$event_start, "month")
  months_ctx <- seq(fm %m-% months(3), fm %m+% months(3), by = "month")
  b <- buf[buf$event_id == ev$event_id, ]
  shapes <- rbind(st_sf(unit = paste0(b$buffer_km, " km"), geometry = st_geometry(b)),
                  st_sf(unit = "District", geometry = st_geometry(adm2[adm2$adm2_name == ev$district, ])))
  one <- function(d) { f <- pm_file(d); if (!file.exists(f)) return(rep(NA_real_, nrow(shapes)))
                       exact_extract(rast(f), shapes, "mean", progress = FALSE) }
  ctx <- rbindlist(lapply(months_ctx, function(d) data.table(month_date = d, unit = shapes$unit, pm25 = one(d))))
  # pre-war climatology for each calendar month in the context window (2000-02 .. 2011-02; there is no January 2000 file)
  clim <- rbindlist(lapply(unique(month(months_ctx)), function(mo) {
    yrs <- 2000:2011; dd <- as.Date(sprintf("%d-%02d-01", yrs, mo)); dd <- dd[dd >= prewar_start & dd <= prewar_end]
    v <- sapply(dd, one); v <- matrix(v, nrow = nrow(shapes))
    data.table(month = mo, unit = shapes$unit, pm25_clim = rowMeans(v, na.rm = TRUE), n_years = rowSums(!is.na(v)))
  }))
  ctx[, month := month(month_date)]
  ctx <- merge(ctx, clim, by = c("month", "unit"))
  ctx[, `:=`(anomaly = pm25 - pm25_clim, months_from_event = interval(fm, month_date) %/% months(1),
             event_id = ev$event_id, event_name = ev$event_name)]
  ctx
}))

# ---------------- (d) optional Sentinel-5P for the May 2019 attack (GEE) ----------------
s5p_daily <- NULL
if (toupper(Sys.getenv("RUN_GEE", "FALSE")) == "TRUE") {
  library(rgee); ee_Initialize(project = Sys.getenv("GEE_PROJECT"))
  ev <- acute_ev[event_name == "Ma'arat al-Nu'man incendiary attack"]
  b_ee <- sf_as_ee(buf[buf$event_id == ev$event_id, ]["buffer_km"])
  s5p <- list(
    "S5P NO2 (trop. column)" = list(id = "COPERNICUS/S5P/OFFL/L3_NO2",    band = "tropospheric_NO2_column_number_density", cloud = TRUE),
    "S5P CO (column)"        = list(id = "COPERNICUS/S5P/OFFL/L3_CO",     band = "CO_column_number_density",              cloud = FALSE),
    "S5P aerosol index"      = list(id = "COPERNICUS/S5P/OFFL/L3_AER_AI", band = "absorbing_aerosol_index",               cloud = FALSE))
  s5p_daily <- rbindlist(lapply(names(s5p), function(nm) {
    s <- s5p[[nm]]
    rbindlist(lapply(as.character(days_of(ev)), function(d) {
      ic <- ee$ImageCollection(s$id)$filterDate(d, as.character(as.Date(d) + 1))
      img <- ic$select(s$band)$mean()
      if (s$cloud) img <- img$updateMask(ic$select("cloud_fraction")$mean()$lt(0.3))
      v <- ee_extract(img, b_ee, fun = ee$Reducer$mean(), scale = 1113, sf = FALSE)
      data.table(product = nm, date = as.Date(d), buffer_km = v$buffer_km, value = v[[ncol(v)]])
    }))
  }))
  fwrite(s5p_daily, file.path(tab_dir, "Table_S5b_maarat_2019_sentinel5p_buffers.csv"))
}

# ---------------- outputs ----------------
period_of <- function(d, ev) fifelse(d < ev$event_start, "Before", fifelse(d > ev$event_end, "After", "Event"))
summ <- rbindlist(lapply(seq_len(nrow(acute_ev)), function(i) {
  ev <- acute_ev[i]
  a <- daily_native[event_id == ev$event_id][, period := period_of(date, ev)]
  a <- melt(a, id.vars = c("event_name", "product", "period"), measure.vars = c("native_cell", "cells_3x3", "district_mean"),
            variable.name = "unit")[, .(mean = mean(value, na.rm = TRUE)), by = .(event_name, product, unit, period)]
  if (!is.null(firms_daily)) {
    f <- firms_daily[event_id == ev$event_id][, period := period_of(date, ev)]
    f <- f[, .(mean = sum(detections)), by = .(product = paste0("FIRMS detections, ", sensor), unit = paste0(buffer_km, " km"), period)]
    f[, event_name := ev$event_name]; a <- rbind(a, f, use.names = TRUE)
  }
  a
}))
summ <- dcast(summ, event_name + product + unit ~ period, value.var = "mean")
fwrite(summ, file.path(tab_dir, "Table_S5_acute_events_native_resolution.csv"))
fwrite(buffer_pm, file.path(tab_dir, "Table_S5c_acute_events_buffer_pm25_monthly.csv"))

shade <- unique(acute_ev[, .(event_name, xmin = event_start - 0.5, xmax = event_end + 0.5)])
dn <- melt(daily_native, id.vars = c("event_name", "product", "date"),
           measure.vars = c("native_cell", "cells_3x3", "district_mean"), variable.name = "unit")
dn[, unit := factor(unit, levels = c("native_cell", "cells_3x3", "district_mean"),
                    labels = c("Native 0.25° cell at event", "3 × 3 cells around event", "District mean (Figure 4)"))]
dn <- dn[(event_name == "Homs civilian evacuations") == (product == "HSTCM NO2")]
pa <- ggplot(dn, aes(date, value, colour = unit, linetype = product)) +
  geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "grey85") +
  geom_line(linewidth = 0.5) + geom_point(size = 0.8) +
  scale_colour_manual(values = c("#D55E00", "#E69F00", "grey30")) +
  facet_wrap(~ factor(event_name, levels = names(case_ids)), scales = "free", ncol = 3, labeller = as_labeller(function(x) with_id(x))) +
  scale_x_date(date_labels = "%d %b") +
  labs(title = "A  Daily 0.25° products: event cell vs district mean", x = NULL,
       y = "Fire PM2.5 (µg/m³) or NO2 (10^15 molec/cm²)", colour = NULL, linetype = NULL) +
  theme_pub(8, show_legend = TRUE)
buffer_pm[, unit := factor(unit, levels = c("5 km", "10 km", "25 km", "District"))]
pc <- ggplot(buffer_pm, aes(months_from_event, anomaly, colour = unit)) +
  geom_hline(yintercept = 0, linetype = "dotted") + geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_line() + geom_point(size = 1) +
  scale_colour_manual(values = c("5 km" = "#D55E00", "10 km" = "#E69F00", "25 km" = "#56B4E9", "District" = "grey30")) +
  facet_wrap(~ factor(event_name, levels = names(case_ids)), ncol = 3, labeller = as_labeller(function(x) with_id(x))) + scale_x_continuous(breaks = -3:3) +
  labs(title = paste0(if (is.null(firms_daily)) "B" else "C", "  Monthly PM2.5 (0.01°) around the event vs district, anomaly from pre-war mean"),
       x = "Months from event month", y = "PM2.5 anomaly (µg/m³)", colour = NULL) +
  theme_pub(8, show_legend = TRUE)
plots <- list(pa)
if (!is.null(firms_daily)) {
  fb <- merge(firms_daily, acute_ev[, .(event_id, event_name)], by = "event_id")
  pb <- ggplot(fb[buffer_km == 10], aes(date, detections, fill = sensor)) +
    geom_rect(data = shade, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "grey85") +
    geom_col(position = "dodge", width = 0.8) + facet_wrap(~ factor(event_name, levels = names(case_ids)), scales = "free_x", ncol = 3, labeller = as_labeller(function(x) with_id(x))) +
    scale_fill_manual(values = c("VIIRS 375 m" = "#D55E00", "MODIS 1 km" = "#E69F00")) +
    scale_x_date(date_labels = "%d %b") +
    labs(title = "B  FIRMS active-fire detections within 10 km of the event location", x = NULL, y = "Detections per day", fill = NULL) +
    theme_pub(8, show_legend = TRUE)
  plots <- c(plots, list(pb))
}
plots <- c(plots, list(pc))
save_plot(wrap_plots(plots, ncol = 1), "Figure_S10_acute_events_native_resolution", width = 12, height = 3.6 * length(plots))
message("Native-resolution acute-event analysis written (FIRMS ", if (is.null(firms_daily)) "not found" else "included", ")")

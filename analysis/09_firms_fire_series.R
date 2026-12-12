# ============================================================
# 09_firms_fire_series.R — district-day active-fire detections and fire
# radiative power from the NASA FIRMS archive (standard processing):
#   MODIS Collection 6 and 6.1 (Terra and Aqua, 1 km)  modis_<year>_Syria.csv
#   VIIRS S-NPP 375 m (VNP14IMG, from 20 January 2012)  viirs-snpp_<year>_Syria.csv
# Yearly country files from https://firms.modaps.eosdis.nasa.gov/country/
# (see DATA_DOWNLOAD.md), placed in <SYRIA_DIR>/firms or SYRIA_FIRMS_DIR.
#
# Each row of a FIRMS file is one fire pixel detected at one overpass (day or
# night). Detections are assigned to districts by their coordinates
# (point-in-polygon against the OCHA admin-2 boundaries used everywhere else).
# A detection count is therefore the number of fire pixels over all overpasses
# of both instruments, and FRP is the sum of their fire radiative power (MW).
# All confidence classes and all FIRMS source types are kept, so persistent
# heat sources such as gas flares are included. A second pair of columns leaves
# out FIRMS type 2 (static land sources) for a robustness check.
#
# Output: <panel_dir>/firms_district_daily.rds   district x date x sensor
#         <tab_dir>/firms_detection_summary.csv  detections by sensor and year
# Run before 01_build_event_panels.R (run_case_studies.R does this).
# ============================================================
if (!exists("war_start")) source("00_config.R")
suppressPackageStartupMessages(library(sf))
sf_use_s2(FALSE)

firms_dir <- Sys.getenv("SYRIA_FIRMS_DIR", unset = file.path(syria_dir, "firms"))
files <- list.files(firms_dir, pattern = "^(modis|viirs-snpp)_[0-9]{4}_Syria\\.csv$", full.names = TRUE)
if (!length(files)) stop("No FIRMS files in ", firms_dir, " - see DATA_DOWNLOAD.md")
fx <- rbindlist(lapply(files, function(f) {
  d <- fread(f, colClasses = list(character = c("acq_time", "confidence")))
  d[, sensor := if (grepl("^viirs", basename(f))) "VIIRS 375 m" else "MODIS 1 km"]
  d[, .(latitude, longitude, date = as.Date(acq_date), acq_time, sensor, frp = as.numeric(frp),
        type = if ("type" %in% names(d)) as.integer(type) else NA_integer_)]
}), fill = TRUE)
fx <- fx[date <= war_end]
n_raw <- nrow(fx)

adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
pts <- st_as_sf(fx, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
hit <- suppressMessages(st_intersects(pts, adm2))
fx[, district := vapply(hit, function(h) if (length(h)) adm2$adm2_name[h[1]] else NA_character_, character(1))]

summ <- fx[, .(detections = .N, in_a_district = sum(!is.na(district)), static_source_type2 = sum(type == 2, na.rm = TRUE),
               frp_MW = round(sum(frp[!is.na(district)], na.rm = TRUE))), by = .(sensor, year = year(date))]
setorder(summ, sensor, year)
fwrite(summ, file.path(tab_dir, "firms_detection_summary.csv"))

# *_ns columns leave out FIRMS type 2 ("other static land source": gas flares and other persistent heat
# sources), used for a robustness check of the regression
fx[, static := !is.na(type) & type == 2]
firms_daily <- fx[!is.na(district), .(detections = .N, frp = sum(frp, na.rm = TRUE),
                                       detections_ns = sum(!static), frp_ns = sum(frp[!static], na.rm = TRUE)), by = .(district, date, sensor)]
setorder(firms_daily, district, date, sensor)
saveRDS(firms_daily, file.path(panel_dir, "firms_district_daily.rds"))
message("FIRMS: ", n_raw, " detections read, ", fx[!is.na(district), .N], " inside a district (",
        fx[!is.na(district) & sensor == "VIIRS 375 m", .N], " VIIRS 375 m, ", fx[!is.na(district) & sensor == "MODIS 1 km", .N], " MODIS)")

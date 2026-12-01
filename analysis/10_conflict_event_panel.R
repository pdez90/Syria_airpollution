# ============================================================
# 10_conflict_event_panel.R — district-month conflict-event panel
# (Reviewer 2: systematic comparison of conflict events with the
#  satellite-derived metrics across all 62 districts)
#
# Inputs (download instructions in DATA_DOWNLOAD.md):
#   <SYRIA_CONFLICT_DIR>/GEDEvent_v*.csv (or the .zip)   UCDP GED, 1989-2024
#   <SYRIA_CONFLICT_DIR>/acled_syria*.csv  (optional)    ACLED export, Syria, 2017-
# Output:
#   <panel_dir>/conflict_district_month.rds / .csv
#   <tab_dir>/conflict_event_coverage.csv   (events kept / dropped by precision)
#
# Events are assigned to districts by their coordinates (point-in-polygon
# against the OCHA admin-2 boundaries used everywhere else), not by the
# dataset's own admin labels, so the units match the pollution panels.
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")
suppressPackageStartupMessages(library(sf))

conflict_dir <- Sys.getenv("SYRIA_CONFLICT_DIR", unset = file.path(syria_dir, "conflict_data"))
adm2_shp     <- Sys.getenv("SYRIA_ADM2_SHP", unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp"))

adm2 <- st_make_valid(st_read(adm2_shp, quiet = TRUE))
adm2 <- adm2[, c("adm2_name", "adm2_pcode")]
names(adm2)[1] <- "district"
sf_use_s2(FALSE)   # planar point-in-polygon is fine at this scale and avoids s2 edge issues

assign_district <- function(dt, lon = "longitude", lat = "latitude") {
  pts <- st_as_sf(dt, coords = c(lon, lat), crs = 4326, remove = FALSE)
  j <- st_join(pts, adm2, join = st_within, left = TRUE)
  as.data.table(st_drop_geometry(j))
}
all_months <- seq(as.Date("2011-01-01"), war_end, by = "month")
grid <- CJ(district = adm2$district, month_date = all_months)

# ---------------- UCDP GED ----------------
read_ucdp <- function() {
  f <- list.files(conflict_dir, pattern = "^GEDEvent.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
  if (!length(f)) {
    z <- list.files(conflict_dir, pattern = "^ged.*\\.zip$", full.names = TRUE, ignore.case = TRUE)
    if (!length(z)) stop("No UCDP GED file in ", conflict_dir, " - see DATA_DOWNLOAD.md")
    utils::unzip(z[1], exdir = conflict_dir)
    f <- list.files(conflict_dir, pattern = "^GEDEvent.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
  }
  message("UCDP GED: ", basename(f[1]))
  g <- fread(f[1], encoding = "UTF-8")
  g <- g[country == "Syria" | country_id == 652]
  g[, `:=`(date_start = as.Date(substr(date_start, 1, 10)), date_end = as.Date(substr(date_end, 1, 10)))]
  g
}
ucdp <- read_ucdp()
n_ucdp_raw <- nrow(ucdp)
# Precision filters. where_prec: 1 exact place, 2 within ~25 km, 3 second-order
# admin unit (district); 4+ = governorate / country -> cannot be placed in a district.
# date_prec: 1 exact day ... 4 month known; 5 = longer than a month.
ucdp[, month_date := floor_date(date_start, "month")]
ucdp[, keep := where_prec <= 3 & date_prec <= 4 & floor_date(date_end, "month") == month_date]
ucdp <- assign_district(ucdp)
ucdp_cov <- data.table(source = "UCDP GED", n_raw = n_ucdp_raw,
                       n_kept = ucdp[keep == TRUE & !is.na(district), .N],
                       n_dropped_precision = ucdp[keep == FALSE, .N],
                       n_dropped_outside_polygons = ucdp[keep == TRUE & is.na(district), .N],
                       deaths_kept_share = ucdp[keep == TRUE & !is.na(district), sum(best)] / ucdp[, sum(best)])
u <- ucdp[keep == TRUE & !is.na(district) & month_date >= min(all_months) & month_date <= war_end]
u_m <- u[, .(ucdp_events    = .N,
             ucdp_deaths    = sum(best, na.rm = TRUE),
             ucdp_events_sb = sum(type_of_violence == 1),   # state-based
             ucdp_events_ns = sum(type_of_violence == 2),   # non-state
             ucdp_events_os = sum(type_of_violence == 3),   # one-sided (violence against civilians)
             ucdp_events_prec12 = sum(where_prec <= 2)),     # stricter location precision (robustness)
         by = .(district, month_date)]
panel <- merge(grid, u_m, by = c("district", "month_date"), all.x = TRUE)
ucdp_vars <- setdiff(names(u_m), c("district", "month_date"))
panel[, (ucdp_vars) := lapply(.SD, function(x) fifelse(is.na(x), 0, as.numeric(x))), .SDcols = ucdp_vars]

# ---------------- ACLED (optional; Syria coverage starts January 2017) ----------------
acled_files <- list.files(conflict_dir, pattern = "acled.*\\.csv$", full.names = TRUE, ignore.case = TRUE)
if (length(acled_files)) {
  message("ACLED: ", paste(basename(acled_files), collapse = ", "))
  a <- rbindlist(lapply(acled_files, fread, encoding = "UTF-8"), fill = TRUE)
  a <- unique(a, by = "event_id_cnty")
  a <- a[country == "Syria"]
  a[, event_date := as.Date(parse_date_time(event_date, orders = c("Ymd", "dmY", "d B Y"), quiet = TRUE))]
  n_acled_raw <- nrow(a)
  # geo_precision: 1 exact town, 2 near town / small region, 3 larger region.
  # time_precision: 1 day, 2 week, 3 month.
  a[, month_date := floor_date(event_date, "month")]
  a[, keep := geo_precision <= 2 & time_precision <= 3 & !is.na(month_date)]
  a <- assign_district(a)
  ucdp_cov <- rbind(ucdp_cov, data.table(
    source = "ACLED", n_raw = n_acled_raw, n_kept = a[keep == TRUE & !is.na(district), .N],
    n_dropped_precision = a[keep == FALSE, .N],
    n_dropped_outside_polygons = a[keep == TRUE & is.na(district), .N],
    deaths_kept_share = a[keep == TRUE & !is.na(district), sum(fatalities)] / a[, sum(fatalities)]))
  violent <- c("Battles", "Explosions/Remote violence", "Violence against civilians")
  a <- a[keep == TRUE & !is.na(district) & event_type %in% violent & month_date <= war_end]
  a_m <- a[, .(acled_events     = .N,
               acled_fatalities = sum(fatalities, na.rm = TRUE),
               acled_battles    = sum(event_type == "Battles"),
               acled_remote     = sum(event_type == "Explosions/Remote violence"),
               acled_airstrike  = sum(sub_event_type == "Air/drone strike"),
               acled_shelling   = sum(sub_event_type == "Shelling/artillery/missile attack"),
               acled_vac        = sum(event_type == "Violence against civilians")),
           by = .(district, month_date)]
  panel <- merge(panel, a_m, by = c("district", "month_date"), all.x = TRUE)
  acled_vars <- setdiff(names(a_m), c("district", "month_date"))
  acled_start <- floor_date(min(a$event_date, na.rm = TRUE), "month")
  # zero only inside ACLED's coverage; NA before it (not "no events")
  panel[month_date >= acled_start, (acled_vars) := lapply(.SD, function(x) fifelse(is.na(x), 0, as.numeric(x))),
        .SDcols = acled_vars]
} else {
  message("No ACLED export found in ", conflict_dir, " - continuing with UCDP only.")
}

setorder(panel, district, month_date)
saveRDS(panel, file.path(panel_dir, "conflict_district_month.rds"))
fwrite(panel, file.path(panel_dir, "conflict_district_month.csv"))
fwrite(ucdp_cov, file.path(tab_dir, "conflict_event_coverage.csv"))
message("Conflict panel: ", nrow(panel), " district-months; UCDP events kept ",
        ucdp_cov$n_kept[1], " of ", ucdp_cov$n_raw[1])

# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA PM2.5 + PM2.5 UNCERTAINTY + NO2 EXTRACTION
# Province + District + Subdistrict
# Outputs: <DATA_ROOT>/Syria
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(terra)
  library(ncdf4)
  library(exactextractr)
})

# ---------------------------
# PATHS
# ---------------------------
out_dir <- file.path(DATA_ROOT, "/Syria")
shp_dir <- file.path(DATA_ROOT, "/Syria/Syria_shp.shp")

pm_dir     <- file.path(DATA_ROOT, "/Monthly_PM_global")
pm_unc_dir <- file.path(DATA_ROOT, "/Monthly_uncertainty")
no2_dir    <- file.path(DATA_ROOT, "/DHS_India/NO2")

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

scratch_dir <- file.path(out_dir, "_terra_tmp")
dir.create(scratch_dir, showWarnings = FALSE, recursive = TRUE)
terraOptions(tempdir = scratch_dir, memfrac = 0.7, progress = 0)

# ---------------------------
# ADMIN CONFIG
# ---------------------------
admin_specs <- list(
  province = list(
    shp = file.path(shp_dir, "syr_admin1.shp"),
    code_col = "adm1_pcode",
    name_col = "adm1_name"
  ),
  district = list(
    shp = file.path(shp_dir, "syr_admin2.shp"),
    code_col = "adm2_pcode",
    name_col = "adm2_name"
  ),
  subdistrict = list(
    shp = file.path(shp_dir, "syr_admin3.shp"),
    code_col = "adm3_pcode",
    name_col = "adm3_name"
  )
)

# ---------------------------
# HELPERS
# ---------------------------
parse_yearmon <- function(fname) {
  m <- regmatches(fname, regexec("([0-9]{6})-([0-9]{6})", fname))[[1]]
  if (length(m) < 3) stop("Could not parse YYYYMM-YYYYMM from: ", fname)

  yyyymm <- m[2]

  list(
    year = as.integer(substr(yyyymm, 1, 4)),
    month = as.integer(substr(yyyymm, 5, 6)),
    yyyymm = yyyymm
  )
}

pick_varname <- function(nc_path, preferred = NULL) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  existing <- names(nc$var)

  if (!is.null(preferred)) {
    hit <- preferred[preferred %in% existing]
    if (length(hit) > 0) return(hit[1])
  }

  non_coord <- setdiff(
    existing,
    c("lon", "longitude", "lat", "latitude", "time", "crs")
  )

  if (length(non_coord) == 0) {
    stop("No usable variable found in: ", basename(nc_path))
  }

  non_coord[1]
}

pick_pm_varname <- function(nc_path) {
  pick_varname(
    nc_path,
    preferred = c("GWRPM25", "PM25", "PM2P5", "HybridPM25", "PM25_GWR", "pm25")
  )
}

pick_pm_unc_varname <- function(nc_path) {
  pick_varname(
    nc_path,
    preferred = c(
      "GWRPM25E",
      "PM25E",
      "PM2P5E",
      "HybridPM25E",
      "PM25_uncertainty",
      "pm25_uncertainty",
      "sigma",
      "Sigma"
    )
  )
}

prep_polys <- function(spec, admin_level) {
  x <- st_read(spec$shp, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(4326)

  x$admin_level <- admin_level
  x$zone_code <- as.character(x[[spec$code_col]])
  x$zone_name <- as.character(x[[spec$name_col]])

  x$zone_uid <- paste0(
    toupper(substr(admin_level, 1, 3)),
    "_",
    ifelse(
      is.na(x$zone_code) | x$zone_code == "",
      sprintf("%04d", seq_len(nrow(x))),
      x$zone_code
    )
  )

  x$zone_id <- ifelse(
    is.na(x$zone_name) | x$zone_name == "",
    x$zone_code,
    x$zone_name
  )

  x <- x[order(x$zone_uid), ]
  x
}

diag_overlap_counts <- function(r, polys_sf) {
  cnt <- exactextractr::exact_extract(
    r,
    polys_sf,
    function(values, coverage_fraction) sum(!is.na(values))
  )

  as.integer(cnt)
}

read_raster_best_orientation <- function(nc_path, polys_sf, varname = NULL,
                                         var_picker = pick_varname,
                                         zero_frac_trigger = 0.30) {
  if (is.null(varname)) varname <- var_picker(nc_path)

  r0 <- terra::rast(nc_path, subds = varname)

  if (is.na(terra::crs(r0))) {
    terra::crs(r0) <- "EPSG:4326"
  }

  cnt0 <- diag_overlap_counts(r0, polys_sf)
  z0 <- mean(cnt0 == 0)

  if (z0 >= zero_frac_trigger) {
    r1 <- terra::flip(r0, direction = "vertical")
    cnt1 <- diag_overlap_counts(r1, polys_sf)
    z1 <- mean(cnt1 == 0)

    if (z1 < z0 || (z1 == z0 && sum(cnt1) > sum(cnt0))) {
      return(r1)
    }
  }

  r0
}

read_pm_best_orientation <- function(nc_path, polys_sf, varname = NULL) {
  read_raster_best_orientation(
    nc_path = nc_path,
    polys_sf = polys_sf,
    varname = varname,
    var_picker = pick_pm_varname
  )
}

read_pm_unc_best_orientation <- function(nc_path, polys_sf, varname = NULL) {
  read_raster_best_orientation(
    nc_path = nc_path,
    polys_sf = polys_sf,
    varname = varname,
    var_picker = pick_pm_unc_varname
  )
}

# ---------------------------
# PM2.5 + UNCERTAINTY MONTHLY
# ---------------------------
extract_pm_monthly <- function(polys_sf) {

  pm_files <- list.files(pm_dir, pattern = "\\.nc$", full.names = TRUE)
  pm_files <- pm_files[grepl("HybridPM25\\.Global\\.", basename(pm_files))]

  unc_files <- list.files(pm_unc_dir, pattern = "\\.nc$", full.names = TRUE)
  unc_files <- unc_files[grepl("HybridPM25E\\.Global\\.", basename(unc_files))]

  if (length(pm_files) == 0) {
    stop("No PM NetCDFs found in: ", pm_dir)
  }

  if (length(unc_files) == 0) {
    stop("No PM uncertainty NetCDFs found in: ", pm_unc_dir)
  }

  pm_key <- sapply(basename(pm_files), function(x) parse_yearmon(x)$yyyymm)
  unc_key <- sapply(basename(unc_files), function(x) parse_yearmon(x)$yyyymm)

  common_key <- intersect(pm_key, unc_key)

  if (length(common_key) == 0) {
    stop("No overlapping months between PM and PM uncertainty files.")
  }

  pm_files <- pm_files[match(common_key, pm_key)]
  unc_files <- unc_files[match(common_key, unc_key)]

  ord <- order(common_key)
  common_key <- common_key[ord]
  pm_files <- pm_files[ord]
  unc_files <- unc_files[ord]

  message("Matched PM and uncertainty months: ", length(common_key))
  message("First month: ", min(common_key), " | Last month: ", max(common_key))

  out <- vector("list", length(common_key))

  for (i in seq_along(common_key)) {
    f_pm <- pm_files[i]
    f_unc <- unc_files[i]

    meta <- parse_yearmon(basename(f_pm))

    message("PM2.5 monthly: ", basename(f_pm))
    message("PM2.5 uncertainty monthly: ", basename(f_unc))

    r_pm <- read_pm_best_orientation(f_pm, polys_sf)
    r_unc <- read_pm_unc_best_orientation(f_unc, polys_sf)

    pm_vals <- exact_extract(r_pm, polys_sf, "mean")
    unc_vals <- exact_extract(r_unc, polys_sf, "mean")

    pm_vals <- as.numeric(pm_vals)
    unc_vals <- as.numeric(unc_vals)

    pm_vals[is.nan(pm_vals)] <- NA_real_
    unc_vals[is.nan(unc_vals)] <- NA_real_

    out[[i]] <- data.table(
      admin_level = polys_sf$admin_level,
      zone_uid = polys_sf$zone_uid,
      zone_id = polys_sf$zone_id,
      zone_code = polys_sf$zone_code,
      zone_name = polys_sf$zone_name,
      year = meta$year,
      month = meta$month,
      yyyymm = meta$yyyymm,
      pm25 = pm_vals,
      pm25_uncertainty = unc_vals
    )

    rm(r_pm, r_unc, pm_vals, unc_vals)
    gc()
  }

  rbindlist(out, use.names = TRUE, fill = TRUE)
}

# ---------------------------
# NO2 ANNUAL
# ---------------------------
extract_no2_annual <- function(polys_sf) {
  no2_files <- list.files(no2_dir, pattern = "_final_1km\\.tif$", full.names = TRUE)

  if (length(no2_files) == 0) {
    warning("No NO2 GeoTIFFs matched in: ", no2_dir)
    return(data.table())
  }

  no2_year <- as.integer(sub(".*?(20[0-9]{2}).*", "\\1", basename(no2_files)))
  ok <- !is.na(no2_year)

  no2_files <- no2_files[ok]
  no2_year <- no2_year[ok]

  o <- order(no2_year)
  no2_files <- no2_files[o]
  no2_year <- no2_year[o]

  out <- vector("list", length(no2_files))

  for (i in seq_along(no2_files)) {
    f <- no2_files[i]
    yy <- no2_year[i]

    message("NO2 annual: ", basename(f))

    r_no2 <- terra::rast(f)

    vals <- exact_extract(r_no2, polys_sf, "mean")
    vals <- as.numeric(vals)
    vals[is.nan(vals)] <- NA_real_

    out[[i]] <- data.table(
      admin_level = polys_sf$admin_level,
      zone_uid = polys_sf$zone_uid,
      zone_id = polys_sf$zone_id,
      zone_code = polys_sf$zone_code,
      zone_name = polys_sf$zone_name,
      year = yy,
      no2 = vals
    )

    rm(r_no2, vals)
    gc()
  }

  rbindlist(out, use.names = TRUE, fill = TRUE)
}

# ---------------------------
# WIDE TABLES
# ---------------------------
make_wide_tables <- function(pm_monthly_long, no2_long) {

  pm_annual <- pm_monthly_long[
    ,
    .(
      pm25_annual = if (all(is.na(pm25))) NA_real_ else mean(pm25, na.rm = TRUE),
      pm25_uncertainty_annual = if (all(is.na(pm25_uncertainty))) NA_real_ else mean(pm25_uncertainty, na.rm = TRUE)
    ),
    by = .(admin_level, zone_uid, zone_id, zone_code, zone_name, year)
  ]

  pm_monthly_wide <- dcast(
    pm_monthly_long,
    admin_level + zone_uid + zone_id + zone_code + zone_name ~ yyyymm,
    value.var = c("pm25", "pm25_uncertainty")
  )

  pm_monthly_cols <- names(pm_monthly_wide)

  setnames(
    pm_monthly_wide,
    pm_monthly_cols,
    gsub("^pm25_", "PM25_", pm_monthly_cols)
  )

  setnames(
    pm_monthly_wide,
    names(pm_monthly_wide),
    gsub("^pm25_uncertainty_", "PM25_uncertainty_", names(pm_monthly_wide))
  )

  pm_annual_wide <- dcast(
    pm_annual,
    admin_level + zone_uid + zone_id + zone_code + zone_name ~ year,
    value.var = c("pm25_annual", "pm25_uncertainty_annual")
  )

  pm_annual_cols <- names(pm_annual_wide)

  setnames(
    pm_annual_wide,
    pm_annual_cols,
    gsub("^pm25_annual_", "PM25_annual_", pm_annual_cols)
  )

  setnames(
    pm_annual_wide,
    names(pm_annual_wide),
    gsub("^pm25_uncertainty_annual_", "PM25_uncertainty_annual_", names(pm_annual_wide))
  )

  if (nrow(no2_long) > 0) {
    no2_wide <- dcast(
      no2_long,
      admin_level + zone_uid + zone_id + zone_code + zone_name ~ year,
      value.var = "no2"
    )

    no2_cols <- setdiff(
      names(no2_wide),
      c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name")
    )

    setnames(no2_wide, no2_cols, paste0("NO2_annual_", no2_cols))
  } else {
    no2_wide <- data.table()
  }

  list(
    pm_annual = pm_annual,
    pm_monthly_wide = pm_monthly_wide,
    pm_annual_wide = pm_annual_wide,
    no2_wide = no2_wide
  )
}

# ---------------------------
# RUN ALL ADMIN LEVELS
# ---------------------------
pm_all <- list()
no2_all <- list()

for (adm in names(admin_specs)) {
  message("\n==============================")
  message("Processing: ", adm)
  message("==============================")

  polys <- prep_polys(admin_specs[[adm]], adm)

  pm_dt <- extract_pm_monthly(polys)
  no2_dt <- extract_no2_annual(polys)

  pm_all[[adm]] <- pm_dt
  no2_all[[adm]] <- no2_dt

  wide <- make_wide_tables(pm_dt, no2_dt)

  fwrite(pm_dt, file.path(out_dir, paste0("syria_", adm, "_pm25_monthly_long.csv")))
  fwrite(wide$pm_annual, file.path(out_dir, paste0("syria_", adm, "_pm25_annual_long.csv")))
  fwrite(wide$pm_monthly_wide, file.path(out_dir, paste0("syria_", adm, "_pm25_monthly_wide.csv")))
  fwrite(wide$pm_annual_wide, file.path(out_dir, paste0("syria_", adm, "_pm25_annual_wide.csv")))

  if (nrow(no2_dt) > 0) {
    fwrite(no2_dt, file.path(out_dir, paste0("syria_", adm, "_no2_annual_long.csv")))
    fwrite(wide$no2_wide, file.path(out_dir, paste0("syria_", adm, "_no2_annual_wide.csv")))
  }

  save(
    pm_dt,
    no2_dt,
    wide,
    file = file.path(out_dir, paste0("syria_", adm, "_pm25_uncertainty_no2_objects.RData"))
  )
}

pm_monthly_all <- rbindlist(pm_all, use.names = TRUE, fill = TRUE)
no2_annual_all <- rbindlist(no2_all, use.names = TRUE, fill = TRUE)

pm_annual_all <- pm_monthly_all[
  ,
  .(
    pm25_annual = if (all(is.na(pm25))) NA_real_ else mean(pm25, na.rm = TRUE),
    pm25_uncertainty_annual = if (all(is.na(pm25_uncertainty))) NA_real_ else mean(pm25_uncertainty, na.rm = TRUE)
  ),
  by = .(admin_level, zone_uid, zone_id, zone_code, zone_name, year)
]

fwrite(pm_monthly_all, file.path(out_dir, "syria_all_admin_pm25_monthly_long.csv"))
fwrite(pm_annual_all, file.path(out_dir, "syria_all_admin_pm25_annual_long.csv"))
fwrite(no2_annual_all, file.path(out_dir, "syria_all_admin_no2_annual_long.csv"))

save(
  pm_monthly_all,
  pm_annual_all,
  no2_annual_all,
  file = file.path(out_dir, "syria_all_admin_pm25_uncertainty_no2_long_objects.RData")
)

message("Done. Tables saved to: ", out_dir)

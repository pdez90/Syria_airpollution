# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA OZONE NETCDF -> ADMIN DAILY / MONTHLY / SUMMER / ANNUAL
# Province + District + Subdistrict
#
# Corrected orientation after diagnostic maps:
#   - ncdf4 explicit lat/lon read
#   - no transpose
#   - no flip
#   - no unit conversion
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(terra)
  library(raster)
  library(ncdf4)
  library(exactextractr)
  library(lubridate)
  library(ggplot2)
})

out_dir <- file.path(DATA_ROOT, "/Syria")
ozone_dir <- file.path(DATA_ROOT, "/SchoolDistricts/ozone")

admin_levels <- c("province", "district", "subdistrict")
years_to_run <- 2013:2022

selected_ozone_orientation <- "none"

out_daily_csv   <- file.path(out_dir, "syria_all_admin_ozone_daily_2013_2022.csv")
out_monthly_csv <- file.path(out_dir, "syria_all_admin_ozone_monthly_2013_2022.csv")
out_summer_csv  <- file.path(out_dir, "syria_all_admin_ozone_summer_yearly_2013_2022.csv")
out_annual_csv  <- file.path(out_dir, "syria_all_admin_ozone_annual_2013_2022.csv")
out_bad_csv     <- file.path(out_dir, "syria_ozone_bad_files.csv")
out_diag_csv    <- file.path(out_dir, "syria_ozone_diagnostics.csv")
out_orient_csv  <- file.path(out_dir, "syria_ozone_orientation_diagnostics.csv")

for (ff in c(
  out_daily_csv,
  out_monthly_csv,
  out_summer_csv,
  out_annual_csv,
  out_bad_csv,
  out_diag_csv,
  out_orient_csv
)) {
  if (file.exists(ff)) file.remove(ff)
}

scratch_dir <- file.path(out_dir, "_terra_tmp_ozone_syria")
dir.create(scratch_dir, recursive = TRUE, showWarnings = FALSE)
terraOptions(tempdir = scratch_dir, memfrac = 0.7, progress = 0)

# ---------------------------
# Helpers
# ---------------------------

parse_ozone_date <- function(path) {
  x <- basename(path)
  d <- sub(".*ozone-([0-9]{8})\\.nc$", "\\1", x)
  suppressWarnings(as.Date(d, format = "%Y%m%d"))
}

safe_mean <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  mean(x)
}

safe_max <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  max(x)
}

safe_quantile <- function(x, p) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  as.numeric(quantile(x, probs = p, na.rm = TRUE, names = FALSE))
}

pick_ozone_varname <- function(nc_path) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  candidates <- c(
    "ozone", "O3", "o3", "MDA8", "mda8",
    "MDA8_O3", "surface_ozone", "OZONE"
  )

  existing <- names(nc$var)
  hit <- candidates[candidates %in% existing]

  if (length(hit) > 0) return(hit[1])

  non_coord <- setdiff(
    existing,
    c("lon", "longitude", "lat", "latitude", "time", "crs", "x", "y")
  )

  if (length(non_coord) == 0) {
    stop("No usable ozone variable found in: ", basename(nc_path))
  }

  non_coord[1]
}

get_lat_lon_names <- function(nc) {
  all_names <- unique(c(names(nc$dim), names(nc$var)))

  lat_name <- intersect(c("latitude", "lat", "LAT", "Latitude"), all_names)[1]
  lon_name <- intersect(c("longitude", "lon", "LON", "Longitude"), all_names)[1]

  if (is.na(lat_name) || is.na(lon_name)) {
    stop("Could not find latitude/longitude dimensions or variables.")
  }

  list(lat_name = lat_name, lon_name = lon_name)
}

read_ozone_array <- function(nc_path, varname) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  nm <- get_lat_lon_names(nc)

  lat <- ncdf4::ncvar_get(nc, nm$lat_name)
  lon <- ncdf4::ncvar_get(nc, nm$lon_name)
  vals <- ncdf4::ncvar_get(nc, varname)

  if (length(dim(vals)) != 2) {
    stop("Expected 2D ozone array, got dim: ", paste(dim(vals), collapse = " x "))
  }

  var_dim_names <- sapply(nc$var[[varname]]$dim, function(x) x$name)

  list(
    vals = vals,
    lat = lat,
    lon = lon,
    var_dim_names = var_dim_names
  )
}

reorder_ozone_to_lat_lon <- function(vals, var_dim_names, lat, lon) {
  dnames <- tolower(var_dim_names)

  lat_i <- which(dnames %in% c("lat", "latitude"))
  lon_i <- which(dnames %in% c("lon", "longitude"))

  if (length(lat_i) != 1 || length(lon_i) != 1) {
    # Fall back to original ozone assumption
    if (!all(dim(vals) == c(length(lat), length(lon)))) {
      stop(
        "Could not identify dimension order. Ozone dim = ",
        paste(dim(vals), collapse = " x "),
        "; lat = ", length(lat),
        "; lon = ", length(lon)
      )
    }
    return(vals)
  }

  vals2 <- aperm(vals, c(lat_i, lon_i))

  if (!all(dim(vals2) == c(length(lat), length(lon)))) {
    stop(
      "Unexpected reordered dimensions. Ozone dim = ",
      paste(dim(vals2), collapse = " x "),
      "; lat = ", length(lat),
      "; lon = ", length(lon)
    )
  }

  vals2
}

make_ozone_raster <- function(vals, lat, lon, orientation = "none") {
  r <- terra::rast(
    vals,
    extent = terra::ext(
      min(lon, na.rm = TRUE),
      max(lon, na.rm = TRUE),
      min(lat, na.rm = TRUE),
      max(lat, na.rm = TRUE)
    ),
    crs = "EPSG:4326"
  )

  if (orientation == "flip_vertical") {
    r <- terra::flip(r, direction = "vertical")
  }

  if (orientation == "flip_horizontal") {
    r <- terra::flip(r, direction = "horizontal")
  }

  if (orientation == "flip_both") {
    r <- terra::flip(r, direction = "vertical")
    r <- terra::flip(r, direction = "horizontal")
  }

  names(r) <- "ozone"
  r
}

read_ozone_raster_explicit <- function(nc_path, varname, orientation = "none") {
  arr <- read_ozone_array(nc_path, varname)
  vals <- reorder_ozone_to_lat_lon(arr$vals, arr$var_dim_names, arr$lat, arr$lon)

  make_ozone_raster(
    vals = vals,
    lat = arr$lat,
    lon = arr$lon,
    orientation = orientation
  )
}

# ---------------------------
# Load Syria admin shapefiles
# ---------------------------

all_shps <- list.files(out_dir, pattern = "\\.shp$", recursive = TRUE, full.names = TRUE)

admin_specs <- list(
  province = list(
    shp = all_shps[grepl("syr_admin1\\.shp$", all_shps)][1],
    code_col = "adm1_pcode",
    name_col = "adm1_name"
  ),
  district = list(
    shp = all_shps[grepl("syr_admin2\\.shp$", all_shps)][1],
    code_col = "adm2_pcode",
    name_col = "adm2_name"
  ),
  subdistrict = list(
    shp = all_shps[grepl("syr_admin3\\.shp$", all_shps)][1],
    code_col = "adm3_pcode",
    name_col = "adm3_name"
  )
)

read_admin_sf <- function(adm) {
  spec <- admin_specs[[adm]]

  if (is.na(spec$shp) || !file.exists(spec$shp)) {
    stop("Missing shapefile for ", adm)
  }

  shp <- st_read(spec$shp, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(4326)

  shp$admin_level <- adm
  shp$zone_code <- as.character(shp[[spec$code_col]])
  shp$zone_name <- as.character(shp[[spec$name_col]])
  shp$zone_uid <- paste(adm, shp$zone_code, sep = "_")
  shp$zone_id <- shp$zone_name

  shp[, c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name")]
}

admin_sf_list <- lapply(admin_levels, read_admin_sf)
names(admin_sf_list) <- admin_levels

syria_union <- st_union(admin_sf_list$province)

# ---------------------------
# File index
# ---------------------------

ozone_files <- list.files(
  ozone_dir,
  pattern = "^ozone-[0-9]{8}\\.nc$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(ozone_files) == 0) {
  stop("No ozone files found in: ", ozone_dir)
}

file_index <- data.table(
  file = ozone_files,
  date = parse_ozone_date(ozone_files)
)

file_index[, year := lubridate::year(date)]
file_index <- file_index[!is.na(date) & year %in% years_to_run][order(date)]
file_index <- file_index[!duplicated(date)]

if (nrow(file_index) == 0) {
  stop("No ozone files matched years_to_run.")
}

ozone_var <- pick_ozone_varname(file_index$file[1])

message("Using ozone variable: ", ozone_var)
message("Selected ozone orientation: ", selected_ozone_orientation)
message("Units retained from NetCDF; no conversion applied.")

# ---------------------------
# Ozone orientation diagnostics
# ---------------------------

message("Running ozone orientation diagnostics...")

test_file <- file_index$file[1]
test_date <- file_index$date[1]

oz_arr <- read_ozone_array(test_file, ozone_var)
oz_vals <- reorder_ozone_to_lat_lon(
  oz_arr$vals,
  oz_arr$var_dim_names,
  oz_arr$lat,
  oz_arr$lon
)

orientations <- c("none", "flip_vertical", "flip_horizontal", "flip_both")

ozone_orientation_diag <- rbindlist(lapply(orientations, function(oo) {
  r_test <- make_ozone_raster(
    vals = oz_vals,
    lat = oz_arr$lat,
    lon = oz_arr$lon,
    orientation = oo
  )

  province_vals <- exactextractr::exact_extract(
    raster::raster(r_test),
    admin_sf_list$province,
    "mean"
  )

  syria_val <- exactextractr::exact_extract(
    raster::raster(r_test),
    syria_union,
    "mean"
  )

  data.table(
    test_file = basename(test_file),
    test_date = test_date,
    orientation = oo,
    syria_mean_ozone = as.numeric(syria_val),
    province = admin_sf_list$province$zone_name,
    ozone = as.numeric(province_vals)
  )
}))

fwrite(ozone_orientation_diag, out_orient_csv)

print(
  ozone_orientation_diag[
    grepl("Damascus|Dimashq|Homs", province, ignore.case = TRUE)
  ][order(orientation, province)]
)

diag_plot_dir <- file.path(out_dir, "ozone_orientation_diagnostic_maps")
dir.create(diag_plot_dir, recursive = TRUE, showWarnings = FALSE)

for (oo in orientations) {
  r_test <- make_ozone_raster(
    vals = oz_vals,
    lat = oz_arr$lat,
    lon = oz_arr$lon,
    orientation = oo
  )

  png(
    file.path(diag_plot_dir, paste0("ozone_orientation_", oo, ".png")),
    width = 1800,
    height = 1200,
    res = 180
  )

  plot(r_test, main = paste("Ozone orientation:", oo))
  plot(st_geometry(admin_sf_list$province), add = TRUE, border = "black", lwd = 1.2)

  dev.off()
}

message("Check ozone diagnostic maps here: ", diag_plot_dir)

# ---------------------------
# Extract daily ozone
# ---------------------------

bad_files <- list()
diag_list <- list()
first_write <- TRUE

for (i in seq_len(nrow(file_index))) {
  f <- file_index$file[i]
  d <- file_index$date[i]

  message("Ozone ", i, "/", nrow(file_index), ": ", basename(f), " | ", d)

  r <- tryCatch(
    read_ozone_raster_explicit(
      nc_path = f,
      varname = ozone_var,
      orientation = selected_ozone_orientation
    ),
    error = function(e) {
      bad_files[[length(bad_files) + 1]] <<- data.table(
        file = f,
        date = d,
        reason = paste("raster failed:", conditionMessage(e))
      )
      NULL
    }
  )

  if (is.null(r)) next

  day_out <- list()

  for (adm in admin_levels) {
    shp <- admin_sf_list[[adm]]

    vals <- tryCatch(
      exactextractr::exact_extract(raster::raster(r), shp, "mean"),
      error = function(e) {
        bad_files[[length(bad_files) + 1]] <<- data.table(
          file = f,
          date = d,
          admin_level = adm,
          reason = paste("extraction failed:", conditionMessage(e))
        )
        NULL
      }
    )

    if (is.null(vals)) next

    day_out[[adm]] <- data.table(
      admin_level = adm,
      zone_uid = as.character(shp$zone_uid),
      zone_id = as.character(shp$zone_id),
      zone_code = as.character(shp$zone_code),
      zone_name = as.character(shp$zone_name),
      date = as.Date(d),
      ozone = as.numeric(vals),
      ozone_orientation = selected_ozone_orientation
    )
  }

  out_i <- rbindlist(day_out, use.names = TRUE, fill = TRUE)
  out_i[!is.finite(ozone), ozone := NA_real_]

  fwrite(out_i, out_daily_csv, append = !first_write, col.names = first_write)
  first_write <- FALSE

  diag_list[[length(diag_list) + 1]] <- out_i[
    ,
    .(
      n_zones = .N,
      n_nonmissing = sum(!is.na(ozone)),
      pct_nonmissing = mean(!is.na(ozone)),
      mean_ozone = safe_mean(ozone),
      p95_ozone = safe_quantile(ozone, 0.95),
      max_ozone = safe_max(ozone)
    ),
    by = .(admin_level)
  ][, `:=`(
    file = basename(f),
    date = as.Date(d),
    ozone_orientation = selected_ozone_orientation
  )]

  rm(r, out_i, day_out)
  gc()
}

# ---------------------------
# Save diagnostics
# ---------------------------

diag_dt <- rbindlist(diag_list, use.names = TRUE, fill = TRUE)
fwrite(diag_dt, out_diag_csv)

if (length(bad_files) > 0) {
  fwrite(rbindlist(bad_files, use.names = TRUE, fill = TRUE), out_bad_csv)
} else {
  fwrite(
    data.table(
      file = character(),
      date = as.Date(character()),
      reason = character()
    ),
    out_bad_csv
  )
}

# ---------------------------
# Aggregate ozone
# ---------------------------

ozone_daily_all <- fread(out_daily_csv)

ozone_daily_all[, date := as.Date(date)]

ozone_daily_all[, year := lubridate::year(date)]
ozone_daily_all[, month_num := lubridate::month(date)]
ozone_daily_all[, month_date := lubridate::floor_date(date, "month")]
ozone_daily_all[, is_summer := month_num %in% c(6, 7, 8)]

ozone_monthly_all <- ozone_daily_all[
  ,
  .(
    ozone_monthly_mean = safe_mean(ozone),
    ozone_monthly_median = median(ozone, na.rm = TRUE),
    ozone_monthly_p95 = safe_quantile(ozone, 0.95),
    ozone_monthly_max = safe_max(ozone),
    n_days_ozone_monthly = sum(!is.na(ozone))
  ),
  by = .(
    admin_level,
    zone_uid,
    zone_id,
    zone_code,
    zone_name,
    year,
    month_num,
    month_date,
    ozone_orientation
  )
]

ozone_summer_all <- ozone_daily_all[
  is_summer == TRUE,
  .(
    ozone_summer_mean = safe_mean(ozone),
    ozone_summer_median = median(ozone, na.rm = TRUE),
    ozone_summer_p95 = safe_quantile(ozone, 0.95),
    ozone_summer_max = safe_max(ozone),
    n_days_ozone_summer = sum(!is.na(ozone))
  ),
  by = .(
    admin_level,
    zone_uid,
    zone_id,
    zone_code,
    zone_name,
    year,
    ozone_orientation
  )
]

ozone_annual_all <- ozone_daily_all[
  ,
  .(
    ozone_annual_mean = safe_mean(ozone),
    ozone_annual_median = median(ozone, na.rm = TRUE),
    ozone_annual_p95 = safe_quantile(ozone, 0.95),
    ozone_annual_max = safe_max(ozone),
    n_days_ozone_annual = sum(!is.na(ozone))
  ),
  by = .(
    admin_level,
    zone_uid,
    zone_id,
    zone_code,
    zone_name,
    year,
    ozone_orientation
  )
]

fwrite(ozone_daily_all, out_daily_csv)
fwrite(ozone_monthly_all, out_monthly_csv)
fwrite(ozone_summer_all, out_summer_csv)
fwrite(ozone_annual_all, out_annual_csv)

saveRDS(
  ozone_daily_all,
  file.path(out_dir, "syria_all_admin_ozone_daily_2013_2022.rds")
)

saveRDS(
  ozone_monthly_all,
  file.path(out_dir, "syria_all_admin_ozone_monthly_2013_2022.rds")
)

saveRDS(
  ozone_summer_all,
  file.path(out_dir, "syria_all_admin_ozone_summer_yearly_2013_2022.rds")
)

saveRDS(
  ozone_annual_all,
  file.path(out_dir, "syria_all_admin_ozone_annual_2013_2022.rds")
)

# ---------------------------
# Quick QA plots for Homs and Damascus
# ---------------------------

qa_dt <- ozone_monthly_all[
  admin_level == "province" &
    grepl(
      "Homs|Damascus|Rural Damascus|Rif Dimashq|Dimashq",
      zone_name,
      ignore.case = TRUE
    )
]

if (nrow(qa_dt) > 0) {
  p <- ggplot(
    qa_dt,
    aes(
      x = month_date,
      y = ozone_monthly_mean,
      color = zone_name
    )
  ) +
    geom_line(linewidth = 0.7) +
    labs(
      title = "Monthly mean ozone: Homs and Damascus/Rural Damascus",
      subtitle = paste("Orientation:", selected_ozone_orientation),
      x = NULL,
      y = "Ozone, original NetCDF units",
      color = NULL
    ) +
    theme_bw()

  ggsave(
    file.path(out_dir, "qa_ozone_monthly_homs_damascus.png"),
    p,
    width = 10,
    height = 5,
    dpi = 300
  )
}

message("Done. Syria ozone files saved to: ", out_dir)
message("Selected ozone orientation: ", selected_ozone_orientation)
message("Check diagnostic maps here: ", diag_plot_dir)

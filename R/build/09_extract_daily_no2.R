# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA GLOBAL DAILY NO2 NETCDF -> ADMIN DAILY / MONTHLY / ANNUAL
# Province + District + Subdistrict
#
# Input:
#   <DATA_ROOT>/GlobalNO2daily2007_2022/2007.nc ... 2022.nc
#
# Corrected orientation after diagnostics:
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

# ---------------------------
# Paths
# ---------------------------

out_dir <- file.path(DATA_ROOT, "/Syria")
no2_dir <- file.path(DATA_ROOT, "/GlobalNO2daily2007_2022")

admin_levels <- c("province", "district", "subdistrict")
years_to_run <- 2007:2022

# 2026-09-15 fix: the HSTCM-NO2 files store latitude ascending (-79.875 -> 79.875), so a
# matrix built in file order has its first row at the SOUTH. terra::rast() treats row 1 as the
# top (north), which mirrored Syria onto ~35 S. Flip vertically so row order runs north -> south.
# (Independently verified against area means computed in Python from the same NetCDFs.)
selected_no2_orientation <- "flip_vertical"

out_daily_csv   <- file.path(out_dir, "syria_all_admin_no2_daily_2007_2022.csv")
out_monthly_csv <- file.path(out_dir, "syria_all_admin_no2_monthly_2007_2022.csv")
out_annual_csv  <- file.path(out_dir, "syria_all_admin_no2_annual_2007_2022.csv")
out_bad_csv     <- file.path(out_dir, "syria_no2_bad_files.csv")
out_diag_csv    <- file.path(out_dir, "syria_no2_diagnostics.csv")
out_orient_csv  <- file.path(out_dir, "syria_no2_orientation_diagnostics.csv")

for (ff in c(out_daily_csv, out_monthly_csv, out_annual_csv, out_bad_csv, out_diag_csv, out_orient_csv)) {
  if (file.exists(ff)) file.remove(ff)
}

scratch_dir <- file.path(out_dir, "_terra_tmp_no2_syria")
dir.create(scratch_dir, recursive = TRUE, showWarnings = FALSE)
terraOptions(tempdir = scratch_dir, memfrac = 0.7, progress = 0)

# ---------------------------
# Helpers
# ---------------------------

safe_mean <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  mean(x)
}

safe_median <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  median(x)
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

pick_no2_varname <- function(nc_path) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  candidates <- c(
    "NO2", "no2", "tropospheric_NO2", "tropospheric_no2",
    "tropospheric_NO2_column", "tropospheric_no2_column",
    "Tropospheric_NO2", "TropNO2", "tropno2",
    "NO2_column_number_density", "no2_column_number_density"
  )

  existing <- names(nc$var)
  hit <- candidates[candidates %in% existing]

  if (length(hit) > 0) return(hit[1])

  non_coord <- setdiff(
    existing,
    c("lon", "longitude", "lat", "latitude", "time", "crs", "x", "y")
  )

  if (length(non_coord) == 0) {
    stop("No usable NO2 variable found in: ", basename(nc_path))
  }

  message("No standard NO2 variable name found. Using first non-coordinate variable: ", non_coord[1])
  non_coord[1]
}

get_lat_lon_names <- function(nc) {
  all_names <- unique(c(names(nc$dim), names(nc$var)))

  lat_name <- intersect(c("lat", "latitude", "LAT", "Latitude"), all_names)[1]
  lon_name <- intersect(c("lon", "longitude", "LON", "Longitude"), all_names)[1]

  if (is.na(lat_name) || is.na(lon_name)) {
    stop("Could not identify latitude/longitude variables or dimensions.")
  }

  list(lat_name = lat_name, lon_name = lon_name)
}

get_time_values <- function(nc) {
  if ("time" %in% names(nc$dim)) {
    time_vals <- ncdf4::ncvar_get(nc, "time")
    time_units <- nc$dim$time$units
  } else if ("time" %in% names(nc$var)) {
    time_vals <- ncdf4::ncvar_get(nc, "time")
    time_units <- nc$var$time$units
  } else {
    return(NULL)
  }

  list(values = time_vals, units = time_units)
}

parse_nc_dates <- function(nc_path, expected_year) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  tt <- get_time_values(nc)

  if (is.null(tt)) {
    ndays <- ifelse(lubridate::leap_year(expected_year), 366, 365)
    return(seq.Date(as.Date(paste0(expected_year, "-01-01")), by = "day", length.out = ndays))
  }

  units <- tt$units
  vals <- tt$values

  if (is.null(units) || is.na(units)) {
    ndays <- length(vals)
    return(seq.Date(as.Date(paste0(expected_year, "-01-01")), by = "day", length.out = ndays))
  }

  origin_string <- sub(".*since ", "", units)
  origin_string <- sub(" .*", "", origin_string)
  origin_date <- as.Date(origin_string)

  if (grepl("days since", units, ignore.case = TRUE)) {
    dates <- origin_date + vals
  } else if (grepl("hours since", units, ignore.case = TRUE)) {
    dates <- as.Date(as.POSIXct(origin_date, tz = "UTC") + vals * 3600)
  } else if (grepl("seconds since", units, ignore.case = TRUE)) {
    dates <- as.Date(as.POSIXct(origin_date, tz = "UTC") + vals)
  } else {
    ndays <- length(vals)
    dates <- seq.Date(as.Date(paste0(expected_year, "-01-01")), by = "day", length.out = ndays)
  }

  dates
}

reorder_to_lat_lon_time <- function(vals, var_dim_names, lat_name, lon_name) {
  dnames <- tolower(var_dim_names)

  lat_i <- which(dnames %in% tolower(c(lat_name, "lat", "latitude")))
  lon_i <- which(dnames %in% tolower(c(lon_name, "lon", "longitude")))
  time_i <- which(dnames %in% c("time", "day", "date"))

  if (length(lat_i) != 1 || length(lon_i) != 1) {
    stop("Could not identify lat/lon dimensions for NO2 variable.")
  }

  if (length(dim(vals)) == 2) {
    vals2 <- aperm(vals, c(lat_i, lon_i))
    dim(vals2) <- c(dim(vals2), 1)
    return(vals2)
  }

  if (length(dim(vals)) == 3) {
    if (length(time_i) != 1) {
      time_i <- setdiff(seq_along(dim(vals)), c(lat_i, lon_i))[1]
    }
    return(aperm(vals, c(lat_i, lon_i, time_i)))
  }

  stop("Expected 2D or 3D NO2 array. Got dimensions: ", paste(dim(vals), collapse = " x "))
}

make_no2_raster <- function(mat_lat_lon, lat, lon, orientation = "none") {
  r <- terra::rast(
    mat_lat_lon,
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

  names(r) <- "no2"
  r
}

read_no2_year_array <- function(nc_path, varname) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  nm <- get_lat_lon_names(nc)

  lat <- ncdf4::ncvar_get(nc, nm$lat_name)
  lon <- ncdf4::ncvar_get(nc, nm$lon_name)

  vals <- ncdf4::ncvar_get(nc, varname)
  var_dim_names <- sapply(nc$var[[varname]]$dim, function(x) x$name)

  vals <- reorder_to_lat_lon_time(vals, var_dim_names, nm$lat_name, nm$lon_name)

  list(
    vals = vals,
    lat = lat,
    lon = lon,
    var_dim_names = var_dim_names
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

no2_files <- file.path(no2_dir, paste0(years_to_run, ".nc"))
no2_files <- no2_files[file.exists(no2_files)]

if (length(no2_files) == 0) {
  stop("No NO2 files found in: ", no2_dir)
}

file_index <- data.table(
  file = no2_files,
  year = as.integer(gsub("\\.nc$", "", basename(no2_files)))
)[order(year)]

no2_var <- pick_no2_varname(file_index$file[1])

message("Using NO2 variable: ", no2_var)
message("Selected NO2 orientation: ", selected_no2_orientation)
message("Units retained from NetCDF; no conversion applied.")

# ---------------------------
# Orientation diagnostics
# ---------------------------

message("Running NO2 orientation diagnostics...")

test_file <- file_index$file[1]
test_year <- file_index$year[1]

arr <- read_no2_year_array(test_file, no2_var)
test_day <- 1
test_mat <- arr$vals[, , test_day]

orientations <- c("none", "flip_vertical", "flip_horizontal", "flip_both")

orientation_results <- lapply(orientations, function(oo) {
  r_test <- make_no2_raster(test_mat, arr$lat, arr$lon, orientation = oo)

  syr_vals <- exactextractr::exact_extract(
    raster::raster(r_test),
    syria_union,
    "mean"
  )

  province_vals <- exactextractr::exact_extract(
    raster::raster(r_test),
    admin_sf_list$province,
    "mean"
  )

  province_detail <- data.table(
    test_file = basename(test_file),
    test_year = test_year,
    test_day = test_day,
    orientation = oo,
    province = as.character(admin_sf_list$province$zone_name),
    no2 = as.numeric(province_vals)
  )

  summary_row <- data.table(
    test_file = basename(test_file),
    test_year = test_year,
    test_day = test_day,
    orientation = oo,
    syria_mean_no2 = as.numeric(syr_vals),
    province_nonmissing = sum(is.finite(province_vals)),
    province_total = length(province_vals),
    province_pct_nonmissing = mean(is.finite(province_vals)),
    province_min = safe_quantile(province_vals, 0),
    province_mean = safe_mean(province_vals),
    province_median = safe_median(province_vals),
    province_p95 = safe_quantile(province_vals, 0.95),
    province_max = safe_max(province_vals)
  )

  list(summary = summary_row, detail = province_detail)
})

orientation_summary <- rbindlist(
  lapply(orientation_results, function(x) x$summary),
  use.names = TRUE,
  fill = TRUE
)

orientation_detail <- rbindlist(
  lapply(orientation_results, function(x) x$detail),
  use.names = TRUE,
  fill = TRUE
)

fwrite(orientation_summary, out_orient_csv)

fwrite(
  orientation_detail,
  file.path(out_dir, "syria_no2_orientation_province_details.csv")
)

print(orientation_summary)

print(
  orientation_detail[
    grepl("Damascus|Dimashq|Homs", province, ignore.case = TRUE)
  ][order(orientation, province)]
)

diag_plot_dir <- file.path(out_dir, "no2_orientation_diagnostic_maps")
dir.create(diag_plot_dir, recursive = TRUE, showWarnings = FALSE)

for (oo in orientations) {
  r_test <- make_no2_raster(test_mat, arr$lat, arr$lon, orientation = oo)

  png(
    file.path(diag_plot_dir, paste0("no2_orientation_", oo, ".png")),
    width = 1800,
    height = 1200,
    res = 180
  )

  plot(r_test, main = paste("NO2 orientation:", oo))
  plot(st_geometry(admin_sf_list$province), add = TRUE, border = "black", lwd = 1.2)

  dev.off()
}

message("Check NO2 diagnostic maps here: ", diag_plot_dir)
# ---------------------------
# Extract daily NO2
# ---------------------------

bad_files <- list()
diag_list <- list()
first_write <- TRUE

for (ii in seq_len(nrow(file_index))) {
  f <- file_index$file[ii]
  yy <- file_index$year[ii]

  message("Processing NO2 year ", yy, " | ", basename(f))

  arr <- tryCatch(
    read_no2_year_array(f, no2_var),
    error = function(e) {
      bad_files[[length(bad_files) + 1]] <<- data.table(
        file = f,
        year = yy,
        reason = paste("array read failed:", conditionMessage(e))
      )
      NULL
    }
  )

  if (is.null(arr)) next

  dates <- parse_nc_dates(f, yy)
  n_time <- dim(arr$vals)[3]

  if (length(dates) != n_time) {
    warning(
      "Date length does not match NO2 time dimension for ",
      basename(f),
      ". Using Jan 1 sequence with n_time days."
    )

    dates <- seq.Date(
      as.Date(paste0(yy, "-01-01")),
      by = "day",
      length.out = n_time
    )
  }

  for (tt in seq_len(n_time)) {
    d <- dates[tt]

    if (lubridate::year(d) != yy) next

    if (tt %% 25 == 0 || tt == 1) {
      message("  Day ", tt, "/", n_time, " | ", d)
    }

    mat <- arr$vals[, , tt]

    r <- tryCatch(
      make_no2_raster(
        mat_lat_lon = mat,
        lat = arr$lat,
        lon = arr$lon,
        orientation = selected_no2_orientation
      ),
      error = function(e) {
        bad_files[[length(bad_files) + 1]] <<- data.table(
          file = f,
          year = yy,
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
            year = yy,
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
        no2 = as.numeric(vals),
        no2_orientation = selected_no2_orientation
      )
    }

    out_i <- rbindlist(day_out, use.names = TRUE, fill = TRUE)
    out_i[!is.finite(no2), no2 := NA_real_]

    fwrite(out_i, out_daily_csv, append = !first_write, col.names = first_write)
    first_write <- FALSE

    diag_list[[length(diag_list) + 1]] <- out_i[
      ,
      .(
        n_zones = .N,
        n_nonmissing = sum(!is.na(no2)),
        pct_nonmissing = mean(!is.na(no2)),
        mean_no2 = safe_mean(no2),
        median_no2 = safe_median(no2),
        p95_no2 = safe_quantile(no2, 0.95),
        max_no2 = safe_max(no2)
      ),
      by = .(admin_level)
    ][, `:=`(
      file = basename(f),
      year = yy,
      date = as.Date(d),
      no2_orientation = selected_no2_orientation
    )]

    rm(r, out_i, day_out, mat)
    gc()
  }

  rm(arr)
  gc()
}

# ---------------------------
# Save extraction diagnostics
# ---------------------------

diag_dt <- rbindlist(diag_list, use.names = TRUE, fill = TRUE)
fwrite(diag_dt, out_diag_csv)

if (length(bad_files) > 0) {
  fwrite(rbindlist(bad_files, use.names = TRUE, fill = TRUE), out_bad_csv)
} else {
  fwrite(
    data.table(
      file = character(),
      year = integer(),
      date = as.Date(character()),
      reason = character()
    ),
    out_bad_csv
  )
}

# ---------------------------
# Aggregate NO2
# ---------------------------

no2_daily_all <- fread(out_daily_csv)

no2_daily_all[, date := as.Date(date)]
no2_daily_all[, year := lubridate::year(date)]
no2_daily_all[, month_num := lubridate::month(date)]
no2_daily_all[, month_date := lubridate::floor_date(date, "month")]

no2_monthly_all <- no2_daily_all[
  ,
  .(
    no2_monthly_mean = safe_mean(no2),
    no2_monthly_median = safe_median(no2),
    no2_monthly_p95 = safe_quantile(no2, 0.95),
    no2_monthly_max = safe_max(no2),
    n_days_no2_monthly = sum(!is.na(no2))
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
    no2_orientation
  )
]

no2_annual_all <- no2_daily_all[
  ,
  .(
    no2_annual_mean = safe_mean(no2),
    no2_annual_median = safe_median(no2),
    no2_annual_p95 = safe_quantile(no2, 0.95),
    no2_annual_max = safe_max(no2),
    n_days_no2_annual = sum(!is.na(no2))
  ),
  by = .(
    admin_level,
    zone_uid,
    zone_id,
    zone_code,
    zone_name,
    year,
    no2_orientation
  )
]

fwrite(no2_daily_all, out_daily_csv)
fwrite(no2_monthly_all, out_monthly_csv)
fwrite(no2_annual_all, out_annual_csv)

saveRDS(
  no2_daily_all,
  file.path(out_dir, "syria_all_admin_no2_daily_2007_2022.rds")
)

saveRDS(
  no2_monthly_all,
  file.path(out_dir, "syria_all_admin_no2_monthly_2007_2022.rds")
)

saveRDS(
  no2_annual_all,
  file.path(out_dir, "syria_all_admin_no2_annual_2007_2022.rds")
)

# ---------------------------
# Quick QA plots for Homs and Damascus
# ---------------------------

qa_dt <- no2_monthly_all[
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
      y = no2_monthly_mean,
      color = zone_name
    )
  ) +
    geom_line(linewidth = 0.7) +
    labs(
      title = "Monthly mean NO2: Homs and Damascus/Rural Damascus",
      subtitle = paste("Orientation:", selected_no2_orientation),
      x = NULL,
      y = "NO2, original NetCDF units",
      color = NULL
    ) +
    theme_bw()

  ggsave(
    file.path(out_dir, "qa_no2_monthly_homs_damascus.png"),
    p,
    width = 10,
    height = 5,
    dpi = 300
  )
}

message("Done. Syria NO2 files saved to: ", out_dir)
message("Selected NO2 orientation: ", selected_no2_orientation)
message("Check diagnostic maps here: ", diag_plot_dir)

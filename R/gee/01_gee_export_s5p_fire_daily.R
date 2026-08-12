# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA SENTINEL-5P + FIRE DAILY EXPORTS
# Province + District + Subdistrict
#
# Adds MODIS Terra/Aqua and VIIRS SNPP/NOAA20 fire metrics
# using the same admin-zone preparation, chunking, retry, and
# Google Drive export workflow as the Sentinel-5P exports.
#
# Sentinel-5P outputs per admin zone x date x pollutant:
#   value, n_scenes, pollutant, units
#
# Fire outputs per admin zone x date x fire_product:
#   fire_count_all, frp_sum_all, fire_count_highconf, frp_sum_highconf
#
# MODIS:
#   Terra: MODIS/061/MOD14A1
#   Aqua : MODIS/061/MYD14A1
#   any fire  = FireMask >= 7
#   highconf  = FireMask >= 9
#
# VIIRS:
#   NASA/LANCE/SNPP_VIIRS/C2
#   NASA/LANCE/NOAA20_VIIRS/C2
#   highconf = confidence == 2
# ============================================================

library(rgee)
library(sf)

# ---------------------------
# GEE INIT
# ---------------------------
ee_project <- Sys.getenv("GEE_PROJECT")
if (!nzchar(ee_project)) stop("Set GEE_PROJECT in ~/.Renviron (see .Renviron.example)")
ee_Initialize(project = ee_project, drive = TRUE)

# ---------------------------
# SETTINGS
# ---------------------------
drive_folder <- "Syria_Sentinel_Fire_admin1_admin2_admin3_daily"

tileScale <- 8
scale_s5p <- 10000
scale_modis <- 1000
scale_viirs <- 375

missing_fill <- -9999

# Sentinel-5P window
s5p_start_user <- "2018-01-01"
s5p_end_user   <- "2026-01-01"
s5p_years_export <- 2018:2025

# Fire windows
fire_start_user <- "2011-01-01"
fire_end_user   <- "2026-01-01"
fire_years_export <- 2011:2025

# LANCE VIIRS availability/access can vary; these products are recent
viirs_start_user <- "2023-09-03"

chunk_n <- 25
out_dir <- file.path(DATA_ROOT, "/Syria")

# Toggle sections
RUN_SENTINEL <- TRUE
RUN_FIRE <- TRUE

# ---------------------------
# FIND SHAPEFILES AUTOMATICALLY
# ---------------------------
all_shps <- list.files(
  out_dir,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE
)

admin1_shp <- all_shps[grepl("syr_admin1\\.shp$", all_shps)]
admin2_shp <- all_shps[grepl("syr_admin2\\.shp$", all_shps)]
admin3_shp <- all_shps[grepl("syr_admin3\\.shp$", all_shps)]

if (length(admin1_shp) == 0 || length(admin2_shp) == 0 || length(admin3_shp) == 0) {
  stop(
    "Could not find syr_admin1.shp, syr_admin2.shp, or syr_admin3.shp in: ",
    out_dir,
    "\nAvailable shapefiles:\n",
    paste(all_shps, collapse = "\n")
  )
}

admin_files <- list(
  province = list(
    path = admin1_shp[1],
    name_col = "adm1_name",
    code_col = "adm1_pcode"
  ),
  district = list(
    path = admin2_shp[1],
    name_col = "adm2_name",
    code_col = "adm2_pcode"
  ),
  subdistrict = list(
    path = admin3_shp[1],
    name_col = "adm3_name",
    code_col = "adm3_pcode"
  )
)

# ---------------------------
# HELPERS
# ---------------------------
split_into_chunks <- function(sf_obj, chunk_n = 25) {
  idx <- split(seq_len(nrow(sf_obj)), ceiling(seq_len(nrow(sf_obj)) / chunk_n))
  lapply(idx, function(ii) sf_obj[ii, , drop = FALSE])
}

prep_admin_zones <- function(admin_name, path, name_col, code_col) {
  x <- st_read(path, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(4326)

  if (!name_col %in% names(x)) stop("Missing name column: ", name_col, " in ", path)
  if (!code_col %in% names(x)) stop("Missing code column: ", code_col, " in ", path)

  x$admin_level <- admin_name
  x$zone_name <- as.character(x[[name_col]])
  x$zone_code <- as.character(x[[code_col]])

  x$zone_uid <- paste0(
    toupper(substr(admin_name, 1, 3)),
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

  x[, c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name", "geometry")]
}

ic_first_date <- function(ic) {
  ee$Date(
    ic$sort("system:time_start")$first()$get("system:time_start")
  )$format("YYYY-MM-dd")$getInfo()
}

ic_last_date <- function(ic) {
  ee$Date(
    ic$sort("system:time_start", FALSE)$first()$get("system:time_start")
  )$format("YYYY-MM-dd")$getInfo()
}

safe_start_end <- function(ic, start_user, end_user) {
  first <- as.Date(ic_first_date(ic))
  last  <- as.Date(ic_last_date(ic)) + 1

  list(
    start = as.character(max(as.Date(start_user), first)),
    end   = as.character(min(as.Date(end_user), last))
  )
}

safe_start_task <- function(task, max_tries = 5, sleep_seconds = 4) {
  for (attempt in seq_len(max_tries)) {
    ok <- tryCatch({
      task$start()
      TRUE
    }, error = function(e) {
      message(
        "Task start failed attempt ",
        attempt,
        "/",
        max_tries,
        ": ",
        conditionMessage(e)
      )

      Sys.sleep(sleep_seconds * attempt)
      FALSE
    })

    if (isTRUE(ok)) return(TRUE)
  }

  FALSE
}

years_for <- function(start_date, end_date_excl) {
  seq(
    as.integer(format(as.Date(start_date), "%Y")),
    as.integer(format(as.Date(end_date_excl) - 1, "%Y")),
    by = 1
  )
}

# ---------------------------
# SENTINEL-5P DAILY BUILDERS + EXPORT
# ---------------------------
mk_s5p_daily <- function(collection_id, band, out_band,
                         start_date, end_date_excl,
                         cloud_mask = FALSE, cloud_thresh = 0.3) {

  raw <- ee$ImageCollection(collection_id)$filterDate(start_date, end_date_excl)

  prepared <- raw$map(ee_utils_pyfunc(function(img) {
    x <- ee$Image(img)$select(band)$rename(out_band)

    if (isTRUE(cloud_mask)) {
      cf <- ee$Image(img)$select("cloud_fraction")
      x <- x$updateMask(cf$lt(cloud_thresh))
    }

    d <- ee$Date(ee$Image(img)$get("system:time_start"))

    x$
      set("date", d$format("YYYY-MM-dd"))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))

  dates <- ee$List(prepared$aggregate_array("date"))$distinct()$sort()

  ee$ImageCollection$fromImages(
    dates$map(ee_utils_pyfunc(function(date_str) {
      start_day <- ee$Date(date_str)
      end_day <- start_day$advance(1, "day")
      day_ic <- prepared$filterDate(start_day, end_day)

      day_ic$
        mean()$
        rename(out_band)$
        set("date", start_day$format("YYYY-MM-dd"))$
        set("n_scenes", day_ic$size())$
        set("system:time_start", start_day$millis())
    }))
  )
}

export_s5p_admin_chunks <- function(sf_chunks, admin_level, pollutant_name,
                                    ic, start_date, end_date_excl,
                                    out_prefix, scale_m, units,
                                    fill_value = -9999,
                                    pause_between_tasks = 2) {

  drop_geom <- ee_utils_pyfunc(function(f) ee$Feature(f)$setGeometry(NULL))
  ic_use <- ic$filterDate(start_date, end_date_excl)

  if (ic_use$size()$getInfo() == 0) {
    message("SKIP no images: ", admin_level, " | ", pollutant_name, " | ", start_date)
    return(invisible(FALSE))
  }

  for (ci in seq_along(sf_chunks)) {
    message(
      "Preparing S5P: ",
      admin_level,
      " | ",
      pollutant_name,
      " | chunk ",
      ci,
      "/",
      length(sf_chunks),
      " | ",
      start_date,
      " to ",
      end_date_excl
    )

    polys_ee <- sf_as_ee(sf_chunks[[ci]], geodesic = FALSE)

    fc_out <- ic_use$map(ee_utils_pyfunc(function(img) {
      img <- ee$Image(img)
      date_str <- ee$Date(img$get("system:time_start"))$format("YYYY-MM-dd")
      n_scenes <- ee$Number(img$get("n_scenes"))

      reduced <- img$reduceRegions(
        collection = polys_ee,
        reducer = ee$Reducer$mean()$setOutputs(ee$List(list("value"))),
        scale = scale_m,
        tileScale = tileScale
      )

      reduced$
        map(ee_utils_pyfunc(function(f) {
          raw_val <- ee$Feature(f)$get("value")

          out_val <- ee$Algorithms$If(
            ee$Algorithms$IsEqual(raw_val, NULL),
            fill_value,
            raw_val
          )

          ee$Feature(f)$
            set("date", date_str)$
            set("n_scenes", n_scenes)$
            set("pollutant", pollutant_name)$
            set("units", units)$
            set("admin_level", admin_level)$
            set("value", out_val)
        }))$
        map(drop_geom)
    }))$flatten()

    desc <- paste0(
      out_prefix, "_", admin_level,
      "_chunk", sprintf("%03d", ci),
      "_", gsub("-", "", start_date),
      "_", gsub("-", "", end_date_excl)
    )

    task <- ee_table_to_drive(
      collection = fc_out,
      description = desc,
      folder = drive_folder,
      fileFormat = "CSV"
    )

    ok <- safe_start_task(task)

    if (isTRUE(ok)) {
      message("Started export: ", desc)
    } else {
      message("FAILED to start export after retries: ", desc)
    }

    Sys.sleep(pause_between_tasks)
  }

  invisible(TRUE)
}

# ---------------------------
# FIRE DAILY BUILDERS + EXPORT
# ---------------------------
mk_modis_daily_metrics <- function(collection_id, start_date, end_date_excl) {
  ee$ImageCollection(collection_id)$filterDate(start_date, end_date_excl)$map(
    ee_utils_pyfunc(function(img) {
      img <- ee$Image(img)

      fm  <- img$select("FireMask")
      frp <- img$select("MaxFRP")

      any_fire  <- fm$gte(7)
      high_fire <- fm$gte(9)

      fire_count_all  <- any_fire$selfMask()$unmask(0)$rename("fire_count_all")
      fire_count_high <- high_fire$selfMask()$unmask(0)$rename("fire_count_highconf")

      frp_sum_all <- frp$updateMask(any_fire)$unmask(0)$rename("frp_sum_all")
      frp_sum_hi  <- frp$updateMask(high_fire)$unmask(0)$rename("frp_sum_highconf")

      ee$Image$cat(list(frp_sum_all, fire_count_all, frp_sum_hi, fire_count_high))$
        copyProperties(img, ee$List(list("system:time_start")))
    })
  )
}

mk_viirs_daily_metrics <- function(collection_id, start_date, end_date_excl, hi_conf = 2) {
  ee$ImageCollection(collection_id)$filterDate(start_date, end_date_excl)$map(
    ee_utils_pyfunc(function(img) {
      img <- ee$Image(img)

      frp  <- img$select("frp")
      conf <- img$select("confidence")

      count_all <- conf$gte(0)$selfMask()$unmask(0)$rename("fire_count_all")
      frp_all   <- frp$updateMask(conf$gte(0))$unmask(0)$rename("frp_sum_all")

      high <- conf$eq(hi_conf)
      count_hi <- high$selfMask()$unmask(0)$rename("fire_count_highconf")
      frp_hi   <- frp$updateMask(high)$unmask(0)$rename("frp_sum_highconf")

      ee$Image$cat(list(frp_all, count_all, frp_hi, count_hi))$
        copyProperties(img, ee$List(list("system:time_start")))
    })
  )
}

export_fire_admin_chunks <- function(sf_chunks, admin_level, fire_product,
                                     ic, start_date, end_date_excl,
                                     out_prefix, scale_m,
                                     pause_between_tasks = 2) {

  drop_geom <- ee_utils_pyfunc(function(f) ee$Feature(f)$setGeometry(NULL))
  ic_use <- ic$filterDate(start_date, end_date_excl)

  if (ic_use$size()$getInfo() == 0) {
    message("SKIP no images: ", admin_level, " | ", fire_product, " | ", start_date)
    return(invisible(FALSE))
  }

  reducer <- ee$Reducer$sum()$setOutputs(ee$List(list(
    "frp_sum_all",
    "fire_count_all",
    "frp_sum_highconf",
    "fire_count_highconf"
  )))

  for (ci in seq_along(sf_chunks)) {
    message(
      "Preparing FIRE: ",
      admin_level,
      " | ",
      fire_product,
      " | chunk ",
      ci,
      "/",
      length(sf_chunks),
      " | ",
      start_date,
      " to ",
      end_date_excl
    )

    polys_ee <- sf_as_ee(sf_chunks[[ci]], geodesic = FALSE)

    fc_out <- ic_use$map(ee_utils_pyfunc(function(img) {
      img <- ee$Image(img)
      date_str <- ee$Date(img$get("system:time_start"))$format("YYYY-MM-dd")

      reduced <- img$reduceRegions(
        collection = polys_ee,
        reducer = reducer,
        scale = scale_m,
        tileScale = tileScale
      )

      reduced$
        map(ee_utils_pyfunc(function(f) {
          ee$Feature(f)$
            set("date", date_str)$
            set("fire_product", fire_product)$
            set("units_frp", "MW")$
            set("admin_level", admin_level)
        }))$
        map(drop_geom)
    }))$flatten()

    desc <- paste0(
      out_prefix, "_", admin_level,
      "_chunk", sprintf("%03d", ci),
      "_", gsub("-", "", start_date),
      "_", gsub("-", "", end_date_excl)
    )

    task <- ee_table_to_drive(
      collection = fc_out,
      description = desc,
      folder = drive_folder,
      fileFormat = "CSV"
    )

    ok <- safe_start_task(task)

    if (isTRUE(ok)) {
      message("Started export: ", desc)
    } else {
      message("FAILED to start export after retries: ", desc)
    }

    Sys.sleep(pause_between_tasks)
  }

  invisible(TRUE)
}

# ---------------------------
# PRODUCT SPECS
# ---------------------------
s5p_specs <- list(
  list(
    name = "no2",
    collection_id = "COPERNICUS/S5P/OFFL/L3_NO2",
    band = "tropospheric_NO2_column_number_density",
    out_band = "no2_trop",
    out_prefix = "s5p_no2_trop_daily",
    cloud_mask = TRUE,
    units = "mol/m^2"
  ),
  list(
    name = "co",
    collection_id = "COPERNICUS/S5P/OFFL/L3_CO",
    band = "CO_column_number_density",
    out_band = "co_col",
    out_prefix = "s5p_co_daily",
    cloud_mask = FALSE,
    units = "mol/m^2"
  ),
  list(
    name = "so2",
    collection_id = "COPERNICUS/S5P/OFFL/L3_SO2",
    band = "SO2_column_number_density",
    out_band = "so2_col",
    out_prefix = "s5p_so2_daily",
    cloud_mask = TRUE,
    units = "mol/m^2"
  ),
  list(
    name = "o3",
    collection_id = "COPERNICUS/S5P/OFFL/L3_O3",
    band = "O3_column_number_density",
    out_band = "o3_col",
    out_prefix = "s5p_o3_daily",
    cloud_mask = TRUE,
    units = "mol/m^2"
  ),
  list(
    name = "ch4",
    collection_id = "COPERNICUS/S5P/OFFL/L3_CH4",
    band = "CH4_column_volume_mixing_ratio_dry_air_bias_corrected",
    out_band = "ch4_xch4",
    out_prefix = "s5p_ch4_daily",
    cloud_mask = FALSE,
    units = "ppbv"
  ),
  list(
    name = "hcho",
    collection_id = "COPERNICUS/S5P/OFFL/L3_HCHO",
    band = "tropospheric_HCHO_column_number_density",
    out_band = "hcho_trop",
    out_prefix = "s5p_hcho_daily",
    cloud_mask = TRUE,
    units = "mol/m^2"
  )
)

fire_specs <- list(
  list(
    name = "MODIS_Terra",
    collection_id = "MODIS/061/MOD14A1",
    out_prefix = "fires_MODIS_Terra_daily",
    start = fire_start_user,
    end = fire_end_user,
    scale = scale_modis,
    builder = "modis"
  ),
  list(
    name = "MODIS_Aqua",
    collection_id = "MODIS/061/MYD14A1",
    out_prefix = "fires_MODIS_Aqua_daily",
    start = fire_start_user,
    end = fire_end_user,
    scale = scale_modis,
    builder = "modis"
  ),
  list(
    name = "VIIRS_SNPP",
    collection_id = "NASA/LANCE/SNPP_VIIRS/C2",
    out_prefix = "fires_VIIRS_SNPP_daily",
    start = viirs_start_user,
    end = fire_end_user,
    scale = scale_viirs,
    builder = "viirs"
  ),
  list(
    name = "VIIRS_NOAA20",
    collection_id = "NASA/LANCE/NOAA20_VIIRS/C2",
    out_prefix = "fires_VIIRS_NOAA20_daily",
    start = viirs_start_user,
    end = fire_end_user,
    scale = scale_viirs,
    builder = "viirs"
  )
)

# ---------------------------
# PREP ADMIN ZONES
# ---------------------------
admin_chunks <- list()

for (admin_name in names(admin_files)) {
  spec <- admin_files[[admin_name]]

  zones <- prep_admin_zones(
    admin_name = admin_name,
    path = spec$path,
    name_col = spec$name_col,
    code_col = spec$code_col
  )

  admin_chunks[[admin_name]] <- split_into_chunks(zones, chunk_n = chunk_n)

  message(
    admin_name,
    ": ",
    nrow(zones),
    " polygons in ",
    length(admin_chunks[[admin_name]]),
    " chunks"
  )
}

# ---------------------------
# BUILD SENTINEL-5P DAILY COLLECTIONS
# ---------------------------
s5p_runs <- list()

if (isTRUE(RUN_SENTINEL)) {
  s5p_runs <- lapply(s5p_specs, function(spec) {
    raw_ic <- ee$ImageCollection(spec$collection_id)
    win <- safe_start_end(raw_ic, s5p_start_user, s5p_end_user)

    daily_ic <- mk_s5p_daily(
      collection_id = spec$collection_id,
      band = spec$band,
      out_band = spec$out_band,
      start_date = win$start,
      end_date_excl = win$end,
      cloud_mask = spec$cloud_mask,
      cloud_thresh = 0.3
    )

    list(
      spec = spec,
      ic = daily_ic,
      start = win$start,
      end = win$end
    )
  })
}

# ---------------------------
# BUILD FIRE DAILY COLLECTIONS
# ---------------------------
fire_runs <- list()

if (isTRUE(RUN_FIRE)) {
  for (spec in fire_specs) {
    run <- tryCatch({
      if (spec$builder == "modis") {
        ic <- mk_modis_daily_metrics(
          collection_id = spec$collection_id,
          start_date = spec$start,
          end_date_excl = spec$end
        )
      } else if (spec$builder == "viirs") {
        ic <- mk_viirs_daily_metrics(
          collection_id = spec$collection_id,
          start_date = spec$start,
          end_date_excl = spec$end
        )
      } else {
        stop("Unknown fire builder: ", spec$builder)
      }

      # This getInfo check catches unavailable / access-restricted assets early.
      n_imgs <- ic$size()$getInfo()
      if (n_imgs == 0) {
        message("SKIP fire product with zero images: ", spec$name)
        NULL
      } else {
        message("Fire product available: ", spec$name, " | images: ", n_imgs)
        list(
          spec = spec,
          ic = ic,
          start = spec$start,
          end = spec$end
        )
      }
    }, error = function(e) {
      message(
        "Fire product not available or no access: ",
        spec$name,
        " | ",
        spec$collection_id,
        " | ",
        conditionMessage(e)
      )
      NULL
    })

    if (!is.null(run)) fire_runs[[spec$name]] <- run
  }
}

# ---------------------------
# RUN SENTINEL-5P EXPORTS
# ---------------------------
if (isTRUE(RUN_SENTINEL)) {
  for (admin_level in names(admin_chunks)) {
    for (run in s5p_runs) {
      spec <- run$spec

      for (yy in s5p_years_export) {
        yr_start <- as.Date(paste0(yy, "-01-01"))
        yr_end <- as.Date(paste0(yy + 1, "-01-01"))

        start_i <- max(as.Date(run$start), yr_start)
        end_i <- min(as.Date(run$end), yr_end)

        if (start_i >= end_i) next

        export_s5p_admin_chunks(
          sf_chunks = admin_chunks[[admin_level]],
          admin_level = admin_level,
          pollutant_name = spec$name,
          ic = run$ic,
          start_date = as.character(start_i),
          end_date_excl = as.character(end_i),
          out_prefix = spec$out_prefix,
          scale_m = scale_s5p,
          units = spec$units,
          fill_value = missing_fill,
          pause_between_tasks = 2
        )
      }
    }
  }
}

# ---------------------------
# RUN FIRE EXPORTS
# ---------------------------
if (isTRUE(RUN_FIRE)) {
  for (admin_level in names(admin_chunks)) {
    for (run in fire_runs) {
      spec <- run$spec

      yrs <- years_for(run$start, run$end)

      for (yy in yrs) {
        yr_start <- as.Date(paste0(yy, "-01-01"))
        yr_end <- as.Date(paste0(yy + 1, "-01-01"))

        start_i <- max(as.Date(run$start), yr_start)
        end_i <- min(as.Date(run$end), yr_end)

        if (start_i >= end_i) next

        export_fire_admin_chunks(
          sf_chunks = admin_chunks[[admin_level]],
          admin_level = admin_level,
          fire_product = spec$name,
          ic = run$ic,
          start_date = as.character(start_i),
          end_date_excl = as.character(end_i),
          out_prefix = spec$out_prefix,
          scale_m = spec$scale,
          pause_between_tasks = 2
        )
      }
    }
  }
}

message("All Sentinel-5P and fire admin-level export tasks submitted or attempted.")
message("Check Google Earth Engine Tasks tab and Drive folder: ", drive_folder)


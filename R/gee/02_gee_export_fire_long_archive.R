# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA FIRE DAILY EXPORTS ONLY — LONGEST ARCHIVAL EE SERIES
# Province + District + Subdistrict
#
# MODIS Terra: 2000-02-24 onward
# MODIS Aqua : 2002-07-04 onward
# VIIRS SNPP : 2012-01-19 onward
#
# No LANCE products used.
# ============================================================

library(rgee)
library(sf)

ee_project <- Sys.getenv("GEE_PROJECT")
if (!nzchar(ee_project)) stop("Set GEE_PROJECT in ~/.Renviron (see .Renviron.example)")
ee_Initialize(project = ee_project, drive = TRUE)

drive_folder <- "Syria_FIRE_long_archive_admin1_admin2_admin3_daily"

tileScale <- 8
scale_fire <- 1000

fire_end_user <- "2026-01-01"

chunk_n <- 25
out_dir <- file.path(DATA_ROOT, "/Syria")

# ---------------------------
# FIND SHAPEFILES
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
  stop("Could not find syr_admin1.shp, syr_admin2.shp, or syr_admin3.shp in: ", out_dir)
}

admin_files <- list(
  province = list(path = admin1_shp[1], name_col = "adm1_name", code_col = "adm1_pcode"),
  district = list(path = admin2_shp[1], name_col = "adm2_name", code_col = "adm2_pcode"),
  subdistrict = list(path = admin3_shp[1], name_col = "adm3_name", code_col = "adm3_pcode")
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

safe_start_task <- function(task, max_tries = 5, sleep_seconds = 4) {
  for (attempt in seq_len(max_tries)) {
    ok <- tryCatch({
      task$start()
      TRUE
    }, error = function(e) {
      message("Task start failed attempt ", attempt, "/", max_tries, ": ", conditionMessage(e))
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
# FIRE DAILY IMAGE BUILDER
# Works for MODIS MOD14A1/MYD14A1 and VIIRS VNP14A1
# Bands: FireMask, MaxFRP
# FireMask values:
#   7 = low confidence fire
#   8 = nominal confidence fire
#   9 = high confidence fire
# ---------------------------
mk_fire_daily_metrics <- function(collection_id, start_date, end_date_excl) {
  ee$ImageCollection(collection_id)$
    filterDate(start_date, end_date_excl)$
    map(ee_utils_pyfunc(function(img) {
      img <- ee$Image(img)

      fm  <- img$select("FireMask")
      frp <- img$select("MaxFRP")

      any_fire  <- fm$gte(7)
      high_fire <- fm$gte(9)

      fire_count_all <- any_fire$
        rename("fire_count_all")$
        unmask(0)

      fire_count_highconf <- high_fire$
        rename("fire_count_highconf")$
        unmask(0)

      frp_sum_all <- frp$
        updateMask(any_fire)$
        unmask(0)$
        rename("frp_sum_all")

      frp_sum_highconf <- frp$
        updateMask(high_fire)$
        unmask(0)$
        rename("frp_sum_highconf")

      ee$Image$cat(list(
        fire_count_all,
        frp_sum_all,
        fire_count_highconf,
        frp_sum_highconf
      ))$
        copyProperties(img, ee$List(list("system:time_start")))
    }))
}

# ---------------------------
# EXPORT FUNCTION
# ---------------------------
export_fire_admin_chunks <- function(sf_chunks, admin_level, fire_product,
                                     ic, start_date, end_date_excl,
                                     out_prefix, scale_m,
                                     pause_between_tasks = 2) {

  drop_geom <- ee_utils_pyfunc(function(f) ee$Feature(f)$setGeometry(NULL))
  ic_use <- ic$filterDate(start_date, end_date_excl)

  n_images <- ic_use$size()$getInfo()

  if (n_images == 0) {
    message("SKIP no images: ", admin_level, " | ", fire_product, " | ", start_date)
    return(invisible(FALSE))
  }

  reducer <- ee$Reducer$sum()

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
      message("FAILED to start export: ", desc)
    }

    Sys.sleep(pause_between_tasks)
  }

  invisible(TRUE)
}

# ---------------------------
# FIRE PRODUCTS — LONGEST ARCHIVAL EE RECORDS
# ---------------------------
fire_specs <- list(
  list(
    name = "MODIS_Terra",
    collection_id = "MODIS/061/MOD14A1",
    out_prefix = "fires_MODIS_Terra_daily",
    start = "2000-02-24",
    end = fire_end_user
  ),
  list(
    name = "MODIS_Aqua",
    collection_id = "MODIS/061/MYD14A1",
    out_prefix = "fires_MODIS_Aqua_daily",
    start = "2002-07-04",
    end = fire_end_user
  ),
  list(
    name = "VIIRS_SNPP",
    collection_id = "NASA/VIIRS/002/VNP14A1",
    out_prefix = "fires_VIIRS_SNPP_daily",
    start = "2012-01-19",
    end = fire_end_user
  )
)

# ---------------------------
# PREP ADMIN CHUNKS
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
# BUILD FIRE COLLECTIONS
# ---------------------------
fire_runs <- list()

for (spec in fire_specs) {
  run <- tryCatch({
    ic <- mk_fire_daily_metrics(
      collection_id = spec$collection_id,
      start_date = spec$start,
      end_date_excl = spec$end
    )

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
      "Fire product not available: ",
      spec$name,
      " | ",
      spec$collection_id,
      " | ",
      conditionMessage(e)
    )

    NULL
  })

  if (!is.null(run)) {
    fire_runs[[spec$name]] <- run
  }
}

# ---------------------------
# RUN EXPORTS BY YEAR
# ---------------------------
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
        scale_m = scale_fire,
        pause_between_tasks = 2
      )
    }
  }
}

message("All archival FIRE export tasks submitted or attempted.")
message("Check Google Earth Engine Tasks tab and Drive folder: ", drive_folder)

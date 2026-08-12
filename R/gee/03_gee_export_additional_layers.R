# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA ALL EXPORTS -> Google Drive folder: "Syria_updated"
# Update: use a UNIQUE polygon identifier consistent with your GFED/QFED workflow
# - Creates zone_uid = "SYR_01", "SYR_02", ...
# - Keeps zone_id as the human-readable label (may be duplicated)
# - Exports use zone_uid (and zone_id) so joins are always safe
# (NO ee$Image$expression ANYWHERE)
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
drive_folder <- "Syria_updated_provinces"    # << UPDATED
tileScale <- 8
end_excl_all <- "2026-01-01"       # exclusive end -> includes 2025-12-31

# ERA5 target + baseline windows
era_target_start <- "2011-01-01"
era_target_end   <- "2026-01-01"   # exclusive (2011–2025)
era_base_start   <- "1991-01-01"
era_base_end     <- "2021-01-01"   # exclusive (1991–2020)

# GHAP PM2.5 (2017–2022)
ghap_start <- "2017-01-01"
ghap_end   <- "2023-01-01"         # exclusive

# MERRA-2 aerosols (2011–2025)
merra_start <- "2011-01-01"
merra_end   <- "2026-01-01"        # exclusive

# MODIS NDVI 16-day (2011–2025)
modis_start <- "2011-01-01"
modis_end   <- "2026-01-01"        # exclusive

# Landsat 8 NDVI (2013–2025)
landsat_start <- "2013-03-01"
landsat_end   <- "2026-01-01"      # exclusive

# scales (m)
scale_s5p   <- 10000
scale_ghap  <- 1000
scale_merra <- 50000
scale_era   <- 10000
scale_modis <- 250
scale_l8    <- 30

# ---------------------------
# READ + PREP ZONES (UNIQUE ID)
# ---------------------------
syria <- st_read(file.path(DATA_ROOT, "/Syria_shp.shp/syr_admin1.shp"), quiet = TRUE) |>
  st_make_valid() |>
  st_transform(4326)

# Human-readable 
syria$zone_id <- as.character(syria$adm1_ref_n)

# Unique key for merges/exports (GFED/QFED-style)
syria$zone_uid <- as.character(syria$adm1_name)

# Export only the IDs + geometry (keeps payload smaller); zone_id retained as label
syria_min <- syria[, c("zone_uid", "zone_id", "geometry")]

chunk_n <- 25
split_into_chunks <- function(sf_obj, chunk_n) {
  n <- nrow(sf_obj)
  idx <- split(seq_len(n), ceiling(seq_len(n) / chunk_n))
  lapply(idx, function(ii) sf_obj[ii, , drop = FALSE])
}
syria_chunks <- split_into_chunks(syria_min, chunk_n)
message("Syria chunks: ", length(syria_chunks))

# ---------------------------
# HELPERS: availability windows + export function
# ---------------------------
ic_first_date <- function(ic) {
  ee$Date(ic$sort("system:time_start")$first()$get("system:time_start"))$
    format("YYYY-MM-dd")$getInfo()
}
ic_last_date <- function(ic) {
  ee$Date(ic$sort("system:time_start", FALSE)$first()$get("system:time_start"))$
    format("YYYY-MM-dd")$getInfo()
}
ic_safe_window <- function(ic) {
  first <- as.Date(ic_first_date(ic))
  last  <- as.Date(ic_last_date(ic))
  list(start = as.character(first), end_excl = as.character(last + 1))
}

export_ic_chunks_block <- function(sf_chunks, tag, ic, start_date, end_date_excl,
                                  out_prefix, scale_m) {

  drop_geom <- ee_utils_pyfunc(function(f) ee$Feature(f)$setGeometry(NULL))
  ic_use <- ic$filterDate(start_date, end_date_excl)

  if (ic_use$size()$getInfo() == 0) {
    message("SKIP (no images): ", out_prefix, " | ", start_date, " to ", end_date_excl)
    return(invisible(FALSE))
  }

  for (ci in seq_along(sf_chunks)) {
    message("Converting ", tag, " chunk ", ci, "/", length(sf_chunks), " to EE...")
    polys_ee <- sf_as_ee(sf_chunks[[ci]], geodesic = FALSE)

    fc_out <- ic_use$map(ee_utils_pyfunc(function(img) {
      date_str <- ee$String(img$get("date"))

      img$reduceRegions(
        collection = polys_ee,
        reducer    = ee$Reducer$mean(),
        scale      = scale_m,
        tileScale  = tileScale
      )$
        map(ee_utils_pyfunc(function(f) ee$Feature(f)$set("date", date_str)))$
        map(drop_geom)
    }))$flatten()

    task <- ee_table_to_drive(
      collection  = fc_out,
      description = paste0(
        out_prefix, "_", tag, "_chunk", sprintf("%03d", ci),
        "_", gsub("-", "", start_date), "_", gsub("-", "", end_date_excl)
      ),
      folder      = drive_folder,
      fileFormat  = "CSV"
    )
    task$start()
    message("Started export: ", out_prefix, " ", tag, " chunk ", ci)
  }

  invisible(TRUE)
}

# ---------------------------
# 1) Sentinel-5P daily builders
# ---------------------------
mk_s5p_daily <- function(collection_id, band, out_band, cloud_mask = FALSE, cloud_thresh = 0.3) {
  raw <- ee$ImageCollection(collection_id)

  raw$map(ee_utils_pyfunc(function(img) {
    d <- ee$Date(img$get("system:time_start"))
    x <- img$select(band)$rename(out_band)

    if (isTRUE(cloud_mask)) {
      cf <- img$select("cloud_fraction")
      x  <- x$updateMask(cf$lt(cloud_thresh))
    }

    x$set("date", d$format("YYYY-MM-dd"))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))
}

no2_raw  <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_NO2")
co_raw   <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_CO")
so2_raw  <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_SO2")
o3_raw   <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_O3")
ch4_raw  <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_CH4")
hcho_raw <- ee$ImageCollection("COPERNICUS/S5P/OFFL/L3_HCHO")

no2_win  <- ic_safe_window(no2_raw)
co_win   <- ic_safe_window(co_raw)
so2_win  <- ic_safe_window(so2_raw)
o3_win   <- ic_safe_window(o3_raw)
ch4_win  <- ic_safe_window(ch4_raw)
hcho_win <- ic_safe_window(hcho_raw)

cat("S5P availability (auto):\n")
cat(" NO2 :", no2_win$start,  "to", as.character(as.Date(no2_win$end_excl)  - 1), "\n")
cat(" CO  :", co_win$start,   "to", as.character(as.Date(co_win$end_excl)   - 1), "\n")
cat(" SO2 :", so2_win$start,  "to", as.character(as.Date(so2_win$end_excl)  - 1), "\n")
cat(" O3  :", o3_win$start,   "to", as.character(as.Date(o3_win$end_excl)   - 1), "\n")
cat(" CH4 :", ch4_win$start,  "to", as.character(as.Date(ch4_win$end_excl)  - 1), "\n")
cat(" HCHO:", hcho_win$start, "to", as.character(as.Date(hcho_win$end_excl) - 1), "\n\n")

no2_daily  <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_NO2",
  "tropospheric_NO2_column_number_density", "no2_trop",
  cloud_mask = TRUE, cloud_thresh = 0.3
)

co_daily   <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_CO",
  "CO_column_number_density", "co_col"
)

so2_daily  <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_SO2",
  "SO2_column_number_density", "so2_col",
  cloud_mask = TRUE, cloud_thresh = 0.3
)

o3_daily   <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_O3",
  "O3_column_number_density", "o3_col",
  cloud_mask = TRUE, cloud_thresh = 0.3
)

ch4_daily  <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_CH4",
  "CH4_column_volume_mixing_ratio_dry_air_bias_corrected", "ch4_xch4"
)

hcho_daily <- mk_s5p_daily(
  "COPERNICUS/S5P/OFFL/L3_HCHO",
  "tropospheric_HCHO_column_number_density", "hcho_trop",
  cloud_mask = TRUE, cloud_thresh = 0.3
)

# ---------------------------
# 2) GHAP daily PM2.5 (2017–2022)
# ---------------------------
ghap_daily <- ee$ImageCollection("projects/sat-io/open-datasets/GHAP/GHAP_D1K_PM25")$
  filterDate(ghap_start, ghap_end)$
  map(ee_utils_pyfunc(function(img) {
    d <- ee$Date(img$get("system:time_start"))
    img$select(0)$multiply(0.1)$rename("pm25_ugm3")$
      set("date", d$format("YYYY-MM-dd"))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))

# ---------------------------
# 3) MERRA-2 aerosols daily (2011–2025)
# ---------------------------
aer_ic <- ee$ImageCollection("NASA/GSFC/MERRA/aer/2")$filterDate(merra_start, merra_end)

pm25proxy_daily <- aer_ic$map(ee_utils_pyfunc(function(img) {
  d <- ee$Date(img$get("system:time_start"))

  du  <- img$select("DUSMASS25")
  ss  <- img$select("SSSMASS25")
  so4 <- img$select("SO4SMASS")
  bc  <- img$select("BCSMASS")
  oc  <- img$select("OCSMASS")

  du$add(ss)$add(so4)$add(bc)$add(oc)$rename("pm25_proxy")$
    set("date", d$format("YYYY-MM-dd"))$
    copyProperties(img, ee$List(list("system:time_start")))
}))

bc_daily <- aer_ic$map(ee_utils_pyfunc(function(img){
  d <- ee$Date(img$get("system:time_start"))
  img$select("BCSMASS")$rename("bc_mass")$
    set("date", d$format("YYYY-MM-dd"))$
    copyProperties(img, ee$List(list("system:time_start")))
}))
oc_daily <- aer_ic$map(ee_utils_pyfunc(function(img){
  d <- ee$Date(img$get("system:time_start"))
  img$select("OCSMASS")$rename("oc_mass")$
    set("date", d$format("YYYY-MM-dd"))$
    copyProperties(img, ee$List(list("system:time_start")))
}))
so4_daily <- aer_ic$map(ee_utils_pyfunc(function(img){
  d <- ee$Date(img$get("system:time_start"))
  img$select("SO4SMASS")$rename("so4_mass")$
    set("date", d$format("YYYY-MM-dd"))$
    copyProperties(img, ee$List(list("system:time_start")))
}))
dust25_daily <- aer_ic$map(ee_utils_pyfunc(function(img){
  d <- ee$Date(img$get("system:time_start"))
  img$select("DUSMASS25")$rename("dust25_mass")$
    set("date", d$format("YYYY-MM-dd"))$
    copyProperties(img, ee$List(list("system:time_start")))
}))

# ---------------------------
# 4) ERA5-Land DAILY_AGGR daily met (2011–2025) + baseline (1991–2020)
# ---------------------------
era5_daily <- ee$ImageCollection("ECMWF/ERA5_LAND/DAILY_AGGR")

era5_ready <- era5_daily$
  select(c("temperature_2m", "dewpoint_temperature_2m", "total_precipitation_sum"))$
  map(ee_utils_pyfunc(function(img) {

    d <- ee$Date(img$get("system:time_start"))

    t_c  <- img$select("temperature_2m")$subtract(273.15)
    td_c <- img$select("dewpoint_temperature_2m")$subtract(273.15)
    tpmm <- img$select("total_precipitation_sum")$multiply(1000)

    a <- ee$Number(17.625)
    b <- ee$Number(243.04)
    term_td <- td_c$multiply(a)$divide(td_c$add(b))
    term_t  <- t_c$multiply(a)$divide(t_c$add(b))
    rh      <- term_td$subtract(term_t)$exp()$multiply(100)$rename("rh_mean")

    ee$Image$cat(list(
      t_c$rename("t2m_c_mean"),
      td_c$rename("d2m_c_mean"),
      rh,
      tpmm$rename("tp_mm_sum")
    ))$
      set("date", d$format("YYYY-MM-dd"))$
      set("year", d$get("year"))$
      set("doy",  d$getRelative("day", "year")$add(1))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))

era_target_ic <- era5_ready$filterDate(era_target_start, era_target_end)
era_base_ic   <- era5_ready$filterDate(era_base_start,   era_base_end)

# ---------------------------
# 5) MODIS NDVI 16-day
# ---------------------------
modis_ndvi_16d <- ee$ImageCollection("MODIS/006/MOD13Q1")$
  filterDate(modis_start, modis_end)$
  select("NDVI")$
  map(ee_utils_pyfunc(function(img) {
    d <- ee$Date(img$get("system:time_start"))
    img$select("NDVI")$multiply(0.0001)$rename("modis_ndvi")$
      set("date", d$format("YYYY-MM-dd"))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))

# ---------------------------
# 6) Landsat 8 C2 L2 T1 NDVI (R-safe bit-shift)
# ---------------------------
mask_l8_sr <- function(img) {
  qa <- img$select("QA_PIXEL")

  sh_shadow <- bitwShiftL(1L, 3L)  # cloud shadow
  sh_snow   <- bitwShiftL(1L, 4L)  # snow
  sh_cloud  <- bitwShiftL(1L, 5L)  # cloud
  sh_cirrus <- bitwShiftL(1L, 7L)  # cirrus

  mask <- qa$bitwiseAnd(sh_shadow)$eq(0)$
    And(qa$bitwiseAnd(sh_snow)$eq(0))$
    And(qa$bitwiseAnd(sh_cloud)$eq(0))$
    And(qa$bitwiseAnd(sh_cirrus)$eq(0))

  img$updateMask(mask)
}

landsat8_ndvi <- ee$ImageCollection("LANDSAT/LC08/C02/T1_L2")$
  filterDate(landsat_start, landsat_end)$
  map(ee_utils_pyfunc(function(img) {
    d <- ee$Date(img$get("system:time_start"))

    imgm <- mask_l8_sr(img)

    red <- imgm$select("SR_B4")$multiply(0.0000275)$add(-0.2)
    nir <- imgm$select("SR_B5")$multiply(0.0000275)$add(-0.2)

    nir$subtract(red)$divide(nir$add(red))$rename("landsat8_ndvi")$
      set("date", d$format("YYYY-MM-dd"))$
      copyProperties(img, ee$List(list("system:time_start")))
  }))

# ============================================================
# RUN EXPORTS
# ============================================================
tag <- "SYR"

export_ic_chunks_block(syria_chunks, tag, no2_daily,  no2_win$start,  end_excl_all, "s5p_no2_trop", scale_s5p)
export_ic_chunks_block(syria_chunks, tag, co_daily,   co_win$start,   end_excl_all, "s5p_co",       scale_s5p)
export_ic_chunks_block(syria_chunks, tag, so2_daily,  so2_win$start,  end_excl_all, "s5p_so2",      scale_s5p)
export_ic_chunks_block(syria_chunks, tag, o3_daily,   o3_win$start,   end_excl_all, "s5p_o3",       scale_s5p)
export_ic_chunks_block(syria_chunks, tag, ch4_daily,  ch4_win$start,  end_excl_all, "s5p_ch4",      scale_s5p)
export_ic_chunks_block(syria_chunks, tag, hcho_daily, hcho_win$start, end_excl_all, "s5p_hcho",     scale_s5p)

export_ic_chunks_block(syria_chunks, tag, ghap_daily, ghap_start, ghap_end, "ghap_pm25", scale_ghap)

export_ic_chunks_block(syria_chunks, tag, pm25proxy_daily, merra_start, merra_end, "merra_pm25proxy", scale_merra)
export_ic_chunks_block(syria_chunks, tag, bc_daily,        merra_start, merra_end, "merra_bc",        scale_merra)
export_ic_chunks_block(syria_chunks, tag, oc_daily,        merra_start, merra_end, "merra_oc",        scale_merra)
export_ic_chunks_block(syria_chunks, tag, so4_daily,       merra_start, merra_end, "merra_so4",       scale_merra)
export_ic_chunks_block(syria_chunks, tag, dust25_daily,    merra_start, merra_end, "merra_dust25",    scale_merra)

export_ic_chunks_block(syria_chunks, tag, era_target_ic, era_target_start, era_target_end, "era5daily_raw",  scale_era)
export_ic_chunks_block(syria_chunks, tag, era_base_ic,   era_base_start,   era_base_end,   "era5daily_base", scale_era)

export_ic_chunks_block(syria_chunks, tag, modis_ndvi_16d, modis_start,   modis_end,   "modis16d_ndvi", scale_modis)
export_ic_chunks_block(syria_chunks, tag, landsat8_ndvi,  landsat_start, landsat_end, "landsat8_ndvi",  scale_l8)

message("All export tasks started. Check Tasks tab + Google Drive folder: ", drive_folder)

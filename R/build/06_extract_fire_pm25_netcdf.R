# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# AREA-WEIGHTED daily polygon means from NetCDF PM2.5
# GFED + QFED fire PM2.5, 2011–2023
# Province + District + Subdistrict
# Outputs written to: <DATA_ROOT>/Syria
# ============================================================

library(sf)
library(raster)
library(exactextractr)
library(data.table)

# ---------------------------
# PATHS
# ---------------------------
out_dir <- file.path(DATA_ROOT, "/Syria")
shp_dir <- file.path(DATA_ROOT, "/Syria_shp.shp")

dir_gfed <- file.path(DATA_ROOT, "/Fire/GFED")
dir_qfed <- file.path(DATA_ROOT, "/Fire/QFED")

years_keep <- 2011:2023

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ---------------------------
# ADMIN LEVEL CONFIG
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

missing_shps <- vapply(admin_specs, function(x) !file.exists(x$shp), logical(1))
if (any(missing_shps)) {
  stop(
    "Missing shapefiles:\n",
    paste(vapply(admin_specs[missing_shps], `[[`, character(1), "shp"), collapse = "\n")
  )
}

# ---------------------------
# HELPERS
# ---------------------------
prep_polys <- function(spec, admin_level) {
  x <- st_read(spec$shp, quiet = TRUE) |>
    st_make_valid() |>
    st_transform(4326)

  if (!spec$code_col %in% names(x)) stop("Missing code column: ", spec$code_col)
  if (!spec$name_col %in% names(x)) stop("Missing name column: ", spec$name_col)

  x$admin_level <- admin_level
  x$zone_code <- as.character(x[[spec$code_col]])
  x$zone_name <- as.character(x[[spec$name_col]])

  # stable unique ID
  x$zone_uid <- paste0(
    toupper(substr(admin_level, 1, 3)),
    "_",
    ifelse(
      is.na(x$zone_code) | x$zone_code == "",
      sprintf("%04d", seq_len(nrow(x))),
      x$zone_code
    )
  )

  # readable label
  x$zone_id <- ifelse(
    is.na(x$zone_name) | x$zone_name == "",
    x$zone_code,
    x$zone_name
  )

  x
}

open_pm25 <- function(nc_path) {
  r <- brick(nc_path, varname = "PM25")

  if (!is.na(xmax(extent(r))) && xmax(extent(r)) > 180) {
    r <- rotate(r)
  }

  crs(r) <- sp::CRS("+proj=longlat +datum=WGS84 +no_defs")
  r
}

dates_for_stack <- function(year, n_layers) {
  seq.Date(as.Date(sprintf("%d-01-01", year)), by = "day", length.out = n_layers)
}

extract_one_year <- function(nc_path, polys_sf, year, value_name) {
  message("Extracting ", value_name, ": ", basename(nc_path))

  r <- open_pm25(nc_path)

  w_m2 <- area(r[[1]]) * 1e6
  dates <- dates_for_stack(year, nlayers(r))

  stats <- exact_extract(
    r,
    polys_sf,
    "weighted_mean",
    weights = w_m2,
    append_cols = c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name")
  )

  dt <- as.data.table(stats)

  id_cols <- c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name")
  lyr_cols <- setdiff(names(dt), id_cols)

  if (length(lyr_cols) != nlayers(r)) {
    stop(
      "Unexpected number of layer columns.\n",
      "Expected: ", nlayers(r), " | Got: ", length(lyr_cols), "\n",
      "File: ", basename(nc_path)
    )
  }

  out <- melt(
    dt,
    id.vars = id_cols,
    measure.vars = lyr_cols,
    variable.name = "layer",
    value.name = value_name
  )

  out[, layer_idx := match(layer, lyr_cols)]
  setorder(out, zone_uid, layer_idx)

  n_zones <- uniqueN(out$zone_uid)

  if (nrow(out) != n_zones * length(dates)) {
    stop(
      "Row count mismatch after melt.\n",
      "Expected: ", n_zones * length(dates), " | Got: ", nrow(out)
    )
  }

  out[, date := rep(dates, times = n_zones)]
  out[, year := year]
  out[, c("layer", "layer_idx") := NULL]

  out[]
}

extract_source <- function(folder, pattern, polys_sf, value_name, years_keep) {
  files <- list.files(folder, pattern = pattern, full.names = TRUE)

  if (!length(files)) {
    stop("No files matched in: ", folder, "\nPattern: ", pattern)
  }

  yrs <- as.integer(gsub(".*(20[0-9][0-9]).*", "\\1", basename(files)))
  o <- order(yrs)

  files <- files[o]
  yrs <- yrs[o]

  keep <- yrs %in% years_keep
  files <- files[keep]
  yrs <- yrs[keep]

  if (!length(files)) {
    stop("No files in requested years for: ", folder)
  }

  rbindlist(
    lapply(seq_along(files), function(i) {
      extract_one_year(files[i], polys_sf, yrs[i], value_name)
    }),
    use.names = TRUE,
    fill = TRUE
  )
}

make_daily_fire <- function(polys_sf, years_keep = 2011:2023) {
  years_re <- paste0("(", paste(years_keep, collapse = "|"), ")")

  pat_gfed <- paste0("^", years_re, "gfedfirepm25\\.nc$")
  pat_qfed <- paste0("^", years_re, "qfedfirepm25\\.nc$")

  gfed <- extract_source(
    folder = dir_gfed,
    pattern = pat_gfed,
    polys_sf = polys_sf,
    value_name = "firepm25_gfed",
    years_keep = years_keep
  )

  qfed <- extract_source(
    folder = dir_qfed,
    pattern = pat_qfed,
    polys_sf = polys_sf,
    value_name = "firepm25_qfed",
    years_keep = years_keep
  )[
    , .(zone_uid, date, firepm25_qfed)
  ]

  setkey(gfed, zone_uid, date)
  setkey(qfed, zone_uid, date)

  out <- merge(gfed, qfed, by = c("zone_uid", "date"), all = TRUE)

  out[, firepm25_mean := rowMeans(
    .SD,
    na.rm = TRUE
  ), .SDcols = c("firepm25_gfed", "firepm25_qfed")]

  out[]
}

# ---------------------------
# RUN ALL ADMIN LEVELS
# ---------------------------
all_outputs <- list()

for (admin_level in names(admin_specs)) {
  message("\n==============================")
  message("Processing admin level: ", admin_level)
  message("==============================")

  polys <- prep_polys(admin_specs[[admin_level]], admin_level)

  fire_dt <- make_daily_fire(polys, years_keep = years_keep)

  setorder(fire_dt, zone_uid, date)

  # Save per admin level
  csv_out <- file.path(
    out_dir,
    paste0("syria_", admin_level, "_gfed_qfed_firepm25_2011_2023.csv")
  )

  rds_out <- file.path(
    out_dir,
    paste0("syria_", admin_level, "_gfed_qfed_firepm25_2011_2023.rds")
  )

  rdata_out <- file.path(
    out_dir,
    paste0("syria_", admin_level, "_gfed_qfed_firepm25_2011_2023.RData")
  )

  fwrite(fire_dt, csv_out)
  saveRDS(fire_dt, rds_out)

  syria_fire_daily <- fire_dt
  save(syria_fire_daily, file = rdata_out)

  all_outputs[[admin_level]] <- fire_dt

  message("Wrote: ", csv_out)
  message("Wrote: ", rds_out)
  message("Wrote: ", rdata_out)
}

# ---------------------------
# OPTIONAL COMBINED LONG FILE
# ---------------------------
syria_fire_all_admin <- rbindlist(all_outputs, use.names = TRUE, fill = TRUE)
setorder(syria_fire_all_admin, admin_level, zone_uid, date)

fwrite(
  syria_fire_all_admin,
  file.path(out_dir, "syria_all_admin_gfed_qfed_firepm25_2011_2023_long.csv")
)

saveRDS(
  syria_fire_all_admin,
  file.path(out_dir, "syria_all_admin_gfed_qfed_firepm25_2011_2023_long.rds")
)

save(
  syria_fire_all_admin,
  file = file.path(out_dir, "syria_all_admin_gfed_qfed_firepm25_2011_2023_long.RData")
)

message("\nDone. All outputs saved to: ", out_dir)

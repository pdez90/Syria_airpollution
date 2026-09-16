# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

# ============================================================
# SYRIA JOINED ADMIN PANELS
# Sentinel-5P + Active Fire + Wildfire Smoke PM2.5 +
# PM2.5 + Annual NO2 + Daily NO2 + Ozone
#
# Province, District, Subdistrict
#
# Outputs:
#   <DATA_ROOT>/Syria/joined_admin_panels/
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(lubridate)
  library(stringr)
})

out_dir <- file.path(DATA_ROOT, "/Syria")
join_dir <- file.path(out_dir, "joined_admin_panels")
dir.create(join_dir, showWarnings = FALSE, recursive = TRUE)

admin_levels <- c("province", "district", "subdistrict")

# ---------------------------
# Helpers
# ---------------------------

clean_col <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("_+$", "", x)
  x <- gsub("^_+", "", x)
  x
}

clean_sentinel_value <- function(value, dataset) {
  value <- as.numeric(value)
  value[value <= -9990] <- NA_real_
  value[str_detect(dataset, "S5P") & value < 0] <- NA_real_
  value[dataset == "S5P_CH4"  & (value < 1500 | value > 2200)] <- NA_real_
  value[dataset == "S5P_CO"   & value > 0.2] <- NA_real_
  value[dataset == "S5P_NO2"  & value > 0.01] <- NA_real_
  value[dataset == "S5P_SO2"  & value > 0.01] <- NA_real_
  value[dataset == "S5P_HCHO" & value > 0.01] <- NA_real_
  value[dataset == "S5P_O3"   & value > 0.5] <- NA_real_
  value
}

standardize_keys <- function(dt, adm_level = NA_character_) {
  dt <- as.data.table(dt)

  if (!"admin_level" %in% names(dt)) dt[, admin_level := adm_level]
  dt[, admin_level := as.character(admin_level)]

  if ("date" %in% names(dt)) dt[, date := as.Date(date)]

  if (!"zone_uid" %in% names(dt)) {
    if ("zone_id" %in% names(dt)) {
      dt[, zone_uid := as.character(zone_id)]
    } else if ("zone_code" %in% names(dt)) {
      dt[, zone_uid := as.character(zone_code)]
    } else {
      stop("No zone_uid, zone_id, or zone_code found.")
    }
  }

  if (!"zone_id" %in% names(dt)) dt[, zone_id := zone_uid]
  if (!"zone_code" %in% names(dt)) dt[, zone_code := NA_character_]
  if (!"zone_name" %in% names(dt)) dt[, zone_name := NA_character_]

  dt[, zone_uid := as.character(zone_uid)]
  dt[, zone_id := as.character(zone_id)]
  dt[, zone_code := as.character(zone_code)]
  dt[, zone_name := as.character(zone_name)]

  dt[]
}

make_metadata <- function(...) {
  dts <- list(...)
  dts <- dts[!vapply(dts, is.null, logical(1))]
  dts <- dts[vapply(dts, nrow, integer(1)) > 0]

  if (length(dts) == 0) return(data.table())

  meta <- rbindlist(
    lapply(dts, function(x) {
      x <- as.data.table(x)
      keep <- intersect(
        c("admin_level", "zone_uid", "zone_id", "zone_code", "zone_name"),
        names(x)
      )
      unique(x[, ..keep])
    }),
    use.names = TRUE,
    fill = TRUE
  )

  meta <- meta[
    ,
    .(
      zone_id = na.omit(zone_id)[1],
      zone_code = na.omit(zone_code)[1],
      zone_name = na.omit(zone_name)[1]
    ),
    by = .(admin_level, zone_uid)
  ]

  meta[, zone_label := fifelse(!is.na(zone_name) & zone_name != "", zone_name, zone_uid)]
  meta[]
}

safe_merge <- function(x, y, by) {
  if (is.null(y) || nrow(y) == 0) return(x)

  dup_cols <- intersect(setdiff(names(y), by), names(x))

  if (length(dup_cols) > 0) {
    y <- y[, setdiff(names(y), dup_cols), with = FALSE]
  }

  merge(x, y, by = by, all.x = TRUE)
}

safe_fread <- function(path) {
  if (!file.exists(path)) {
    warning("Missing file: ", path)
    return(data.table())
  }
  if (file.size(path) == 0) {
    warning("Empty file: ", path)
    return(data.table())
  }
  fread(path)
}

drop_meta_cols <- function(dt, extra = character()) {
  if (is.null(dt) || nrow(dt) == 0) return(dt)

  drop <- intersect(
    c(
      "zone_id", "zone_code", "zone_name",
      "month_date", "month_num",
      "no2_orientation", "ozone_orientation",
      extra
    ),
    names(dt)
  )

  unique(dt[, setdiff(names(dt), drop), with = FALSE])
}

# ---------------------------
# Load shared inputs
# ---------------------------

sentinel_fire_all <- readRDS(file.path(out_dir, "syria_all_sentinel_fire_daily.rds"))
sentinel_fire_all <- as.data.table(sentinel_fire_all)
sentinel_fire_all[, date := as.Date(date)]

pm_monthly_all <- safe_fread(file.path(out_dir, "syria_all_admin_pm25_monthly_long.csv"))
pm_annual_all  <- safe_fread(file.path(out_dir, "syria_all_admin_pm25_annual_long.csv"))

# Existing annual NO2 product from earlier workflow
no2_annual_all <- safe_fread(file.path(out_dir, "syria_all_admin_no2_annual_long.csv"))

# New global daily NO2-derived products
no2_daily_all <- safe_fread(file.path(out_dir, "syria_all_admin_no2_daily_2007_2022.csv"))
no2_monthly_all <- safe_fread(file.path(out_dir, "syria_all_admin_no2_monthly_2007_2022.csv"))
no2_annual_daily_all <- safe_fread(file.path(out_dir, "syria_all_admin_no2_annual_2007_2022.csv"))

# New ozone products
ozone_daily_all <- safe_fread(file.path(out_dir, "syria_all_admin_ozone_daily_2013_2022.csv"))
ozone_monthly_all <- safe_fread(file.path(out_dir, "syria_all_admin_ozone_monthly_2013_2022.csv"))
ozone_summer_all <- safe_fread(file.path(out_dir, "syria_all_admin_ozone_summer_yearly_2013_2022.csv"))
ozone_annual_all <- safe_fread(file.path(out_dir, "syria_all_admin_ozone_annual_2013_2022.csv"))

# ---------------------------
# Standardize shared inputs
# ---------------------------

pm_monthly_all <- standardize_keys(pm_monthly_all)
pm_annual_all  <- standardize_keys(pm_annual_all)
# Annual 1-km NO2 GeoTIFF product is optional (absent after the 2026-09 data recovery)
if (is.null(no2_annual_all) || nrow(no2_annual_all) == 0) {
  no2_annual_all <- data.table(admin_level = character(), zone_uid = character(),
                               year = integer(), no2 = numeric())
} else {
  no2_annual_all <- standardize_keys(no2_annual_all)
}

no2_daily_all <- standardize_keys(no2_daily_all)
no2_monthly_all <- standardize_keys(no2_monthly_all)
no2_annual_daily_all <- standardize_keys(no2_annual_daily_all)

ozone_daily_all <- standardize_keys(ozone_daily_all)
ozone_monthly_all <- standardize_keys(ozone_monthly_all)
ozone_summer_all <- standardize_keys(ozone_summer_all)
ozone_annual_all <- standardize_keys(ozone_annual_all)

pm_monthly_all[, `:=`(
  year = as.integer(year),
  month = as.integer(month),
  month_date = as.Date(sprintf("%04d-%02d-01", year, month))
)]

pm_annual_all[, year := as.integer(year)]
if (nrow(no2_annual_all) > 0) no2_annual_all[, year := as.integer(year)]

if (nrow(no2_daily_all) > 0) {
  no2_daily_all[, date := as.Date(date)]
  if ("no2" %in% names(no2_daily_all)) {
    setnames(no2_daily_all, "no2", "global_no2_daily")
  }
}

if (nrow(no2_monthly_all) > 0) {
  no2_monthly_all[, year := as.integer(year)]
  if ("month_num" %in% names(no2_monthly_all)) {
    no2_monthly_all[, month := as.integer(month_num)]
  } else if ("month" %in% names(no2_monthly_all)) {
    no2_monthly_all[, month := as.integer(month)]
  }
}

if (nrow(no2_annual_daily_all) > 0) {
  no2_annual_daily_all[, year := as.integer(year)]
}

if (nrow(ozone_daily_all) > 0) {
  ozone_daily_all[, date := as.Date(date)]
  if ("ozone" %in% names(ozone_daily_all)) {
    setnames(ozone_daily_all, "ozone", "ozone_daily")
  }
}

if (nrow(ozone_monthly_all) > 0) {
  ozone_monthly_all[, year := as.integer(year)]
  if ("month_num" %in% names(ozone_monthly_all)) {
    ozone_monthly_all[, month := as.integer(month_num)]
  } else if ("month" %in% names(ozone_monthly_all)) {
    ozone_monthly_all[, month := as.integer(month)]
  }
}

if (nrow(ozone_summer_all) > 0) {
  ozone_summer_all[, year := as.integer(year)]
}

if (nrow(ozone_annual_all) > 0) {
  ozone_annual_all[, year := as.integer(year)]
}

# ---------------------------
# Main function
# ---------------------------

build_joined_admin <- function(adm) {

  message("Joining admin level: ", adm)

  # ---------------------------
  # Sentinel-5P daily
  # ---------------------------

  s5p <- copy(sentinel_fire_all[
    admin_level == adm & str_detect(dataset, "^S5P")
  ])

  if (nrow(s5p) > 0) {
    s5p <- standardize_keys(s5p, adm)
    s5p[, value_clean := clean_sentinel_value(value, dataset)]
    s5p[, variable := paste0("sentinel_", clean_col(dataset))]

    s5p_wide <- dcast(
      s5p[
        ,
        .(value = mean(value_clean, na.rm = TRUE)),
        by = .(admin_level, zone_uid, date, variable)
      ][is.nan(value), value := NA_real_],
      admin_level + zone_uid + date ~ variable,
      value.var = "value"
    )
  } else {
    s5p_wide <- data.table()
  }

  # ---------------------------
  # Active fire daily
  # ---------------------------

  fire_cols <- intersect(
    c("fire_count_all", "frp_sum_all", "fire_count_highconf", "frp_sum_highconf"),
    names(sentinel_fire_all)
  )

  active_fire <- copy(sentinel_fire_all[
    admin_level == adm & str_detect(dataset, "MODIS|VIIRS")
  ])

  if (nrow(active_fire) > 0 && length(fire_cols) > 0) {
    active_fire <- standardize_keys(active_fire, adm)

    af_long <- melt(
      active_fire,
      id.vars = intersect(
        c("admin_level", "zone_uid", "date", "dataset"),
        names(active_fire)
      ),
      measure.vars = fire_cols,
      variable.name = "fire_metric",
      value.name = "value"
    )

    af_long[, value := as.numeric(value)]
    af_long[value < 0, value := NA_real_]
    af_long[, variable := paste0("activefire_", clean_col(dataset), "_", clean_col(fire_metric))]

    active_fire_wide <- dcast(
      af_long[
        ,
        .(value = sum(value, na.rm = TRUE)),
        by = .(admin_level, zone_uid, date, variable)
      ],
      admin_level + zone_uid + date ~ variable,
      value.var = "value"
    )
  } else {
    active_fire_wide <- data.table()
  }

  # ---------------------------
  # Wildfire smoke PM2.5 daily
  # ---------------------------

  smoke_file <- file.path(
    out_dir,
    paste0("syria_", adm, "_gfed_qfed_firepm25_2011_2023.csv")
  )

  if (file.exists(smoke_file)) {
    smoke <- fread(smoke_file)
    smoke <- standardize_keys(smoke, adm)
    smoke[, date := as.Date(date)]

    if (!"firepm25_mean" %in% names(smoke)) {
      smoke[, firepm25_mean := rowMeans(
        .SD,
        na.rm = TRUE
      ), .SDcols = intersect(c("firepm25_gfed", "firepm25_qfed"), names(smoke))]
      smoke[is.nan(firepm25_mean), firepm25_mean := NA_real_]
    }

    smoke_keep <- intersect(
      c("admin_level", "zone_uid", "date",
        "firepm25_gfed", "firepm25_qfed", "firepm25_mean"),
      names(smoke)
    )

    smoke_daily <- unique(smoke[, ..smoke_keep])

    old_smoke <- intersect(
      c("firepm25_gfed", "firepm25_qfed", "firepm25_mean"),
      names(smoke_daily)
    )

    setnames(
      smoke_daily,
      old = old_smoke,
      new = paste0("wildfire_smoke_", old_smoke)
    )
  } else {
    warning("Missing wildfire smoke file: ", smoke_file)
    smoke_daily <- data.table()
    smoke <- data.table()
  }

  # ---------------------------
  # Daily global NO2
  # ---------------------------

  no2_d <- copy(no2_daily_all[admin_level == adm])

  if (nrow(no2_d) > 0) {
    no2_d <- standardize_keys(no2_d, adm)

   no2_keep <- intersect(
  c("admin_level", "zone_uid", "date", "global_no2_daily"),
  names(no2_d)
)

    no2_daily <- unique(no2_d[, ..no2_keep])
  } else {
    no2_daily <- data.table()
  }

  # ---------------------------
  # Daily ozone
  # ---------------------------

  ozone_d <- copy(ozone_daily_all[admin_level == adm])

  if (nrow(ozone_d) > 0) {
    ozone_d <- standardize_keys(ozone_d, adm)

   ozone_keep <- intersect(
  c("admin_level", "zone_uid", "date", "ozone_daily"),
  names(ozone_d)
)

    ozone_daily <- unique(ozone_d[, ..ozone_keep])
  } else {
    ozone_daily <- data.table()
  }

  # ---------------------------
  # PM2.5 monthly
  # ---------------------------

  pm_m <- copy(pm_monthly_all[admin_level == adm])

  if (nrow(pm_m) > 0) {
    pm_m <- standardize_keys(pm_m, adm)

    if ("pm25" %in% names(pm_m)) {
      setnames(pm_m, "pm25", "pm25_monthly")
    }

    pm_m <- drop_meta_cols(pm_m, extra = "month_date")
  }

  # ---------------------------
  # PM2.5 annual
  # ---------------------------

  pm_a <- copy(pm_annual_all[admin_level == adm])

  if (nrow(pm_a) > 0) {
    pm_a <- standardize_keys(pm_a, adm)

    if ("pm25" %in% names(pm_a)) {
      setnames(pm_a, "pm25", "pm25_annual")
    }

    pm_a <- drop_meta_cols(pm_a)
  }

  # ---------------------------
  # Existing annual NO2 product
  # ---------------------------

  no2_a <- copy(no2_annual_all[admin_level == adm])

  if (nrow(no2_a) > 0) {
    no2_a <- standardize_keys(no2_a, adm)

    if ("no2" %in% names(no2_a)) {
      setnames(no2_a, "no2", "no2_annual")
    }

    no2_a <- drop_meta_cols(no2_a)
  }

  # ---------------------------
  # Daily NO2 monthly / annual summaries
  # ---------------------------

  no2_m <- copy(no2_monthly_all[admin_level == adm])

  if (nrow(no2_m) > 0) {
    no2_m <- standardize_keys(no2_m, adm)
    no2_m <- drop_meta_cols(no2_m, extra = c("month_date", "month_num"))
  }

  no2_a_daily <- copy(no2_annual_daily_all[admin_level == adm])

  if (nrow(no2_a_daily) > 0) {
    no2_a_daily <- standardize_keys(no2_a_daily, adm)

    rename_no2_annual_cols <- intersect(
      c("no2_annual_mean", "no2_annual_median", "no2_annual_p95",
        "no2_annual_max", "n_days_no2_annual"),
      names(no2_a_daily)
    )

    if (length(rename_no2_annual_cols) > 0) {
      setnames(
        no2_a_daily,
        old = rename_no2_annual_cols,
        new = paste0("global_daily_", rename_no2_annual_cols)
      )
    }

    no2_a_daily <- drop_meta_cols(no2_a_daily)
  }

  # ---------------------------
  # Ozone monthly / summer / annual summaries
  # ---------------------------

  ozone_m <- copy(ozone_monthly_all[admin_level == adm])

  if (nrow(ozone_m) > 0) {
    ozone_m <- standardize_keys(ozone_m, adm)
    ozone_m <- drop_meta_cols(ozone_m, extra = c("month_date", "month_num"))
  }

  ozone_s <- copy(ozone_summer_all[admin_level == adm])

  if (nrow(ozone_s) > 0) {
    ozone_s <- standardize_keys(ozone_s, adm)
    ozone_s <- drop_meta_cols(ozone_s)
  }

  ozone_a <- copy(ozone_annual_all[admin_level == adm])

  if (nrow(ozone_a) > 0) {
    ozone_a <- standardize_keys(ozone_a, adm)
    ozone_a <- drop_meta_cols(ozone_a)
  }

  # ---------------------------
  # Daily joined panel
  # ---------------------------

  daily_keys <- rbindlist(
    list(
      s5p_wide[, .(admin_level, zone_uid, date)],
      active_fire_wide[, .(admin_level, zone_uid, date)],
      smoke_daily[, .(admin_level, zone_uid, date)],
      no2_daily[, .(admin_level, zone_uid, date)],
      ozone_daily[, .(admin_level, zone_uid, date)]
    ),
    use.names = TRUE,
    fill = TRUE
  )

  daily_keys <- unique(daily_keys[!is.na(date)])

  daily <- copy(daily_keys)

  daily <- safe_merge(daily, s5p_wide, by = c("admin_level", "zone_uid", "date"))
  daily <- safe_merge(daily, active_fire_wide, by = c("admin_level", "zone_uid", "date"))
  daily <- safe_merge(daily, smoke_daily, by = c("admin_level", "zone_uid", "date"))
  daily <- safe_merge(daily, no2_daily, by = c("admin_level", "zone_uid", "date"))
  daily <- safe_merge(daily, ozone_daily, by = c("admin_level", "zone_uid", "date"))

  daily[, `:=`(
    year = year(date),
    month = month(date)
  )]

  if (nrow(pm_m) > 0) {
    daily <- merge(
      daily,
      pm_m,
      by = c("admin_level", "zone_uid", "year", "month"),
      all.x = TRUE
    )
  }

  if (nrow(pm_a) > 0) {
    daily <- merge(
      daily,
      pm_a,
      by = c("admin_level", "zone_uid", "year"),
      all.x = TRUE
    )
  }

  if (nrow(no2_a) > 0) {
    daily <- merge(
      daily,
      no2_a,
      by = c("admin_level", "zone_uid", "year"),
      all.x = TRUE
    )
  }

  if (nrow(no2_m) > 0) {
    daily <- merge(
      daily,
      no2_m,
      by = c("admin_level", "zone_uid", "year", "month"),
      all.x = TRUE
    )
  }

  if (nrow(no2_a_daily) > 0) {
    daily <- merge(
      daily,
      no2_a_daily,
      by = c("admin_level", "zone_uid", "year"),
      all.x = TRUE
    )
  }

  if (nrow(ozone_m) > 0) {
    daily <- merge(
      daily,
      ozone_m,
      by = c("admin_level", "zone_uid", "year", "month"),
      all.x = TRUE
    )
  }

  if (nrow(ozone_s) > 0) {
    daily <- merge(
      daily,
      ozone_s,
      by = c("admin_level", "zone_uid", "year"),
      all.x = TRUE
    )
  }

  if (nrow(ozone_a) > 0) {
    daily <- merge(
      daily,
      ozone_a,
      by = c("admin_level", "zone_uid", "year"),
      all.x = TRUE
    )
  }

  meta <- make_metadata(
    s5p, active_fire, smoke,
    no2_d, ozone_d,
    pm_m, pm_a, no2_a,
    no2_m, no2_a_daily,
    ozone_m, ozone_s, ozone_a
  )

  if (nrow(meta) > 0) {
    daily <- merge(
      meta,
      daily,
      by = c("admin_level", "zone_uid"),
      all.y = TRUE
    )
  }

  setorder(daily, zone_uid, date)

  fwrite(
    daily,
    file.path(join_dir, paste0("syria_", adm, "_joined_daily_panel.csv"))
  )

  saveRDS(
    daily,
    file.path(join_dir, paste0("syria_", adm, "_joined_daily_panel.rds"))
  )

  # ---------------------------
  # Monthly joined panel
  # ---------------------------

  monthly_parts <- list()

  if (nrow(s5p_wide) > 0) {
    s5p_month <- copy(s5p_wide)
    s5p_month[, `:=`(year = year(date), month = month(date))]

    s5p_value_cols <- setdiff(
      names(s5p_month),
      c("admin_level", "zone_uid", "date", "year", "month")
    )

    s5p_month <- s5p_month[
      ,
      lapply(.SD, mean, na.rm = TRUE),
      by = .(admin_level, zone_uid, year, month),
      .SDcols = s5p_value_cols
    ]

    for (cc in s5p_value_cols) {
      s5p_month[is.nan(get(cc)), (cc) := NA_real_]
    }

    monthly_parts[[length(monthly_parts) + 1]] <- s5p_month
  }

  if (nrow(active_fire_wide) > 0) {
    af_month <- copy(active_fire_wide)
    af_month[, `:=`(year = year(date), month = month(date))]

    af_cols <- setdiff(
      names(af_month),
      c("admin_level", "zone_uid", "date", "year", "month")
    )

    af_month <- af_month[
      ,
      lapply(.SD, sum, na.rm = TRUE),
      by = .(admin_level, zone_uid, year, month),
      .SDcols = af_cols
    ]

    monthly_parts[[length(monthly_parts) + 1]] <- af_month
  }

  if (nrow(smoke_daily) > 0) {
    smoke_month <- copy(smoke_daily)
    smoke_month[, `:=`(year = year(date), month = month(date))]

    smoke_cols <- setdiff(
      names(smoke_month),
      c("admin_level", "zone_uid", "date", "year", "month")
    )

    smoke_month <- smoke_month[
      ,
      lapply(.SD, mean, na.rm = TRUE),
      by = .(admin_level, zone_uid, year, month),
      .SDcols = smoke_cols
    ]

    for (cc in smoke_cols) {
      smoke_month[is.nan(get(cc)), (cc) := NA_real_]
    }

    monthly_parts[[length(monthly_parts) + 1]] <- smoke_month
  }

  if (nrow(no2_m) > 0) {
    monthly_parts[[length(monthly_parts) + 1]] <- no2_m
  }

  if (nrow(ozone_m) > 0) {
    monthly_parts[[length(monthly_parts) + 1]] <- ozone_m
  }

  if (length(monthly_parts) > 0) {
    month_keys <- unique(rbindlist(
      lapply(monthly_parts, function(x) {
        x[, .(admin_level, zone_uid, year, month)]
      }),
      use.names = TRUE,
      fill = TRUE
    ))

    monthly <- copy(month_keys)

    for (part in monthly_parts) {
      monthly <- merge(
        monthly,
        part,
        by = c("admin_level", "zone_uid", "year", "month"),
        all.x = TRUE
      )
    }
  } else {
    monthly <- data.table()
  }

  if (nrow(monthly) > 0) {
    if (nrow(pm_m) > 0) {
      monthly <- merge(
        monthly,
        pm_m,
        by = c("admin_level", "zone_uid", "year", "month"),
        all.x = TRUE
      )
    }

    if (nrow(pm_a) > 0) {
      monthly <- merge(
        monthly,
        pm_a,
        by = c("admin_level", "zone_uid", "year"),
        all.x = TRUE
      )
    }

    if (nrow(no2_a) > 0) {
      monthly <- merge(
        monthly,
        no2_a,
        by = c("admin_level", "zone_uid", "year"),
        all.x = TRUE
      )
    }

    if (nrow(no2_a_daily) > 0) {
      monthly <- merge(
        monthly,
        no2_a_daily,
        by = c("admin_level", "zone_uid", "year"),
        all.x = TRUE
      )
    }

    if (nrow(ozone_s) > 0) {
      monthly <- merge(
        monthly,
        ozone_s,
        by = c("admin_level", "zone_uid", "year"),
        all.x = TRUE
      )
    }

    if (nrow(ozone_a) > 0) {
      monthly <- merge(
        monthly,
        ozone_a,
        by = c("admin_level", "zone_uid", "year"),
        all.x = TRUE
      )
    }

    monthly[, month_date := as.Date(sprintf("%04d-%02d-01", year, month))]

    if (nrow(meta) > 0) {
      monthly <- merge(
        meta,
        monthly,
        by = c("admin_level", "zone_uid"),
        all.y = TRUE
      )
    }

    setorder(monthly, zone_uid, year, month)
  }

  fwrite(
    monthly,
    file.path(join_dir, paste0("syria_", adm, "_joined_monthly_panel.csv"))
  )

  saveRDS(
    monthly,
    file.path(join_dir, paste0("syria_", adm, "_joined_monthly_panel.rds"))
  )

  message("Saved daily and monthly joined files for: ", adm)

  invisible(list(daily = daily, monthly = monthly))
}

# ---------------------------
# Run all admin levels
# ---------------------------

joined_objects <- list()

for (adm in admin_levels) {
  joined_objects[[adm]] <- build_joined_admin(adm)
}

save(
  joined_objects,
  file = file.path(join_dir, "syria_all_admin_joined_panels.RData")
)

message("Done. Joined files saved to: ", join_dir)

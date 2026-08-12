# ------------------------------------------------------------
# Configuration is read from environment variables (~/.Renviron;
# see .Renviron.example in the repo root). Defaults reproduce the
# original folder layout under ~/Downloads.
# ------------------------------------------------------------
DATA_ROOT   <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
GDRIVE_ROOT <- Sys.getenv("GDRIVE_ROOT",     unset = path.expand("~/Google Drive/My Drive"))

library(data.table)

in_dir <- file.path(DATA_ROOT, "/Syria_downloads")

files <- list.files(
  in_dir,
  pattern = "^syria_daily_.+_[0-9]{4}(_.*)?\\.csv$",
  full.names = TRUE
)
stopifnot(length(files) > 0)

parse_meta <- function(path) {
  base <- basename(path)
  core <- sub("^syria_daily_", "", sub("\\.csv$", "", base))
  year <- as.integer(sub(".*_([0-9]{4})(?:_.*)?$", "\\1", core))
  pollutant <- sub("_[0-9]{4}(?:_.*)?$", "", core)
  list(pollutant = pollutant, year = year)
}

# Choose the value column robustly
pick_value_col <- function(dt) {
  nms <- names(dt)

  # 1) Prefer explicit 'value'
  if ("value" %in% nms) return("value")

  # 2) Common alternative names (if any)
  cand <- intersect(nms, c("pm25_ghap","pm25_proxy","pm25","no2","so2","o3","co","ch4","hcho"))
  if (length(cand) == 1) return(cand)

  # 3) If exactly one numeric-looking column besides known id columns, use it
  id_cols <- c("zone_id","date","system:index",".geo","latitude","longitude")
  other <- setdiff(nms, id_cols)

  # Try coercing to numeric; count non-NA
  score <- sapply(other, function(v) {
    suppressWarnings(sum(!is.na(as.numeric(dt[[v]]))))
  })

  # Keep columns with at least some numeric content
  good <- names(score)[score > 0]

  if (length(good) == 1) return(good)

  # If multiple numeric columns, pick the one with the most numeric entries
  if (length(good) > 1) return(good[which.max(score[good])])

  # Nothing usable
  return(NA_character_)
}

bad_files <- character(0)

dt_list <- lapply(files, function(f) {
  meta <- parse_meta(f)
  x <- fread(f, showProgress = FALSE)
  setnames(x, tolower(names(x)))

  # Require at least zone_id and date
  need_min <- c("zone_id", "date")
  if (!all(need_min %in% names(x))) {
    bad_files <<- c(bad_files, paste0("Missing zone_id/date: ", basename(f)))
    return(NULL)
  }

  vcol <- pick_value_col(x)
  if (is.na(vcol)) {
    bad_files <<- c(bad_files, paste0("No value column found: ", basename(f),
                                      " | cols=", paste(names(x), collapse=",")))
    return(NULL)
  }

  x[, `:=`(
    zone_id   = as.character(zone_id),
    date      = as.IDate(date),
    value     = suppressWarnings(as.numeric(get(vcol))),
    pollutant = meta$pollutant,
    year_file = meta$year,
    source_file = basename(f)
  )]

  x[, .(zone_id, date, pollutant, value, year_file, source_file)]
})

dt_list <- Filter(Negate(is.null), dt_list)
stopifnot(length(dt_list) > 0)

panel_long <- rbindlist(dt_list, use.names = TRUE, fill = TRUE)

# De-duplicate if re-exported
panel_long <- panel_long[
  ,
  .(value = if (all(is.na(value))) NA_real_ else mean(value, na.rm = TRUE)),
  by = .(zone_id, date, pollutant)
]

setorder(panel_long, zone_id, date, pollutant)

# Save long
out_long_csv <- file.path(in_dir, "syria_panel_long_daily.csv")
out_long_rds <- file.path(in_dir, "syria_panel_long_daily.rds")
fwrite(panel_long, out_long_csv)
saveRDS(panel_long, out_long_rds)

# Wide
panel_wide <- dcast(panel_long, zone_id + date ~ pollutant, value.var = "value")
setorder(panel_wide, zone_id, date)

out_wide_csv <- file.path(in_dir, "syria_panel_wide_daily.csv")
out_wide_rds <- file.path(in_dir, "syria_panel_wide_daily.rds")
fwrite(panel_wide, out_wide_csv)
saveRDS(panel_wide, out_wide_rds)

cat("Wrote:\n", out_long_csv, "\n", out_wide_csv, "\n")

if (length(bad_files)) {
  cat("\nSome files could not be parsed:\n")
  cat(paste0(" - ", bad_files), sep = "\n")
  cat("\n\nTip: open one of these CSVs and tell me the column names; we can add it to the picker.\n")
}

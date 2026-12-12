# ============================================================
# 06_district_area_stats.R — district (admin-2) area statistics
# Reproduces the numbers quoted in main text Section 2.3 and
# Supplementary section S1.2 justifying the district-level analysis scale.
# Outputs: tables/district_area_stats.csv (per district) and a
# printed summary.
# ============================================================

# Sourcing: run from this folder (run_case_studies.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

suppressPackageStartupMessages({
  library(sf)
})

shp_path <- file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")
district_sf <- st_read(shp_path, quiet = TRUE)

name_col <- names(district_sf)[
  str_detect(names(district_sf), regex("admin2|name|zone", ignore_case = TRUE))
][1]

# Equal-area computation. UTM zone 37N was used for the figures
# quoted in the manuscript; s2 spherical areas (st_area on WGS84)
# agree to <1%. We report UTM 37N for exact reproducibility.
area_km2 <- as.numeric(st_area(st_transform(district_sf, 32637))) / 1e6

stats <- data.table(
  district = str_squish(as.character(district_sf[[name_col]])),
  area_km2 = round(area_km2, 1)
)
stats[, equiv_width_km := round(sqrt(area_km2), 1)]
setorder(stats, -area_km2)
fwrite(stats, file.path(tab_dir, "district_area_stats.csv"))

# Grid-cell area of the coarsest daily products (0.25 deg) at
# Syria's median latitude (~35 N): 27.8 km x 22.8 km = ~634 km2.
# Section S1.2 of the Supplementary Material quotes 634 km2.
cell_km2 <- (111.32 * 0.25) * (111.32 * cos(35 * pi / 180) * 0.25)

summary_stats <- c(
  n_districts        = nrow(stats),
  median_area_km2    = round(median(stats$area_km2)),
  iqr_lo_km2         = round(quantile(stats$area_km2, 0.25)),
  iqr_hi_km2         = round(quantile(stats$area_km2, 0.75)),
  min_area_km2       = round(min(stats$area_km2)),
  max_area_km2       = round(max(stats$area_km2)),
  median_width_km    = round(median(stats$equiv_width_km)),
  cell_area_km2_35N  = round(cell_km2),
  pct_districts_gt_one_cell = round(100 * mean(stats$area_km2 > cell_km2)),
  median_1km_pixels_per_district = round(median(stats$area_km2))
)
print(summary_stats)

# Manuscript cross-check (Section 2.3 / SI 2.2):
#   62 districts; median 1,287 km2; IQR 573-3,052; range 96-30,801;
#   median equivalent width ~36 km; ~66% of districts exceed one
#   0.25-degree cell; ~a thousand 1-km PM2.5 pixels per district.
message("District area stats written to ",
        file.path(tab_dir, "district_area_stats.csv"))

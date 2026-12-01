# ============================================================
# 13_resolution_figure.R — what the 0.01-0.25 degree products look like
# against Syrian districts (Reviewer 2, Supporting Material, section S1.6).
#
#   A  All 62 districts with the 0.25-degree grid of HSTCM-NO2 / fire PM2.5;
#      districts smaller than one 0.25-degree cell are shaded.
#   B-D  Damascus area (Damascus, Darayya and neighbouring districts):
#      the same day/month in ACAG PM2.5 (0.01 deg), surface O3 (0.1 deg) and
#      HSTCM NO2 (0.25 deg), with district boundaries on top.
#
# Inputs: one ACAG month, one O3 day and one HSTCM-NO2 year file
#   (dates set below; files as used by R/build/).
# Output: <fig_dir>/Figure_S11_product_resolution.png/.pdf
#         <tab_dir>/district_vs_grid_cells.csv
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")
suppressPackageStartupMessages({ library(sf); library(terra) })
sf_use_s2(FALSE)

data_root <- Sys.getenv("SYRIA_DATA_ROOT", unset = dirname(syria_dir))
show_month <- as.Date(Sys.getenv("RES_FIG_MONTH", "2014-02-01"))   # ACAG month
show_day   <- as.Date(Sys.getenv("RES_FIG_DAY",   "2014-02-10"))   # NO2 day (Homs evacuation truce)
o3_day     <- as.Date(Sys.getenv("RES_FIG_O3_DAY", "2014-02-10"))  # O3 day (O3 record starts 2013)

adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
adm2 <- adm2[, c("adm2_name", "area_sqkm")]
zoom <- st_bbox(c(xmin = 35.85, xmax = 36.75, ymin = 33.15, ymax = 33.85), crs = st_crs(4326))

# ---- rasters ----
pm <- rast(file.path(data_root, "Monthly_PM_global",
                     sprintf("V5GL06.HybridPM25.Global.%s-%s.nc", format(show_month, "%Y%m"), format(show_month, "%Y%m"))))
no2_all <- rast(file.path(data_root, "GlobalNO2daily2007_2022", paste0(format(show_day, "%Y"), ".nc")))
no2 <- no2_all[[which(as.Date(time(no2_all)) == show_day)]]
read_o3 <- function(f) {               # O3 files are read via ncdf4, as in R/build/08_extract_ozone.R
  nc <- ncdf4::nc_open(f); on.exit(ncdf4::nc_close(nc))
  lat <- ncdf4::ncvar_get(nc, "latitude"); lon <- ncdf4::ncvar_get(nc, "longitude")
  v <- ncdf4::ncvar_get(nc, "O3"); if (lat[1] < lat[length(lat)]) { v <- v[rev(seq_along(lat)), ]; lat <- rev(lat) }
  dx <- abs(diff(lon[1:2])) / 2; dy <- abs(diff(lat[1:2])) / 2
  rast(v, extent = ext(min(lon) - dx, max(lon) + dx, min(lat) - dy, max(lat) + dy), crs = "EPSG:4326")
}
o3_file <- file.path(data_root, "SchoolDistricts", "ozone", sprintf("ozone-%s.nc", format(o3_day, "%Y%m%d")))
o3 <- if (file.exists(o3_file)) read_o3(o3_file) else NULL

# ---- district size relative to the grids ----
cell_km2 <- function(res_deg, lat) (res_deg * 111.32 * cos(lat * pi / 180)) * (res_deg * 110.57)
cent <- suppressWarnings(st_coordinates(st_centroid(adm2)))
adm2$cell025_km2 <- cell_km2(0.25, cent[, 2])
adm2$smaller_than_025 <- adm2$area_sqkm < adm2$cell025_km2
sizes <- as.data.table(st_drop_geometry(adm2))[, .(district = adm2_name, area_km2 = area_sqkm,
          cells_001 = round(area_sqkm / cell_km2(0.01, cent[, 2])), cells_01 = round(area_sqkm / cell_km2(0.1, cent[, 2]), 1),
          cells_025 = round(area_sqkm / cell025_km2, 2), smaller_than_025)]
fwrite(sizes, file.path(tab_dir, "district_vs_grid_cells.csv"))
message(sum(sizes$smaller_than_025), " of ", nrow(sizes), " districts are smaller than one 0.25-degree cell")

# ---- panel A: national, 0.25-degree grid ----
grid025 <- st_make_grid(st_as_sfc(st_bbox(c(xmin = 35.5, xmax = 42.5, ymin = 32, ymax = 37.5), crs = st_crs(4326))),
                        cellsize = 0.25, what = "polygons")
pA <- ggplot() +
  geom_sf(data = adm2, aes(fill = smaller_than_025), colour = "grey40", linewidth = 0.2) +
  geom_sf(data = grid025, fill = NA, colour = "#0072B2", linewidth = 0.1, alpha = 0.6) +
  geom_sf(data = st_as_sfc(zoom), fill = NA, colour = "black", linewidth = 0.5) +
  scale_fill_manual(values = c(`TRUE` = "#E69F00", `FALSE` = "grey95"),
                    labels = c(`TRUE` = "District smaller than one 0.25° cell", `FALSE` = "Larger district")) +
  coord_sf(xlim = c(35.6, 42.4), ylim = c(32.2, 37.4), expand = FALSE) +
  labs(title = "A  Districts and the 0.25° grid (HSTCM-NO2, fire-attributable PM2.5)", fill = NULL, x = NULL, y = NULL) +
  theme_pub(8, show_legend = TRUE)

# ---- panels B-D: Damascus area at native resolution ----
zoom_panel <- function(r, title, legend) {
  r <- crop(r, ext(zoom$xmin - 0.3, zoom$xmax + 0.3, zoom$ymin - 0.3, zoom$ymax + 0.3))
  df <- as.data.frame(r, xy = TRUE, na.rm = TRUE); names(df)[3] <- "value"
  res_xy <- res(r)
  lab <- st_point_on_surface(adm2[adm2$adm2_name %in% c("Damascus", "Darayya", "Qatana", "Rural Damascus"), ])
  ggplot() +
    geom_tile(data = df, aes(x, y, fill = value), width = res_xy[1], height = res_xy[2]) +
    geom_sf(data = adm2, fill = NA, colour = "white", linewidth = 0.5) +
    geom_sf(data = adm2[adm2$adm2_name %in% c("Damascus", "Darayya"), ], fill = NA, colour = "black", linewidth = 0.7) +
    geom_sf_text(data = lab, aes(label = adm2_name), size = 2.4, colour = "black", fontface = "bold") +
    scale_fill_viridis_c(option = "magma", name = legend) +
    coord_sf(xlim = c(zoom$xmin, zoom$xmax), ylim = c(zoom$ymin, zoom$ymax), expand = FALSE) +
    labs(title = title, x = NULL, y = NULL) +
    theme_pub(8, show_legend = TRUE) + theme(legend.position = "right", legend.title = element_text(size = 7))
}
pB <- zoom_panel(pm, paste0("B  ACAG PM2.5, 0.01°, ", format(show_month, "%b %Y")), "µg/m³")
pD <- zoom_panel(no2, paste0("D  HSTCM-NO2, 0.25°, ", format(show_day, "%d %b %Y")), "10^15\nmolec/cm²")
plots <- list(pB)
if (!is.null(o3)) plots <- c(plots, list(zoom_panel(o3, paste0("C  Surface O3 (MDA8), 0.1°, ", format(o3_day, "%d %b %Y")), "µg/m³")))
plots <- c(plots, list(pD))
fig <- pA / wrap_plots(plots, nrow = 1) + plot_layout(heights = c(1.25, 1))
save_plot(fig, "Figure_S11_product_resolution", width = 12, height = 10)

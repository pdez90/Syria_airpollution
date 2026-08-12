# ============================================================
# 05_maps.R — event maps from the FINAL 12-event definitions
#
#  Figure S6: event-month PM2.5 anomalies, acute events
#  Figure S7: process-window mean PM2.5 anomalies, long events
#  Figure 1 (event panel): all 12 event locations by pathway
#
# Replaces the older maps built from the superseded 14-event
# list. Requires: sf, ggrepel (plus config packages).
# Run AFTER 01_build_event_panels.R.
# ============================================================

# Sourcing: run from this folder (run_all.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

suppressPackageStartupMessages({
  library(sf)
  library(ggrepel)
})

acute_panel <- readRDS(file.path(panel_dir, "acute_panel.rds"))
long_panel  <- readRDS(file.path(panel_dir, "long_panel.rds"))

# ---------------- District shapefile ----------------
shp_path <- file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")
district_sf <- st_read(shp_path, quiet = TRUE)

name_candidates <- names(district_sf)[
  str_detect(names(district_sf), regex("admin2|name|zone", ignore_case = TRUE))
]
name_col <- name_candidates[1]
if (is.na(name_col)) stop("No district-name column found; columns: ",
                          paste(names(district_sf), collapse = ", "))
district_sf$zone_name <- str_squish(as.character(district_sf[[name_col]]))

# Normalized names so 'Deir-ez-Zor' matches 'Deir ez Zor', etc.
norm_name <- function(x) str_replace_all(tolower(x), "[^a-z0-9]+", "")
district_sf$zone_norm <- norm_name(district_sf$zone_name)

map_theme <- theme_void(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    plot.subtitle = element_text(size = 9),
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 8)
  )

anomaly_scale <- scale_fill_gradient2(
  low = "#2b8cbe", mid = "white", high = "#d95f0e", midpoint = 0,
  na.value = "grey92",
  name = expression(PM[2.5]~"anomaly ("*mu*g/m^3*")")
)

check_match <- function(dt, label) {
  bad <- dt[!norm_name(district) %in% district_sf$zone_norm, unique(district)]
  if (length(bad)) {
    fwrite(data.table(unmatched_district = bad),
           file.path(fig_dir, paste0("diagnostic_unmatched_", label, ".csv")))
    warning(label, ": unmatched districts (see diagnostics csv): ",
            paste(bad, collapse = "; "))
  }
}

# ============================================================
# FIGURE S6 — acute events: event-month anomalies
# ============================================================

acute_vals <- acute_panel[months_from_event == 0, .(
  anomaly = mean(pm25_anomaly, na.rm = TRUE)
), by = .(event_name, district, event_type, focal_month)]
acute_vals[, facet_label := paste0(event_name, "\n",
                                   format(focal_month, "%Y-%m"))]
check_match(acute_vals, "acute_map")

s6_sf <- rbindlist(lapply(seq_len(nrow(acute_vals)), function(i) {
  ev <- acute_vals[i]
  d <- as.data.table(district_sf)
  d[, facet_label := ev$facet_label]
  d[, fill_val := fifelse(zone_norm == norm_name(ev$district), ev$anomaly, NA_real_)]
  d
}), use.names = TRUE)
s6_sf <- st_as_sf(s6_sf)

p_s6 <- ggplot(s6_sf) +
  geom_sf(aes(fill = fill_val), color = "white", linewidth = 0.05) +
  facet_wrap(~ facet_label, ncol = 3) +
  anomaly_scale +
  labs(
    title = "Figure S6. Event-month PM2.5 anomalies: acute events",
    subtitle = "District-level PM2.5 anomaly in the focal event month, relative to the district-specific monthly climatology."
  ) +
  map_theme

save_plot(p_s6, "Figure_S6_map_acute_event_month_anomalies", width = 12, height = 5.5)

# ============================================================
# FIGURE S7 — long processes: process-window mean anomalies
# ============================================================

long_vals <- long_panel[process_period == "Process window", .(
  anomaly = mean(pm25_anomaly, na.rm = TRUE),
  win_start = min(month_date), win_end = max(month_date)
), by = .(event_name, district, event_type)]
long_vals[, facet_label := paste0(str_wrap(event_name, 28), "\n",
                                  format(win_start, "%Y-%m"), " to ",
                                  format(win_end, "%Y-%m"))]
check_match(long_vals, "long_map")

s7_sf <- rbindlist(lapply(seq_len(nrow(long_vals)), function(i) {
  ev <- long_vals[i]
  d <- as.data.table(district_sf)
  d[, facet_label := ev$facet_label]
  d[, fill_val := fifelse(zone_norm == norm_name(ev$district), ev$anomaly, NA_real_)]
  d
}), use.names = TRUE)
s7_sf <- st_as_sf(s7_sf)

p_s7 <- ggplot(s7_sf) +
  geom_sf(aes(fill = fill_val), color = "white", linewidth = 0.05) +
  facet_wrap(~ facet_label, ncol = 3) +
  anomaly_scale +
  labs(
    title = "Figure S7. Process-window mean PM2.5 anomalies: long-duration processes",
    subtitle = "District-level mean PM2.5 anomaly across each hypothesized process window, relative to the district-specific monthly climatology."
  ) +
  map_theme

save_plot(p_s7, "Figure_S7_map_long_process_window_anomalies", width = 12, height = 11)

# ============================================================
# EVENT-LOCATIONS MAP — all 12 events by pathway
# ============================================================

ev_loc <- copy(events)
ev_loc[, zone_norm := norm_name(district)]
ev_loc <- merge(ev_loc,
                as.data.table(district_sf)[, .(zone_norm, geometry)],
                by = "zone_norm", all.x = TRUE)
if (any(sapply(ev_loc$geometry, is.null))) {
  warning("Unmatched event districts: ",
          paste(ev_loc[sapply(geometry, is.null), event_name], collapse = "; "))
  ev_loc <- ev_loc[!sapply(geometry, is.null)]
}
ev_sf <- st_as_sf(ev_loc)
ev_pts <- st_centroid(ev_sf)
ev_coords <- cbind(as.data.table(st_drop_geometry(ev_pts)),
                   st_coordinates(ev_pts))
# Nudge overlapping points (multiple events in Homs district)
ev_coords[, n_here := .N, by = .(X, Y)]
ev_coords[, idx := seq_len(.N), by = .(X, Y)]
ev_coords[n_here > 1, `:=`(
  X = X + 0.12 * cos(2 * pi * idx / n_here),
  Y = Y + 0.12 * sin(2 * pi * idx / n_here)
)]

p_loc <- ggplot() +
  geom_sf(data = district_sf, fill = "grey95", color = "white", linewidth = 0.08) +
  geom_point(
    data = ev_coords,
    aes(X, Y, color = event_type, shape = analysis_type),
    size = 3, alpha = 0.95
  ) +
  scale_shape_manual(values = c(acute = 17, long = 16),
                     labels = c(acute = "Acute event", long = "Long-duration process"),
                     name = NULL) +
  scale_color_manual(values = event_cols, name = NULL) +
  geom_text_repel(
    data = ev_coords,
    aes(X, Y, label = str_wrap(event_name, 24), color = event_type),
    size = 2.6, lineheight = 0.9, show.legend = FALSE,
    max.overlaps = 20, box.padding = 0.4, min.segment.length = 0
  ) +
  labs(
    title = "Case-study event and process locations",
    subtitle = "All twelve case studies; triangles mark acute events, circles long-duration processes. Colors give the hypothesized emission pathway."
  ) +
  map_theme

save_plot(p_loc, "Figure_1_event_locations_final12", width = 10, height = 9)

message("Maps written to ", fig_dir)

# ============================================================
# FIGURE 4: TYPOLOGY OF AIR QUALITY-CONFLICT PATHWAYS
# + OPERATIONALIZATION OF THE TYPOLOGY AS A CLASSIFIER
#
# Companion to: "Understanding Air Pollution in Conflict
# Landscapes: Insights from the Syrian Civil War"
#
# Part 1 renders Figure 4 (2x2 typology) in ggplot2.
# Part 2 operationalizes the typology: given a district-month
#   panel of PM2.5 anomalies and standardized diagnostics
#   (FRP, active fires, fire PM2.5, NO2, SO2, CO), it assigns
#   each district-month an episodic signal and a structural
#   regime, whose combination locates it in the Figure 4 space.
# Part 3 summarizes event windows (Table S1 format) into
#   dominant quadrants.
#
# Expected panel columns (district-month):
#   zone_id   : district identifier
#   date      : first day of month (Date)
#   pm25      : monthly mean PM2.5 (ug/m3)          [ACAG]
#   pm25_anom : monthly anomaly vs district-calendar-month
#               climatology (ug/m3)                  [as in paper]
#   frp_z, firecount_z, firepm25_z : monthly z-scores within
#               each district series                 [MODIS/VIIRS, Hu et al.]
#   no2_z, so2_z, co_z : monthly z-scores within each district
#               series (OMI / HSTCM-NO2 / Sentinel-5P)
# Missing diagnostic columns are tolerated (treated as NA).
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(lubridate)
  library(zoo)
})

# ------------------------------------------------------------
# PART 1: FIGURE 4 (2x2 typology)
# ------------------------------------------------------------

typology <- data.table(
  direction = rep(c("Emissive", "Suppressive"), each = 2),
  duration  = rep(c("Episodic", "Structural"), times = 2),
  x = rep(c(1, 2), times = 2),
  y = rep(c(2, 1), each = 2),
  processes = c(
    "Bombardment & incendiary attacks\nUrban & refinery fires\nMunition strikes",
    "Displacement-receiving districts\nInformal oil production\nGenerator dependence",
    "Evacuations\nSudden depopulation",
    "Sieges & mobility restriction\nIndustrial shutdown\nEconomic collapse & depopulation"
  ),
  signature = c(
    "FRP / active-fire / fire-PM2.5 spikes\n(+1.7 to +2.1 SD); short SO2, CO excursions",
    "Sustained PM2.5 above climatology;\nelevated NO2 amplitude",
    "Abrupt negative PM2.5 anomaly\n(e.g., -8.5 ug/m3, Homs evacuation)",
    "Gradual PM2.5 decline below climatology;\nsuppressed fire activity; NO2 near seasonal floor"
  ),
  products = c(
    "FRP; active fires; fire PM2.5; SO2; CO",
    "Total PM2.5; NO2; CH4",
    "Total PM2.5",
    "Total PM2.5; fire products; NO2"
  )
)

fig4 <- ggplot(typology, aes(x, y)) +
  geom_tile(aes(fill = interaction(direction, duration)),
            width = 0.96, height = 0.96, alpha = 0.25, show.legend = FALSE) +
  geom_text(aes(y = y + 0.32, label = paste(direction, "x", duration)),
            fontface = "bold", size = 4) +
  geom_text(aes(y = y + 0.10, label = processes), size = 3.1, lineheight = 0.95) +
  geom_text(aes(y = y - 0.18, label = signature), size = 2.8,
            fontface = "italic", lineheight = 0.95, colour = "grey25") +
  geom_text(aes(y = y - 0.38, label = paste("Products:", products)),
            size = 2.7, colour = "grey40") +
  scale_fill_manual(values = c("#c23b22", "#d98e04", "#2e6f9e", "#4b3f72")) +
  scale_x_continuous(breaks = c(1, 2),
                     labels = c("Episodic\n(single-month spike / drop)",
                                "Structural\n(sustained, months-years)"),
                     expand = expansion(add = 0.55)) +
  scale_y_continuous(breaks = c(1, 2),
                     labels = c("Suppressive\n(emissions fall)",
                                "Emissive\n(emissions rise)"),
                     expand = expansion(add = 0.55)) +
  labs(x = "Temporal signature", y = "Effect on emissions",
       title = "Figure 4. Typology of links between air pollution and conflict processes",
       subtitle = paste("Conflict processes can occupy several cells simultaneously;",
                        "detection depends on the product family and the local baseline.")) +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(),
        axis.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold"))

# ggsave("figure4_typology.png", fig4, width = 10, height = 7, dpi = 300)

# ------------------------------------------------------------
# PART 2: OPERATIONALIZATION - district-month classifier
# ------------------------------------------------------------
# Thresholds follow the empirical signatures in the paper:
#   z_spike   : combustion spike threshold (acute fires peaked
#               at +1.7 to +2.1 SD; we default to 1.7)
#   drop_ugm3 : abrupt suppression threshold on the monthly
#               anomaly (Homs evacuation reached -8.5 ug/m3;
#               we default to -5)
#   run_len   : months a rolling-anomaly sign must persist to
#               count as a structural regime (default 6)
#   roll_thr  : magnitude the 12-month rolling anomaly must
#               exceed for a structural regime (ug/m3)

classify_conflict_signature <- function(panel,
                                        z_spike   = 1.7,
                                        drop_ugm3 = -5,
                                        run_len   = 6,
                                        roll_thr  = 1) {
  dt <- as.data.table(panel)
  setorder(dt, zone_id, date)

  diag_fire <- intersect(c("frp_z", "firecount_z", "firepm25_z"), names(dt))
  diag_gas  <- intersect(c("no2_z", "so2_z", "co_z"),             names(dt))
  stopifnot(all(c("zone_id", "date", "pm25_anom") %in% names(dt)))

  row_max <- function(cols) {
    if (!length(cols)) return(rep(NA_real_, nrow(dt)))
    do.call(pmax, c(dt[, ..cols], na.rm = TRUE))
  }
  dt[, fire_max_z := row_max(diag_fire)]
  dt[, gas_max_z  := row_max(diag_gas)]

  # 12-month centered rolling mean anomaly (as in Figure 3)
  dt[, roll12 := zoo::rollapply(pm25_anom, 12, mean, na.rm = TRUE,
                                fill = NA, align = "center"), by = zone_id]

  # --- Dimension 1: episodic signal in the focal month ---
  dt[, episodic := fifelse(
        fire_max_z >= z_spike | gas_max_z >= z_spike, "emissive_spike",
        fifelse(pm25_anom <= drop_ugm3 &
                (is.na(fire_max_z) | fire_max_z < z_spike),
                "suppressive_drop", "none"))]

  # --- Dimension 2: structural regime (sustained rolling anomaly) ---
  dt[, reg_raw := fifelse(roll12 >=  roll_thr, 1L,
                  fifelse(roll12 <= -roll_thr, -1L, 0L))]
  dt[, run_id := rleid(reg_raw), by = zone_id]
  dt[, run_n  := .N, by = .(zone_id, run_id)]
  dt[, structural := fifelse(reg_raw ==  1L & run_n >= run_len, "emissive",
                     fifelse(reg_raw == -1L & run_n >= run_len, "suppressive",
                             "neutral"))]

  # --- Figure 4 cell: combination of the two dimensions ---
  dt[, quadrant := fcase(
        episodic == "emissive_spike",                          "Emissive x Episodic",
        episodic == "suppressive_drop",                        "Suppressive x Episodic",
        structural == "emissive",                              "Emissive x Structural",
        structural == "suppressive",                           "Suppressive x Structural",
        default =                                              "No clear signature")]

  dt[, c("reg_raw", "run_id", "run_n") := NULL]
  dt[]
}

# ------------------------------------------------------------
# PART 3: EVENT-WINDOW SUMMARY (Table S1 format)
# ------------------------------------------------------------
# events: data.table with zone_id, event, start (Date), end (Date)
# Returns share of window months in each cell + dominant cell,
# reproducing the paper's finding that episodic combustion
# spikes ride on top of structurally suppressed PM2.5.

summarize_event_windows <- function(classified, events) {
  ev <- as.data.table(events)
  out <- ev[, {
    w <- classified[zone_id == .BY$zone_id & date >= start & date <= end]
    n <- nrow(w)
    .(n_months          = n,
      mean_anom         = round(mean(w$pm25_anom, na.rm = TRUE), 2),
      pct_emissive_ep   = round(100 * mean(w$episodic == "emissive_spike"), 1),
      pct_suppress_ep   = round(100 * mean(w$episodic == "suppressive_drop"), 1),
      pct_emissive_str  = round(100 * mean(w$structural == "emissive"), 1),
      pct_suppress_str  = round(100 * mean(w$structural == "suppressive"), 1),
      dominant_quadrant = names(sort(table(w$quadrant), decreasing = TRUE))[1])
  }, by = .(zone_id, event)]
  out[]
}

# ------------------------------------------------------------
# EXAMPLE USAGE (with the panels built in Syrian.Rmd)
# ------------------------------------------------------------
# monthly <- readRDS("syria_district_month_panel.rds")   # zone_id, date, pm25, pm25_anom, *_z
# cls     <- classify_conflict_signature(monthly)
# events  <- fread("table_s1_events.csv")                # zone_id, event, start, end
# summarize_event_windows(cls, events)
#
# Sanity checks against the paper:
#   - Darayya 2012-11 and Khan Sheikhoun 2019-05 -> "Emissive x Episodic"
#     (fire_max_z >= 1.7 in the event month)
#   - Homs 2014-02 evacuation -> "Suppressive x Episodic" (anomaly -8.5)
#   - Yarmouk siege months, late window -> "Suppressive x Structural"
#   - Harim / Al Bab displacement-receiving months -> "Emissive x Structural"

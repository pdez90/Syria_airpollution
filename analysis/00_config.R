# ============================================================
# 00_config.R — paths, case-study definitions (C1-C12), phases and palettes
#
#   * Acute events are analysed at DAILY resolution: event day(s)
#     +/- 7 days, using daily fire-attributable PM2.5 (fire events)
#     or daily HSTCM-NO2 (Homs evacuations).
#   * Long-duration processes share one analysis span,
#     2011-03 .. 2024-12 (the war), and each has a separate,
#     narrower EVENT PERIOD (shaded in figures) taken from the
#     conflict record (Table 1).
#   * Statistical comparison is against a PRE-WAR baseline: the
#     district x calendar-month mean over 2000-02 .. 2011-02
#     (the PM2.5 panel starts in February 2000).
# Paths can be overridden with the SYRIA_DIR / SYRIA_OUT environment variables.
# ============================================================

suppressPackageStartupMessages({
  library(data.table); library(ggplot2); library(lubridate)
  library(stringr); library(patchwork)
})

syria_dir <- Sys.getenv("SYRIA_DIR", unset = path.expand("~/Downloads/Syria"))
join_dir  <- file.path(syria_dir, "joined_admin_panels")
monthly_panel_csv <- Sys.getenv("SYRIA_MONTHLY", unset = file.path(join_dir, "syria_district_joined_monthly_panel.csv"))
daily_panel_csv   <- Sys.getenv("SYRIA_DAILY",   unset = file.path(join_dir, "syria_district_joined_daily_panel.csv"))

out_dir   <- Sys.getenv("SYRIA_OUT", unset = file.path(join_dir, "analysis_output"))
fig_dir   <- file.path(out_dir, "figures")
tab_dir   <- file.path(out_dir, "tables")
panel_dir <- file.path(out_dir, "panels")
for (d in c(fig_dir, tab_dir, panel_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---------------- Study-wide windows ----------------
prewar_start <- as.Date("2000-01-01")   # PM2.5 panel begins February 2000, so the baseline is 2000-02..2011-02
prewar_end   <- as.Date("2011-02-28")
war_start    <- as.Date("2011-03-01")   # common analysis span for long-duration processes
war_end      <- as.Date("2024-12-31")
acute_buffer_days <- 7

# ---------------- Event definitions (Table S1) ----------------
events <- data.table(
  event_type = c(
    "Fire", "Fire", "Transportation",                         # acute
    "Transportation",                                          # long
    "Oil / energy", "Oil / energy", "Oil / energy", "Oil / energy",
    "Essential service disruptions", "Essential service disruptions",
    "Industrial activity", "Industrial activity"
  ),
  analysis_type = c("acute", "acute", "acute", rep("long", 9)),
  district = c(
    "Al Ma'ra", "Darayya", "Homs",
    "Damascus",
    "Al-Malikeyyeh", "Deir-ez-Zor", "Banyas", "Homs",
    "Al Ma'ra", "Ar-Raqqa",
    "Homs", "Jebel Saman"
  ),
  event_name = c(
    "Ma'arat al-Nu'man incendiary attack",
    "Darayya incendiary attack",
    "Homs civilian evacuations",
    "Siege of Yarmouk Camp",
    "Informal oil production, al-Malikiyah",
    "Informal oil production, Deir-ez-Zor",
    "Baniyas power station and refinery operations",
    "Homs refinery operations",
    "Essential services disrupted, Ma'arat al-Nu'man",
    "ISIS occupation of Raqqa",
    "Sugar production, Homs",
    "Shaykh Najjar Industrial City operations"
  ),
  # Event period (acute: event days; long: shaded process period)
  event_start = as.Date(c(
    "2019-05-24", "2012-11-16", "2014-02-07",
    "2013-07-01",
    "2011-03-01", "2013-01-01", "2019-06-01", "2011-12-01",
    "2011-03-01", "2013-03-04",
    "2019-01-01", "2011-08-01"
  )),
  event_end = as.Date(c(
    "2019-05-25", "2012-11-16", "2014-02-12",
    "2014-01-31",
    "2024-12-31", "2024-12-31", "2019-08-31", "2012-03-31",
    "2012-10-31", "2017-10-20",
    "2024-12-31", "2015-01-31"
  )),
  # Acute events: which DAILY metric captures the process
  acute_metric = c("Fire PM2.5", "Fire PM2.5", "Daily NO2", rep(NA_character_, 9))
)
events[, event_id := str_replace_all(tolower(event_name), "[^a-z0-9]+", "_")]
# Case-study identifiers C1-C12 (row order above), used in all figure labels
case_ids <- setNames(paste0("C", seq_len(nrow(events))), events$event_name)
events[, case_id := case_ids[event_name]]
with_id <- function(name, label = name) paste0(case_ids[as.character(name)], "  ", label)
# factor of labels ordered C1, C2, ..., C12 (so facets do not sort C10 before C2)
by_id <- function(label, name) {
  k <- as.integer(sub("C", "", case_ids[as.character(name)]))
  factor(label, levels = unique(label[order(k)]))
}
pathway_levels <- c("Fire", "Transportation", "Oil / energy", "Essential service disruptions", "Industrial activity")
events[, event_type := factor(event_type, levels = pathway_levels)]
# Analysis span for long processes (identical for all) and acute (+/- buffer)
events[analysis_type == "long",  `:=`(analysis_start = war_start, analysis_end = war_end)]
events[analysis_type == "acute", `:=`(analysis_start = event_start - acute_buffer_days,
                                      analysis_end   = event_end   + acute_buffer_days)]

# ---------------- Conflict phases (Figure 3 maps) ----------------
phase_defs <- data.table(
  conflict_phase = c("Pre-conflict", "Early conflict", "Fragmentation / ISIS expansion",
                     "Reconsolidation / late conflict", "Post-2020 conflict period"),
  phase_start = as.Date(c("2000-01-01", "2011-03-01", "2014-01-01", "2017-01-01", "2020-01-01")),
  phase_end   = as.Date(c("2011-02-28", "2013-12-31", "2016-12-31", "2019-12-31", "2024-12-31"))
)

FIRE_SENSORS <- "all"     # "all" (MODIS + VIIRS), "modis" or "viirs"
FIRE_SOURCE  <- "firms"   # "firms": NASA FIRMS detections, MODIS 1 km + VIIRS S-NPP 375 m (used in the paper)
                          # "gee":   1 km gridded MOD14A1 / MYD14A1 / VNP14A1 series in the joined panels
pathway_panels <- c("Transportation" = "A", "Oil / energy" = "B",
                    "Essential service disruptions" = "C", "Industrial activity" = "D")
event_cols <- c("Fire" = "#D55E00", "Transportation" = "#0072B2", "Oil / energy" = "#CC79A7",
                "Essential service disruptions" = "#009E73", "Industrial activity" = "#E69F00")
pollutant_cols <- c("PM2.5 anomaly" = "black", "Daily NO2" = "#0072B2", "Daily O3" = "#56B4E9",
                    "Fire PM2.5" = "#D55E00", "FRP" = "#E69F00", "Fire count" = "#CC79A7",
                    "Sentinel NO2" = "#009E73", "Sentinel CO" = "#999999",
                    "Sentinel SO2" = "#A6761D", "Sentinel HCHO" = "#7570B3")

theme_pub <- function(base_size = 9, show_legend = FALSE) {
  theme_bw(base_size = base_size) +
    theme(strip.text = element_text(face = "bold"),
          strip.background = element_rect(fill = "grey92", color = "grey50"),
          legend.position = ifelse(show_legend, "bottom", "none"),
          legend.title = element_blank(), panel.grid.minor = element_blank())
}
save_plot <- function(p, name, width = 12, height = 8) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p, width = width, height = height, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p, width = width, height = height, bg = "white")
}
z_within <- function(x) {
  s <- sd(x, na.rm = TRUE); m <- mean(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - m) / s
}

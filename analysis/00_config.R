# ============================================================
# 00_config.R — paths, event definitions, shared helpers
# Split from Syrian.Rmd "DISTRICT-LEVEL EVENT ANALYSIS: FINAL
# CLEAN VERSION" chunk. Edit paths here only.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(lubridate)
  library(stringr)
  library(patchwork)
})

# ---------------- Paths ----------------
# Set SYRIA_DATA_ROOT in ~/.Renviron (see .Renviron.example);
# defaults to ~/Downloads to reproduce the original layout.
DATA_ROOT <- Sys.getenv("SYRIA_DATA_ROOT", unset = path.expand("~/Downloads"))
syria_dir <- file.path(DATA_ROOT, "Syria")
join_dir  <- file.path(syria_dir, "joined_admin_panels")

monthly_panel_csv <- file.path(join_dir, "syria_district_joined_monthly_panel.csv")
daily_panel_csv   <- file.path(join_dir, "syria_district_joined_daily_panel.csv")
fire_rds          <- file.path(syria_dir, "syria_all_sentinel_fire_daily.rds")

out_dir   <- file.path(join_dir, "analysis_rerun")
fig_dir   <- file.path(out_dir, "figures")
tab_dir   <- file.path(out_dir, "tables")
panel_dir <- file.path(out_dir, "panels")
for (d in c(fig_dir, tab_dir, panel_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---------------- Event definitions (Table S1) ----------------
# NOTE (audit flags — verify before final run):
#  * Baniyas focal_date is 2019-11-01 in the Rmd, but the narrative
#    says the power unit was rehabilitated November 2025. If that is
#    the intended focal event, change to "2025-11-01".
#  * Tel Adas focal_date (2024-01-14) lies outside its process
#    window (2011-01 to 2019-01). Confirm intended.
events <- data.table(
  event_type = c(
    "Fire", "Fire",
    "Transportation", "Transportation",
    "Oil / energy", "Oil / energy", "Oil / energy", "Oil / energy",
    "Household energy", "Household energy",
    "Industrial activity", "Industrial activity"
  ),
  analysis_type = c(
    "acute", "acute",
    "long", "acute",
    "long", "long", "long", "long",
    "long", "long",
    "long", "long"
  ),
  district = c(
    "Al Ma'ra", "Darayya",
    "Damascus", "Homs",
    "Al-Malikeyyeh", "Deir-ez-Zor", "Banyas", "Homs",
    "Al Ma'ra", "Ar-Raqqa",
    "Homs", "Jebel Saman"
  ),
  event_name = c(
    "Khan Sheikhoun incendiary campaign",
    "Darayya bombing campaign",
    "Yarmouk siege",
    "Homs civilian evacuations",
    "Tel Adas oil-processing area",
    "Deir-ez-Zor oil fields / al-Thayyem",
    "Baniyas power station and oil refinery",
    "Homs refinery and pipeline disruptions",
    "Ma'arat al-Nu'man conflict period",
    "Raqqa ISIS capture",
    "Hassia industrial disruption",
    "Shaykh Najjar industrial disruption"
  ),
  event_start = as.Date(c(
    "2019-05-01", "2012-11-01",
    "2012-02-01", "2014-01-01",
    "2011-01-01", "2011-01-01", "2011-02-01", "2011-11-01",
    "2011-01-01", "2013-01-01",
    "2013-01-01", "2010-01-01"
  )),
  event_end = as.Date(c(
    "2019-06-01", "2012-12-01",
    "2014-06-01", "2014-03-01",
    "2019-01-01", "2018-01-01", NA, "2020-01-01",
    "2021-01-01", "2015-01-01",
    "2020-01-01", "2014-01-01"
  )),
  focal_date = as.Date(c(
    "2019-05-24", "2012-11-16",
    "2013-07-01", "2014-02-07",
    "2024-01-14", "2017-09-01", "2019-11-01", "2019-12-01",
    "2019-07-22", "2014-01-01",
    "2019-01-01", "2011-12-01"
  ))
)

events[, event_id := str_replace_all(tolower(event_name), "[^a-z0-9]+", "_")]

pathway_levels <- c("Fire", "Transportation", "Oil / energy",
                    "Household energy", "Industrial activity")
events[, event_type := factor(event_type, levels = pathway_levels)]

# Panel letters for the paper's Figure 3 / S5 (long processes only)
pathway_panels <- c(
  "Transportation"      = "A",
  "Oil / energy"        = "B",
  "Household energy"    = "C",
  "Industrial activity" = "D"
)

event_cols <- c(
  "Fire"                = "#D55E00",
  "Transportation"      = "#0072B2",
  "Oil / energy"        = "#CC79A7",
  "Household energy"    = "#009E73",
  "Industrial activity" = "#E69F00"
)

# One fixed color per pollutant/metric, shared by Figure 2C and
# Figures S1-S4 so pollutants look the same across all figures
pollutant_cols <- c(
  "PM2.5 anomaly" = "black",
  "Daily NO2"     = "#0072B2",
  "Daily O3"      = "#56B4E9",
  "Fire PM2.5"    = "#D55E00",
  "FRP"           = "#E69F00",
  "Fire count"    = "#CC79A7",
  "Sentinel NO2"  = "#009E73",
  "Sentinel CO"   = "#999999",
  "Sentinel SO2"  = "#A6761D",
  "Sentinel HCHO" = "#7570B3"
)

# ---------------- Shared helpers ----------------
theme_pub <- function(base_size = 9, show_legend = FALSE) {
  theme_bw(base_size = base_size) +
    theme(
      strip.text = element_text(face = "bold"),
      strip.background = element_rect(fill = "grey92", color = "grey50"),
      legend.position = ifelse(show_legend, "bottom", "none"),
      legend.title = element_blank(),
      panel.grid.minor = element_blank()
    )
}

save_plot <- function(p, name, width = 12, height = 8) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), p,
         width = width, height = height, dpi = 300)
  ggsave(file.path(fig_dir, paste0(name, ".pdf")), p,
         width = width, height = height)
}

# z-score within a series: mean/SD computed over the full series
# passed in (i.e., the event's full analysis window incl. buffers)
z_within <- function(x) {
  s <- sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - m) / s
}

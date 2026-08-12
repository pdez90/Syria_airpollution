# ============================================================
# 03_si_figures.R — SI Figures S1-S4 (supporting pollutant
# diagnostics by pathway) and Figure S5 (long-duration monthly
# PM2.5 concentration series, standalone — previously only
# available combined with the anomaly panels).
# ============================================================

# Sourcing: run from this folder (run_all.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

long_panel <- readRDS(file.path(panel_dir, "long_panel.rds"))

# ---------------- S1-S4: supporting diagnostics ----------------
si_numbers <- c(
  "Transportation"      = "S1",
  "Oil / energy"        = "S2",
  "Household energy"    = "S3",
  "Industrial activity" = "S4"
)

support_vars <- intersect(
  c("Daily NO2", "Daily O3", "Sentinel NO2", "Sentinel CO",
    "Sentinel SO2", "Sentinel HCHO", "Fire PM2.5", "FRP", "Fire count"),
  names(long_panel)
)

long_support <- melt(
  long_panel,
  id.vars = c("event_id", "event_type", "event_name", "event_label",
              "month_date", "event_start", "event_end"),
  measure.vars = support_vars,
  variable.name = "pollutant", value.name = "value"
)
long_support <- long_support[!is.na(value)]
long_support[, n_nonmiss := .N, by = .(event_id, pollutant)]
long_support <- long_support[n_nonmiss >= 4]
# z-scores within each event-pollutant series (full analysis window)
long_support[, value_z := z_within(value), by = .(event_id, pollutant)]
long_support <- long_support[!is.na(value_z)]
# Grid layout (rows = pollutants, columns = case studies) so each
# figure fits on one page, matching the SI captions.
long_support[, case_label := str_wrap(event_name, 18)]

pollutant_order <- c("Daily NO2", "Daily O3", "Fire PM2.5", "FRP", "Fire count",
                     "Sentinel NO2", "Sentinel CO", "Sentinel SO2", "Sentinel HCHO")
long_support[, pollutant := factor(as.character(pollutant),
                                   levels = pollutant_order)]

for (pt in names(si_numbers)) {
  dd <- long_support[as.character(event_type) == pt]
  if (nrow(dd) == 0) next
  n_pol <- uniqueN(dd$pollutant)
  n_ev  <- uniqueN(dd$case_label)
  p <- ggplot(dd, aes(month_date, value_z, color = pollutant)) +
    geom_rect(aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey85", alpha = 0.45) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
    geom_line(linewidth = 0.4) +
    scale_color_manual(values = pollutant_cols, drop = TRUE) +
    facet_grid(pollutant ~ case_label, scales = "free",
               labeller = labeller(pollutant = label_wrap_gen(10))) +
    labs(title = paste0("Figure ", si_numbers[pt],
                        ". Supporting pollutant diagnostics: ", tolower(pt)),
         subtitle = "Rows: pollutants; columns: case studies. Monthly z-scores within each event-pollutant series; grey shading marks the hypothesized process window.",
         x = NULL, y = "Standardized value") +
    theme_pub(7.5, show_legend = FALSE) +
    theme(strip.text.y = element_text(angle = 0),
          axis.text.x = element_text(angle = 45, hjust = 1))
  save_plot(
    p, paste0("Figure_", si_numbers[pt], "_supporting_pollutants_",
              str_replace_all(tolower(pt), "[^a-z0-9]+", "_")),
    width = min(13, 2.6 * n_ev + 2.4),
    height = min(11, 1.05 * n_pol + 1.6)
  )
}

# ---------------- S5: concentration series (standalone) ----------------
panel_plots <- lapply(names(pathway_panels), function(pt) {
  dd <- long_panel[as.character(event_type) == pt]
  ggplot(dd, aes(month_date, pm25)) +
    geom_rect(aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey85", alpha = 0.45) +
    geom_line(aes(color = event_type, group = event_id), linewidth = 0.45) +
    scale_color_manual(values = event_cols, drop = TRUE) +
    facet_wrap(~ event_label, scales = "free", ncol = 2) +
    labs(title = paste0(pathway_panels[pt], ") ", pt),
         x = NULL, y = expression(PM[2.5]~"("*mu*g/m^3*")")) +
    theme_pub(8, show_legend = FALSE)
})

fig_s5 <- wrap_plots(panel_plots, ncol = 1,
                     heights = sapply(names(pathway_panels), function(pt)
                       max(1, ceiling(uniqueN(long_panel[as.character(event_type) == pt, event_id]) / 2))))
save_plot(fig_s5, "Figure_S5_long_processes_concentrations", width = 12, height = 16)

message("SI figures written to ", fig_dir)

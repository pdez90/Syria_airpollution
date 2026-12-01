# ============================================================
# 03_si_figures_v2.R — revised SI figures
#   S1-S4: supporting diagnostics by pathway, monthly z-scores over the
#          common war span (2011-03..2024-12), event period shaded.
#   S5:    long-term processes, monthly PM2.5 concentrations with the
#          pre-war mean for each calendar month shown as a grey line.
#   S8:    acute events, monthly PM2.5 context (focal month +/- 3) and
#          daily active-fire detections / FRP for the fire events.
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")

long_panel    <- readRDS(file.path(panel_dir, "long_panel.rds"))
acute_daily   <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
acute_monthly <- readRDS(file.path(panel_dir, "acute_monthly_panel.rds"))
long_panel[,    event_label := by_id(with_id(event_name, event_label), event_name)]   # C1-C12 labels
acute_daily[,   event_label := by_id(with_id(event_name, event_label), event_name)]
acute_monthly[, event_label := by_id(with_id(event_name, event_label), event_name)]

si_numbers <- c("Transportation" = "S1", "Oil / energy" = "S2",
                "Essential service disruptions" = "S3", "Industrial activity" = "S4")
pollutant_order <- c("Daily NO2", "Daily O3", "Fire PM2.5", "FRP", "Fire count",
                     "Sentinel NO2", "Sentinel CO", "Sentinel SO2", "Sentinel HCHO")
support_vars <- intersect(pollutant_order, names(long_panel))

long_support <- melt(long_panel,
  id.vars = c("event_id", "event_type", "event_name", "event_label", "month_date",
              "event_start", "event_end", "in_event"),
  measure.vars = support_vars, variable.name = "pollutant", value.name = "value")
long_support <- long_support[!is.na(value)]
long_support[, n_nonmiss := .N, by = .(event_id, pollutant)]
long_support <- long_support[n_nonmiss >= 4]
long_support[, value_z := z_within(value), by = .(event_id, pollutant)]
long_support <- long_support[!is.na(value_z)]
long_support[, case_label := by_id(str_wrap(with_id(event_name), 18), event_name)]
long_support[, pollutant := factor(as.character(pollutant), levels = pollutant_order)]
saveRDS(long_support, file.path(panel_dir, "long_support_z.rds"))

for (pt in names(si_numbers)) {
  dd <- long_support[as.character(event_type) == pt]
  if (nrow(dd) == 0) next
  sh <- unique(dd[, .(case_label, event_start, event_end = event_end %m+% months(1))])
  p <- ggplot(dd, aes(month_date, value_z, color = pollutant)) +
    geom_rect(data = sh, aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey80", alpha = 0.55) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
    geom_line(linewidth = 0.35) +
    scale_color_manual(values = pollutant_cols, drop = TRUE) +
    scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
    coord_cartesian(xlim = c(war_start, war_end)) +
    facet_grid(pollutant ~ case_label, scales = "free_y",
               labeller = labeller(pollutant = label_wrap_gen(10))) +
    labs(x = NULL, y = "Standardized value (z, March 2011 – December 2024)") +
    theme_pub(7.5) +
    theme(strip.text.y = element_text(angle = 0), axis.text.x = element_text(angle = 45, hjust = 1))
  n_pol <- uniqueN(dd$pollutant); n_ev <- uniqueN(dd$case_label)
  save_plot(p, paste0("Figure_", si_numbers[pt], "_supporting_pollutants_",
                      str_replace_all(tolower(pt), "[^a-z0-9]+", "_")),
            width = min(13, 2.6 * n_ev + 2.4), height = min(11, 1.05 * n_pol + 1.2))
}

# ---------------- S5: concentrations with pre-war reference ----------------
panel_plots <- lapply(names(pathway_panels), function(pt) {
  dd <- long_panel[as.character(event_type) == pt]
  sh <- unique(dd[, .(event_label, event_start, event_end = event_end %m+% months(1))])
  ggplot(dd, aes(month_date, pm25)) +
    geom_rect(data = sh, aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey80", alpha = 0.55) +
    geom_line(aes(y = pm25_clim_prewar), colour = "grey45", linewidth = 0.35, linetype = "dashed") +
    geom_line(aes(color = event_type, group = event_id), linewidth = 0.45) +
    scale_color_manual(values = event_cols, drop = TRUE) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    coord_cartesian(xlim = c(war_start, war_end)) +
    facet_wrap(~ event_label, scales = "free_y", ncol = 2) +
    labs(title = paste0(pathway_panels[pt], ") ", pt), x = NULL,
         y = expression(PM[2.5]~"("*mu*g/m^3*")")) +
    theme_pub(8)
})
hts <- sapply(names(pathway_panels), function(pt)
  max(1, ceiling(uniqueN(long_panel[as.character(event_type) == pt, event_id]) / 2)))
save_plot(wrap_plots(panel_plots, ncol = 1, heights = hts),
          "Figure_S5_long_processes_concentrations", width = 12, height = 15)

# ---------------- S8: acute-event context ----------------
s8a <- ggplot(acute_monthly[!is.na(pm25)], aes(months_from_event, pm25)) +
  geom_ribbon(aes(ymin = pm25_lower, ymax = pm25_upper, fill = event_type), alpha = 0.15) +
  geom_line(aes(y = pm25_clim_prewar), colour = "grey45", linetype = "dashed", linewidth = 0.35) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_line(aes(color = event_type), linewidth = 0.7) + geom_point(aes(color = event_type), size = 1.3) +
  scale_color_manual(values = event_cols) + scale_fill_manual(values = event_cols) +
  scale_x_continuous(breaks = -3:3) +
  facet_wrap(~ event_label, scales = "free_y", ncol = 3) +
  labs(title = "A", x = "Months from event month", y = expression(PM[2.5]~"("*mu*g/m^3*")")) +
  theme_pub(9)

fire_d <- melt(acute_daily[event_type == "Fire"], id.vars = c("event_label", "date", "event_start", "event_end"),
               measure.vars = c("Fire count", "FRP"), variable.name = "metric")
sh8 <- unique(fire_d[, .(event_label, xmin = event_start - 0.5, xmax = event_end + 0.5)])
s8b <- ggplot(fire_d, aes(date, value)) +
  geom_rect(data = sh8, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey80", alpha = 0.6) +
  geom_col(fill = event_cols[["Fire"]], width = 0.8) +
  facet_grid(metric ~ event_label, scales = "free") +
  scale_x_date(date_labels = "%d %b", date_breaks = "3 days") +
  labs(title = "B", x = NULL, y = "Daily sum (MODIS Terra + Aqua + VIIRS)") +
  theme_pub(9) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(s8a / s8b + plot_layout(heights = c(1, 1.3)),
          "Figure_S8_acute_events_monthly_context_and_active_fires", width = 12, height = 9)

message("v2 SI figures written to ", fig_dir)

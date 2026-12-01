# ============================================================
# 02_main_figures_v2.R — revised main-text figures
#   Figure 3: acute conflict events, DAILY series, event day(s) +/- 7,
#             event days shaded (fire-attributable PM2.5 for the two
#             incendiary attacks; HSTCM NO2 for the Homs evacuations).
#   Figure 4: long-term processes, monthly PM2.5 anomaly vs the PRE-WAR
#             district x calendar-month baseline (2000-01..2011-02),
#             March 2011 - December 2024, event period shaded,
#             bold 12-month centred rolling mean.
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")

acute_daily <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
long_panel  <- readRDS(file.path(panel_dir, "long_panel.rds"))
acute_daily[, event_label := by_id(with_id(event_name, event_label), event_name)]   # C1-C12 labels
long_panel[,  event_label := by_id(with_id(event_name, event_label), event_name)]

# ---------------- Figure 3: acute events (daily) ----------------
metric_lab <- c("Fire PM2.5" = "Fire-attributable PM2.5 (µg/m³)",
                "Daily NO2"  = "Tropospheric NO2 column (10^15 molec/cm²)")
acute_daily[, ylab := metric_lab[metric]]
acute_daily[, panel := by_id(paste0(event_label, "\n[", ylab, "]"), event_name)]
shade_a <- unique(acute_daily[, .(panel, xmin = event_start - 0.5, xmax = event_end + 0.5)])
means_a <- acute_daily[, .(m = mean(value, na.rm = TRUE), x0 = min(date) - 0.5, x1 = max(date) + 0.5),
                       by = .(panel, period)]

fig3 <- ggplot(acute_daily, aes(date, value)) +
  geom_rect(data = shade_a, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey80", alpha = 0.6) +
  geom_segment(data = means_a, aes(x = x0, xend = x1, y = m, yend = m),
               inherit.aes = FALSE, linetype = "dashed", linewidth = 0.35, colour = "grey30") +
  geom_line(aes(color = event_type), linewidth = 0.7) +
  geom_point(aes(color = event_type), size = 1.3) +
  scale_color_manual(values = event_cols, drop = TRUE) +
  scale_x_date(date_labels = "%d %b", date_breaks = "3 days") +
  facet_wrap(~ panel, scales = "free", ncol = 3) +
  labs(x = NULL, y = "Daily value") +
  theme_pub(9) + theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_plot(fig3, "Figure4_acute_events_daily", width = 12, height = 4.2)

# ---------------- Figure 4: long-term processes ----------------
setorder(long_panel, event_id, month_date)
long_panel[, pm25_anom_roll12 := frollmean(pm25_anomaly, 12, align = "center"), by = event_id]
long_panel[, panel_letter := pathway_panels[as.character(event_type)]]

panel_plots <- lapply(names(pathway_panels), function(pt) {
  dd <- long_panel[as.character(event_type) == pt]
  sh <- unique(dd[, .(event_label, event_start, event_end = event_end %m+% months(1))])
  ggplot(dd, aes(month_date, pm25_anomaly)) +
    geom_rect(data = sh, aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey80", alpha = 0.55) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
    geom_line(aes(color = event_type, group = event_id), linewidth = 0.35, alpha = 0.7) +
    geom_line(aes(y = pm25_anom_roll12, color = event_type, group = event_id),
              linewidth = 0.9, na.rm = TRUE) +
    scale_color_manual(values = event_cols, drop = TRUE) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    coord_cartesian(xlim = c(war_start, war_end)) +
    facet_wrap(~ event_label, scales = "free_y", ncol = 2) +
    labs(title = paste0(pathway_panels[pt], ") ", pt), x = NULL,
         y = expression(PM[2.5]~"anomaly vs pre-war ("*mu*g/m^3*")")) +
    theme_pub(8)
})
hts <- sapply(names(pathway_panels), function(pt)
  max(1, ceiling(uniqueN(long_panel[as.character(event_type) == pt, event_id]) / 2)))
fig4 <- wrap_plots(panel_plots, ncol = 1, heights = hts)
save_plot(fig4, "Figure5_long_processes_anomalies", width = 12, height = 15)

message("v2 main figures written to ", fig_dir)

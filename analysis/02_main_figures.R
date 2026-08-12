# ============================================================
# 02_main_figures.R — paper Figure 2 and Figure 3 as single
# combined files (matching the main-text captions).
#
# Figure 2: (A) acute monthly PM2.5, (B) acute anomalies,
#           (C) fire-event diagnostics — one file.
# Figure 3: long-duration PM2.5 anomalies, panels A-D by
#           pathway — one file. Set ADD_ROLLING <- TRUE to draw
#           bold 12-month centered rolling means (if you keep
#           them, restore that sentence in the Figure 3 caption).
# ============================================================

# Sourcing: run from this folder (run_all.R handles ordering)
if (!exists("fig_dir")) source("00_config.R")

acute_panel <- readRDS(file.path(panel_dir, "acute_panel.rds"))
long_panel  <- readRDS(file.path(panel_dir, "long_panel.rds"))

ADD_ROLLING <- TRUE

# ============================================================
# FIGURE 2 — acute events (A, B, C combined)
# ============================================================

p2a <- ggplot(acute_panel, aes(months_from_event, pm25)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_ribbon(
    data = acute_panel[!is.na(pm25_lower) & !is.na(pm25_upper)],
    aes(ymin = pm25_lower, ymax = pm25_upper, fill = event_type, group = event_id),
    alpha = 0.15, color = NA
  ) +
  geom_line(aes(color = event_type, group = event_id), linewidth = 0.7) +
  geom_point(aes(color = event_type), size = 1.4) +
  facet_wrap(~ event_label, scales = "free_y", ncol = 3) +
  scale_color_manual(values = event_cols, drop = TRUE) +
  scale_fill_manual(values = event_cols, drop = TRUE) +
  scale_x_continuous(breaks = -3:3) +
  labs(title = "A", x = NULL,
       y = expression(PM[2.5]~"("*mu*g/m^3*")")) +
  theme_pub(show_legend = FALSE)

p2b <- ggplot(acute_panel, aes(months_from_event, pm25_anomaly)) +
  geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_line(aes(color = event_type, group = event_id), linewidth = 0.7) +
  geom_point(aes(color = event_type), size = 1.4) +
  facet_wrap(~ event_label, scales = "free_y", ncol = 3) +
  scale_color_manual(values = event_cols, drop = TRUE) +
  scale_x_continuous(breaks = -3:3) +
  labs(title = "B", x = "Months from focal event month",
       y = expression(PM[2.5]~"anomaly ("*mu*g/m^3*")")) +
  theme_pub(show_legend = FALSE)

fire_vars <- intersect(c("pm25_anomaly", "Fire PM2.5", "FRP", "Fire count"),
                       names(acute_panel))
acute_fire_long <- melt(
  acute_panel[event_type == "Fire"],
  id.vars = c("event_id", "event_label", "months_from_event"),
  measure.vars = fire_vars,
  variable.name = "metric", value.name = "value"
)
acute_fire_long[metric == "pm25_anomaly", metric := "PM2.5 anomaly"]
acute_fire_long <- acute_fire_long[!is.na(value)]
# Standardized within each event-metric series (7-month window)
acute_fire_long[, value_z := z_within(value), by = .(event_id, metric)]
acute_fire_long <- acute_fire_long[!is.na(value_z)]

p2c <- ggplot(acute_fire_long, aes(months_from_event, value_z, color = metric)) +
  geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.3) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 1.4) +
  scale_color_manual(values = pollutant_cols, drop = TRUE) +
  facet_wrap(~ event_label, scales = "free_y", ncol = 2) +
  scale_x_continuous(breaks = -3:3) +
  labs(title = "C", x = "Months from focal event month",
       y = "Standardized value") +
  theme_pub(show_legend = TRUE)

fig2 <- p2a / p2b / p2c + plot_layout(heights = c(1, 1, 1.1))
save_plot(fig2, "Figure2_acute_events_combined", width = 12, height = 15)

# ============================================================
# FIGURE 3 — long-duration anomalies, panels A-D (combined)
# ============================================================

long_panel[, panel_letter := pathway_panels[as.character(event_type)]]

if (ADD_ROLLING) {
  setorder(long_panel, event_id, month_date)
  long_panel[, pm25_anom_roll12 := frollmean(pm25_anomaly, 12, align = "center"),
             by = event_id]
}

panel_plots <- lapply(names(pathway_panels), function(pt) {
  dd <- long_panel[as.character(event_type) == pt]
  p <- ggplot(dd, aes(month_date, pm25_anomaly)) +
    geom_rect(aes(xmin = event_start, xmax = event_end, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = "grey85", alpha = 0.45) +
    geom_hline(yintercept = 0, linetype = "dotted", linewidth = 0.3) +
    geom_line(aes(color = event_type, group = event_id),
              linewidth = 0.4, alpha = 0.8) +
    scale_color_manual(values = event_cols, drop = TRUE) +
    facet_wrap(~ event_label, scales = "free", ncol = 2) +
    labs(title = paste0(pathway_panels[pt], ") ", pt),
         x = NULL, y = expression(PM[2.5]~"anomaly ("*mu*g/m^3*")")) +
    theme_pub(8, show_legend = FALSE)
  if (ADD_ROLLING) {
    p <- p + geom_line(aes(y = pm25_anom_roll12, color = event_type,
                           group = event_id), linewidth = 0.9, na.rm = TRUE)
  }
  p
})

fig3 <- wrap_plots(panel_plots, ncol = 1,
                   heights = sapply(names(pathway_panels), function(pt)
                     max(1, ceiling(uniqueN(long_panel[as.character(event_type) == pt, event_id]) / 2))))
save_plot(fig3, "Figure3_long_processes_anomalies_combined", width = 12, height = 16)

message("Main figures written to ", fig_dir)

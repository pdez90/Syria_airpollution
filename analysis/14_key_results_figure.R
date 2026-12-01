# ============================================================
# 14_key_results_figure.R — one visual summary of the numbers that the
# Results text reports (Reviewer 2: "Can the key ones be highlighted ...
# or be presented more visually?").
#
#   A  Long-duration processes (C4-C12): mean PM2.5 anomaly vs pre-war during
#      the documented event period and during the rest of the war.
#   B  Acute events (C1-C3): primary daily metric before / during / after,
#      as % change from the week before.
# Inputs : <tab_dir>/Table_S3a_long_processes_prewar_baseline.csv
#          <tab_dir>/Table_S3b_acute_events_daily.csv            (04_tables_v2.R)
# Output : <fig_dir>/Figure6_key_results.png/.pdf
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")

# Case-study numbers (C1-C12), in Table 1 order; use the same IDs in Table 1,
# Table S1, figures and text.
case_ids <- c(
  "Ma'arat al-Nu'man incendiary attack" = "C1", "Darayya incendiary attack" = "C2",
  "Homs civilian evacuations" = "C3", "Siege of Yarmouk Camp" = "C4",
  "Informal oil production, al-Malikiyah" = "C5", "Informal oil production, Deir-ez-Zor" = "C6",
  "Baniyas power station and refinery operations" = "C7", "Homs refinery operations" = "C8",
  "Essential services disrupted, Ma'arat al-Nu'man" = "C9", "ISIS occupation of Raqqa" = "C10",
  "Sugar production, Homs" = "C11", "Shaykh Najjar Industrial City operations" = "C12")

s3a <- fread(file.path(tab_dir, "Table_S3a_long_processes_prewar_baseline.csv"), encoding = "UTF-8")
s3b <- fread(file.path(tab_dir, "Table_S3b_acute_events_daily.csv"), encoding = "UTF-8")
setnames(s3a, c("Case study", "Pathway"), c("case", "pathway"))
setnames(s3b, c("Case study", "Pathway"), c("case", "pathway"))

a <- s3a[, .(case, pathway, District, event_anom, rest_anom,
             pct_above = `Event-period months above pre-war (%)`, months = `Event months`)]
a[, label := sprintf("%s  %s (%s)", case_ids[case], case, District)]
a[, label := factor(label, levels = label[order(event_anom)])]
al <- melt(a, id.vars = c("label", "pathway"), measure.vars = c("event_anom", "rest_anom"),
           variable.name = "window", value.name = "anom")
al[, window := factor(window, levels = c("event_anom", "rest_anom"),
                      labels = c("Documented event period", "Rest of the war"))]
pA <- ggplot(a, aes(y = label)) +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_segment(aes(x = rest_anom, xend = event_anom, yend = label), colour = "grey60", na.rm = TRUE) +
  geom_point(data = al, aes(x = anom, shape = window, colour = pathway), size = 2.6, na.rm = TRUE) +
  geom_text(aes(x = max(c(event_anom, rest_anom), na.rm = TRUE) + 0.6,
                label = sprintf("%d mo, %d%% above", months, pct_above)), hjust = 0, size = 2.5, colour = "grey30") +
  scale_shape_manual(values = c(16, 1)) +
  scale_colour_manual(values = event_cols, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.3))) +
  labs(title = "A  Long-duration processes: PM2.5 relative to the pre-war mean for the same calendar month",
       x = "Mean PM2.5 anomaly (µg/m³)", y = NULL, shape = NULL) +
  theme_pub(8.5, show_legend = TRUE)

b <- s3b[, .(case, pathway, Metric, Before = mean_Before, Event = mean_Event, After = mean_After)]
bl <- melt(b, id.vars = c("case", "pathway", "Metric"), variable.name = "period", value.name = "mean")
bl[, pct := 100 * (mean / mean[period == "Before"] - 1), by = case]
bl[, label := sprintf("%s  %s\n(%s)", case_ids[case], case,
                      fifelse(Metric == "Fire PM2.5", "fire-attributable PM2.5", "HSTCM NO2"))]
pB <- ggplot(bl, aes(period, pct, fill = pathway)) +
  geom_col(width = 0.65) + geom_hline(yintercept = 0) +
  geom_text(aes(label = sprintf("%+.0f%%", pct), vjust = ifelse(pct >= 0, -0.3, 1.2)), size = 2.7) +
  facet_wrap(~ label, nrow = 1) +
  scale_fill_manual(values = event_cols, guide = "none") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.15))) +
  labs(title = "B  Acute events: daily primary metric, change from the week before",
       x = NULL, y = "% change from the 7 days before") +
  theme_pub(8.5)

save_plot(pA / pB + plot_layout(heights = c(1.5, 1)), "Figure6_key_results", width = 11, height = 8)

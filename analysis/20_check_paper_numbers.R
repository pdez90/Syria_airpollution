# ============================================================
# 20_check_paper_numbers.R — recompute the headline numbers quoted in the
# manuscript and Supplementary Material from the outputs of run_case_studies.R and
# run_extended_analyses.R, and compare each with the value printed in the paper.
# Run from the analysis/ folder:   Rscript 20_check_paper_numbers.R
# Prints one line per check (OK / DIFFERS) and writes
#   <tab_dir>/paper_number_check.csv
# ============================================================
if (!exists("war_start")) source("00_config.R")
m  <- readRDS(file.path(panel_dir, "monthly_district_panel.rds"))
cp <- readRDS(file.path(panel_dir, "conflict_district_month.rds"))
ad <- readRDS(file.path(panel_dir, "acute_daily_panel.rds"))
s3a <- fread(file.path(tab_dir, "Table_S3a_long_processes_prewar_baseline.csv"), encoding = "UTF-8")
s3b <- fread(file.path(tab_dir, "Table_S3b_acute_events_daily.csv"), encoding = "UTF-8")
reg <- fread(file.path(tab_dir, "Table_S4_conflict_regression.csv"))
s5  <- fread(file.path(tab_dir, "Table_S5_acute_events_native_resolution.csv"))
s5c <- fread(file.path(tab_dir, "Table_S5c_acute_events_buffer_pm25_monthly.csv"))
uc  <- fread(file.path(tab_dir, "Table_S1_ucdp_events_by_case.csv"))

checks <- list()
chk <- function(where, what, paper, value, digits = 1) {
  v <- round(as.numeric(value), digits)
  checks[[length(checks) + 1]] <<- data.table(where = where, quantity = what, paper = paper, recomputed = v,
                                               status = ifelse(isTRUE(all.equal(v, paper)), "OK", "DIFFERS"))
}

# ---- Section 3.1: PM2.5 change by conflict phase (mean monthly anomaly in each phase) ----
w <- m[month_date >= war_start & month_date <= war_end & !is.na(pm25_anomaly)]
w[, phase := cut(month_date, as.Date(c("2011-03-01", "2014-01-01", "2017-01-01", "2020-01-01", "2025-01-01")),
                 labels = c("early", "frag", "recon", "post"), right = FALSE)]
ph <- dcast(w[, .(v = mean(pm25_anomaly)), by = .(district, phase)], district ~ phase, value.var = "v")
g <- function(d, k) ph[district == d][[k]]
chk("3.1", "Districts above pre-war, early phase", 61, sum(ph$early > 0), 0)
chk("3.1", "National mean change, early phase", 2.3, mean(ph$early))
chk("3.1", "Deir-ez-Zor, early phase", 5.2, g("Deir-ez-Zor", "early"))
chk("3.1", "Damascus, early phase", 4.0, g("Damascus", "early"))
chk("3.1", "Districts above pre-war, 2014-2016", 32, sum(ph$frag > 0), 0)
chk("3.1", "Median district, 2017-2019", -0.1, median(ph$recon))
chk("3.1", "Median district, post-2020", -0.5, median(ph$post))
chk("3.1", "Harim, post-2020", 4.7, g("Harim", "post"))
chk("3.1", "Ain Al Arab, post-2020", 4.5, g("Ain Al Arab", "post"))
chk("3.1", "Al Bab, post-2020", 4.4, g("Al Bab", "post"))
chk("3.1", "Al Mayadin, 2017-2019", 4.8, g("Al Mayadin", "recon"))
chk("3.1", "As-Salamiyeh, post-2020", -4.4, g("As-Salamiyeh", "post"))
chk("3.1", "Al-Hasakeh, early phase", 4.2, g("Al-Hasakeh", "early"))
chk("3.1", "Ar-Raqqa, early phase", 4.2, g("Ar-Raqqa", "early"))
chk("3.1", "Quamishli, early phase", 3.6, g("Quamishli", "early"))
chk("3.1", "Al Mayadin, post-2020", 3.9, g("Al Mayadin", "post"))
chk("S2", "Al Mayadin, 2014-2016", 3.4, g("Al Mayadin", "frag"))
chk("S2", "Jarablus, post-2020", 3.7, g("Jarablus", "post"))
chk("S2", "As-Sweida, post-2020", -3.3, g("As-Sweida", "post"))

# ---- Section 3.2.1: acute events ----
b <- function(nm, col) s3b[`Case study` %like% nm][[col]]
chk("3.2.1", "C1 fire PM2.5 before", 1.4, b("Ma'arat", "mean_Before")); chk("3.2.1", "C1 fire PM2.5 event", 1.9, b("Ma'arat", "mean_Event"))
chk("3.2.1", "C1 fire PM2.5 after", 2.0, b("Ma'arat", "mean_After"))
c1 <- ad[event_name %like% "Ma'arat"]
chk("3.2.1", "C1 fire detections on 25 May 2019", 127, c1[date == as.Date("2019-05-25")]$`Fire count`, 0)
chk("3.2.1", "C1 FRP on 25 May 2019 (MW)", 3049, c1[date == as.Date("2019-05-25")]$FRP, 0)
c2 <- ad[event_name %like% "Darayya"]
chk("3.2.1", "C2 fire detections up to and on the attack day", 0, sum(c2[date <= as.Date("2012-11-16")]$`Fire count`), 0)
chk("3.2.1", "C2 fire detections in the week after", 2, sum(c2[date > as.Date("2012-11-16")]$`Fire count`), 0)
chk("3.2.2", "Damascus fire detections, Jul 2013 - Jan 2014", 18, sum(m[district == "Damascus" & month_date >= as.Date("2013-07-01") & month_date <= as.Date("2014-01-01")]$`Fire count`), 0)
chk("3.2.1", "C2 fire PM2.5 before", 2.0, b("Darayya", "mean_Before")); chk("3.2.1", "C2 fire PM2.5 event", 4.0, b("Darayya", "mean_Event"))
chk("3.2.1", "C2 fire PM2.5 after", 4.8, b("Darayya", "mean_After"))
chk("3.2.1", "C3 NO2 before", 1.39, b("Homs", "mean_Before"), 2); chk("3.2.1", "C3 NO2 event", 1.93, b("Homs", "mean_Event"), 2)
chk("3.2.1", "C3 NO2 after", 1.42, b("Homs", "mean_After"), 2); chk("3.2.1", "C3 NO2 peak", 3.34, b("Homs", "max_Event"), 2)
chk("3.2.1", "C3 NO2 rise (%)", 39, 100 * (b("Homs", "mean_Event") / b("Homs", "mean_Before") - 1), 0)
an <- function(d, mo) m[district == d & month_date == as.Date(mo)]$pm25_anomaly
chk("3.2.1", "Darayya PM2.5 anomaly, Nov 2012", 7.3, an("Darayya", "2012-11-01"))
chk("3.2.1", "Ma'arat PM2.5 anomaly, May 2019", -0.7, an("Al Ma'ra", "2019-05-01"))
chk("3.2.1", "Homs PM2.5 anomaly, Feb 2014", -12.2, an("Homs", "2014-02-01"))
nb <- sapply(c("Damascus", "Rural Damascus", "Qatana"), an, mo = "2012-11-01")
chk("3.2.1", "Neighbours of Darayya, Nov 2012, lowest anomaly", 5.1, min(nb))
chk("3.2.1", "Neighbours of Darayya, Nov 2012, highest anomaly", 6.4, max(nb))
q <- function(nm, prod, un, col) s5[event_name %like% nm & product == prod & unit == un][[col]]
chk("3.2.1", "Darayya QFED fire PM2.5, event day", 7.8, q("Darayya", "Fire PM2.5 (QFED)", "native_cell", "Event"))
chk("3.2.1", "Darayya GFED fire PM2.5, event day", 0.2, q("Darayya", "Fire PM2.5 (GFED)", "native_cell", "Event"))
chk("3.2.1", "Homs NO2 rise in event cell (%)", 42, 100 * (q("Homs", "HSTCM NO2", "native_cell", "Event") / q("Homs", "HSTCM NO2", "native_cell", "Before") - 1), 0)
bf <- function(nm, un) s5c[event_name %like% nm & unit == un & months_from_event == 0]$anomaly
chk("3.2.1", "Darayya PM2.5 anomaly within 5 km", 7.1, bf("Darayya", "5 km")); chk("3.2.1", "Homs PM2.5 anomaly within 5 km", -9.9, bf("Homs", "5 km"))
chk("3.2.1", "Khan Shaykhun PM2.5 anomaly within 5 km", 0.0, bf("Ma'arat", "5 km"))
dar <- merge(m[district == "Darayya" & month_date >= war_start, .(month_date, pm25_anomaly)], cp[district == "Darayya", .(month_date, ucdp_events)], by = "month_date")
chk("3.2.1", "Darayya UCDP events, Nov 2012", 84, dar[month_date == as.Date("2012-11-01")]$ucdp_events, 0)
chk("3.2.1", "Rank of Nov 2012 among Darayya war months, UCDP events", 3, rank(-dar$ucdp_events)[dar$month_date == as.Date("2012-11-01")], 0)
chk("3.2.1", "Rank of Nov 2012 among Darayya war months, PM2.5 anomaly", 11, rank(-dar$pm25_anomaly)[dar$month_date == as.Date("2012-11-01")], 0)

# ---- Section 3.2.2: long-duration processes (Table S3a) ----
a <- function(nm, col) s3a[`Case study` %like% nm][[col]]
for (x in list(c("Yarmouk", 1.2, 2.4), c("Deir-ez-Zor", 1.6, 6.6), c("Baniyas", -1.1, 0.4), c("Homs refinery", 2.9, -1.5),
               c("Essential services", 3.3, 1.2), c("Raqqa", 0.9, 1.9), c("Sugar", -2.8, -0.4), c("Shaykh Najjar", 3.9, 1.9))) {
  chk("3.2.2", paste(x[1], "event-period anomaly"), as.numeric(x[2]), a(x[1], "event_anom"))
  chk("3.2.2", paste(x[1], "rest-of-war anomaly"), as.numeric(x[3]), a(x[1], "rest_anom"))
}
chk("3.2.2", "al-Malikiyah whole-war anomaly", 2.5, a("al-Malikiyah", "war_anom"))

# ---- Section 3.3: conflict events (Table S4) ----
r <- function(sp, out, tm, col = "est") reg[spec == sp & outcome == out & term %like% tm][[col]]
M <- "UCDP events (main)"
w2 <- cp[month_date >= war_start & month_date <= war_end]
chk("2.3", "UCDP events, Mar 2011 - Dec 2024", 74825, sum(w2$ucdp_events), 0)
chk("S1.5.4", "UCDP deaths, Mar 2011 - Dec 2024", 275387, sum(w2$ucdp_deaths), 0)
chk("3.3", "90th percentile of events per district-month", 20, quantile(w2$ucdp_events, 0.9), 0)
chk("3.3", "Fire detections, same month (SD)", 0.042, r(M, "Active fires (log1p)", "Same"), 3)
chk("3.3", "Fire detections, same month, q", 0.002, r(M, "Active fires (log1p)", "Same", "q_bh"), 3)
chk("3.3", "Fire detections, cumulative (SD)", 0.064, r(M, "Active fires (log1p)", "Cumul"), 3)
chk("3.3", "FRP, same month (SD)", 0.042, r(M, "FRP (log1p)", "Same"), 3)
chk("3.3", "FRP, cumulative (SD)", 0.060, r(M, "FRP (log1p)", "Cumul"), 3)
chk("3.3", "PM2.5, cumulative (ug/m3)", -0.20, r("UCDP events (main), ug/m3", "PM2.5 anomaly (ACAG)", "Cumul"), 2)
chk("3.3", "PM2.5 for 20 events vs none (ug/m3)", -0.6, r("UCDP events (main), ug/m3", "PM2.5 anomaly (ACAG)", "Cumul") * log(21))
no2 <- reg[spec == M & outcome == "NO2 (HSTCM, log)" & term %like% "Cumul"]
chk("3.3", "HSTCM NO2, cumulative (%)", -0.8, 100 * (exp(no2$est * no2$sd_outcome) - 1))
chk("3.3", "Sentinel-5P CO, cumulative (SD)", -0.026, r(M, "Sentinel-5P CO", "Cumul"), 3)
chk("3.3", "Sentinel-5P CO, cumulative, q", 0.002, r(M, "Sentinel-5P CO", "Cumul", "q_bh"), 3)
chk("3.3", "FRP, same month, q", 0.005, r(M, "FRP (log1p)", "Same", "q_bh"), 3)
chk("3.3", "Fire detections and FRP, cumulative, q", 0.002, max(r(M, "Active fires (log1p)", "Cumul", "q_bh"), r(M, "FRP (log1p)", "Cumul", "q_bh")), 3)
chk("3.3", "PM2.5, cumulative, q", 0.052, r(M, "PM2.5 anomaly (ACAG)", "Cumul", "q_bh"), 3)
chk("3.3", "HSTCM NO2, cumulative, q", 0.03, r(M, "NO2 (HSTCM, log)", "Cumul", "q_bh"), 2)
chk("3.3", "Fire detections, placebo lead (SD)", 0.028, r(M, "Active fires (log1p)", "Lead"), 3)
chk("3.3", "Fire detections, placebo lead, q", 0.10, r(M, "Active fires (log1p)", "Lead", "q_bh"), 2)
chk("3.3", "FRP, placebo lead (SD)", 0.023, r(M, "FRP (log1p)", "Lead"), 3)
chk("3.3", "FRP, placebo lead, q", 0.15, r(M, "FRP (log1p)", "Lead", "q_bh"), 2)
chk("S2", "Fire detections lead with deaths, q", 0.07, r("UCDP fatalities", "Active fires (log1p)", "Lead", "q_bh"), 2)
chk("S2", "FRP lead with deaths, q", 0.10, r("UCDP fatalities", "FRP (log1p)", "Lead", "q_bh"), 2)
NS <- "UCDP events (main), fires without static sources"
if (NS %in% reg$spec) {
  chk("S2", "Fire detections without static sources, same month (SD)", 0.051, r(NS, "Active fires, no static sources (log1p)", "Same"), 3)
  chk("S2", "FRP without static sources, same month (SD)", 0.047, r(NS, "FRP, no static sources (log1p)", "Same"), 3)
}
u <- function(id, col) uc[ID == id][[col]]
chk("3.3", "C2 UCDP events/month, event period", 84, u("C2", "UCDP events per month, event period"), 0)
chk("3.3", "C4 UCDP events/month, event period", 74, u("C4", "UCDP events per month, event period"), 0)
chk("3.3", "C12 UCDP events/month, event period", 111, u("C12", "UCDP events per month, event period"), 0)
chk("3.3", "C5 UCDP events/month, event period", 0.5, u("C5", "UCDP events per month, event period"))
chk("3.3", "C11 UCDP events/month, rest of war", 30, u("C11", "UCDP events per month, rest of war"), 0)

# ---- Section 4.2 / S1.2 / S1.5.4: district sizes, UCDP coverage, two-way clustered errors ----
gf <- file.path(tab_dir, "district_vs_grid_cells.csv")
if (file.exists(gf)) {
  gc <- fread(gf)
  chk("4.2", "Districts smaller than one 0.25-degree cell", 21, sum(gc$smaller_than_025), 0)
  chk("S1.2", "Median district area (km2)", 1286, median(gc$area_km2), 0)
  chk("S1.2", "District area, lower quartile (km2)", 572, quantile(gc$area_km2, 0.25), 0)
  chk("S1.2", "District area, upper quartile (km2)", 3053, quantile(gc$area_km2, 0.75), 0)
}
cf <- file.path(tab_dir, "conflict_event_coverage.csv")
if (file.exists(cf)) {
  cv <- fread(cf)[source == "UCDP GED"]
  chk("S1.5.4", "UCDP events recorded in Syria", 88289, cv$n_raw, 0)
  chk("S1.5.4", "UCDP events kept", 75170, cv$n_kept, 0)
  chk("S1.5.4", "Share of UCDP deaths in kept events", 0.67, cv$deaths_kept_share, 2)
}
if ("se_2way" %in% names(reg) && any(!is.na(reg$se_2way))) {
  tw <- reg[spec == M & !is.na(se_2way), se_2way / se]
  chk("S1.5.4", "Two-way clustered SE, largest increase (%)", 39, 100 * (max(tw) - 1), 0)
  chk("S1.5.4", "Two-way clustered SE, largest decrease (%)", -24, 100 * (min(tw) - 1), 0)
}

out <- rbindlist(checks)
fwrite(out, file.path(tab_dir, "paper_number_check.csv"))
print(out, nrows = 200)
message("\n", sum(out$status == "OK"), " of ", nrow(out), " numbers match the paper.",
        if (any(out$status != "OK")) " Rows marked DIFFERS need a look." else "")

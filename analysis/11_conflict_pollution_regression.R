# ============================================================
# 11_conflict_pollution_regression.R — district-month panel regressions
# of satellite-derived metrics on conflict events (Section 3.3).
#
#   y[d,t] = b(-1) X[d,t+1] + b0 X[d,t] + b1 X[d,t-1] + b2 X[d,t-2]
#            + a[d, calendar month] + g[year-month] + e[d,t]
#
#   X  = log(1 + events) in district d and month t (UCDP GED; ACLED as check)
#   a  = district x calendar-month fixed effects (each district's own seasonal cycle)
#   g  = year-month fixed effects (national shocks: regional dust and meteorology,
#        product changes such as the 2020 step in fire-attributable PM2.5)
#   The lead X[t+1] is a placebo: pollution should not respond to next month's events.
#   SEs clustered by district (62 clusters); two-way (district and year-month)
#   clustered SEs as a robustness check when fixest is installed (column se_2way). Outcomes are standardised (SD units over the estimation
#   sample) so coefficients are comparable; PM2.5 is also reported in ug/m3.
#   Benjamini-Hochberg q-values across all outcome x coefficient tests in each spec.
#
# Inputs : <panel_dir>/monthly_district_panel.rds   (01_build_event_panels.R)
#          <panel_dir>/conflict_district_month.rds  (10_conflict_event_panel.R)
# Outputs: <tab_dir>/Table_S4_conflict_regression.csv (+ .docx if flextable installed)
#          <fig_dir>/Figure_S9_conflict_regression.png/.pdf
# ============================================================
if (!exists("war_start")) source("00_config.R")
suppressPackageStartupMessages(library(sf))
have_fixest <- requireNamespace("fixest", quietly = TRUE)
if (!have_fixest && !requireNamespace("estimatr", quietly = TRUE))
  stop("Install fixest (preferred) or estimatr: install.packages('fixest')")
message("Estimator: ", if (have_fixest) "fixest::feols" else "estimatr::lm_robust")

mp <- readRDS(file.path(panel_dir, "monthly_district_panel.rds"))
cp <- readRDS(file.path(panel_dir, "conflict_district_month.rds"))
dt <- merge(mp, cp, by = c("district", "month_date"), all.x = TRUE)
setorder(dt, district, month_date)

# ---- spatial spillover: events in neighbouring (contiguous) districts ----
adm2 <- st_make_valid(st_read(Sys.getenv("SYRIA_ADM2_SHP",
          unset = file.path(syria_dir, "Syria_shp.shp", "syr_admin2.shp")), quiet = TRUE))
sf_use_s2(FALSE)
nb <- st_touches(adm2)
nb_dt <- rbindlist(lapply(seq_along(nb), function(i)
  data.table(district = adm2$adm2_name[i], neighbour = adm2$adm2_name[nb[[i]]])))
nbx <- merge(nb_dt, cp[, .(neighbour = district, month_date, ucdp_events)], by = "neighbour", allow.cartesian = TRUE)
nbx <- nbx[, .(ucdp_events_nb = sum(ucdp_events)), by = .(district, month_date)]
dt <- merge(dt, nbx, by = c("district", "month_date"), all.x = TRUE)

# ---- exposures (log1p counts) with lead and lags ----
exposures <- c(ucdp = "ucdp_events", ucdp_deaths = "ucdp_deaths", ucdp_prec12 = "ucdp_events_prec12",
               acled = "acled_events", acled_remote = "acled_remote")
exposures <- exposures[exposures %in% names(dt)]
for (v in c(exposures, "ucdp_events_nb")) {
  dt[, paste0(v, "_l0") := log1p(get(v))]
  dt[, paste0(v, "_f1") := shift(get(paste0(v, "_l0")), 1, type = "lead"), by = district]
  dt[, paste0(v, "_l1") := shift(get(paste0(v, "_l0")), 1, type = "lag"),  by = district]
  dt[, paste0(v, "_l2") := shift(get(paste0(v, "_l0")), 2, type = "lag"),  by = district]
}
dt[, `:=`(dm = paste(district, month(month_date)), ym = format(month_date, "%Y-%m"),
          tm = (year(month_date) - 2000L) * 12L + month(month_date))]

# ---- outcomes: variable, transform, period covered ----
outcomes <- list(
  list(name = "PM2.5 anomaly (ACAG)",     var = "pm25_anomaly",  f = identity, from = "2011-03", to = "2024-12"),
  list(name = "NO2 (HSTCM, log)",         var = "Daily NO2",     f = log,      from = "2011-03", to = "2022-12"),
  list(name = "Fire-attributable PM2.5",  var = "Fire PM2.5",    f = identity, from = "2011-03", to = "2019-12"),
  list(name = "Active fires (log1p)",     var = "Fire count",    f = log1p,    from = "2011-03", to = "2024-12"),
  list(name = "FRP (log1p)",              var = "FRP",           f = log1p,    from = "2011-03", to = "2024-12"),
  list(name = "Surface O3",               var = "Daily O3",      f = identity, from = "2013-01", to = "2022-12"),
  list(name = "Sentinel-5P NO2",          var = "Sentinel NO2",  f = identity, from = "2018-07", to = "2024-12"),
  list(name = "Sentinel-5P CO",           var = "Sentinel CO",   f = identity, from = "2018-07", to = "2024-12"),
  list(name = "Sentinel-5P SO2",          var = "Sentinel SO2",  f = identity, from = "2018-12", to = "2024-12"),
  list(name = "Sentinel-5P HCHO",         var = "Sentinel HCHO", f = identity, from = "2018-12", to = "2024-12")
)

# ---- estimator wrapper (same point estimates either way; CR1 cluster SEs) ----
fit_fe <- function(y, rhs, data) {
  fml <- as.formula(paste(y, "~", paste(rhs, collapse = " + ")))
  if (have_fixest) {
    m <- fixest::feols(as.formula(paste(y, "~", paste(rhs, collapse = " + "), "| dm + ym")),
                       data = data, cluster = ~district, warn = FALSE, notes = FALSE)
    # robustness: two-way clustering by district and year-month (allows correlation
    # across districts within the same month, e.g. shared dust or smoke episodes)
    dk <- tryCatch(summary(m, cluster = ~ district + ym)$se,
                   error = function(e) rep(NA_real_, length(coef(m))))
    list(b = coef(m), V = vcov(m), n = nobs(m), se_2way = dk, df = uniqueN(data$district) - 1)
  } else {
    m <- estimatr::lm_robust(fml, data = data, fixed_effects = ~ dm + ym, clusters = district, se_type = "stata")
    list(b = coef(m), V = vcov(m), n = m$nobs, se_2way = rep(NA_real_, length(coef(m))), df = m$nclusters - 1)
  }
}
tidy_fit <- function(f, terms_out, combos) {
  b <- f$b; V <- f$V
  out <- rbindlist(lapply(names(terms_out), function(tn) {
    k <- terms_out[[tn]]; if (!k %in% names(b)) return(NULL)
    data.table(term = tn, est = b[[k]], se = sqrt(V[k, k]), se_2way = f$se_2way[match(k, names(b))])
  }))
  for (cn in names(combos)) {                     # cumulative effect over lags 0-2
    k <- combos[[cn]]; k <- k[k %in% names(b)]; w <- rep(1, length(k))
    out <- rbind(out, data.table(term = cn, est = sum(b[k]), se = sqrt(drop(t(w) %*% V[k, k] %*% w)), se_2way = NA_real_))
  }
  out[, `:=`(t = est / se, p = 2 * pt(-abs(est / se), df = f$df), n = f$n)]
  out
}

run_spec <- function(spec_name, x, extra = character(0), standardise = TRUE) {
  rbindlist(lapply(outcomes, function(o) {
    if (!o$var %in% names(dt)) return(NULL)
    d <- dt[month_date >= as.Date(paste0(o$from, "-01")) & month_date <= as.Date(paste0(o$to, "-01"))]
    if (grepl("^acled", x)) d <- d[!is.na(get(paste0(x, "_l2")))]          # ACLED coverage only
    yv <- suppressWarnings(o$f(as.numeric(d[[o$var]])))
    yv[!is.finite(yv)] <- NA
    sdy <- sd(yv, na.rm = TRUE)
    d[, y := if (standardise) yv / sdy else yv]
    rhs <- c(paste0(x, c("_f1", "_l0", "_l1", "_l2")), extra)
    d <- d[complete.cases(d[, c("y", rhs), with = FALSE])]
    if (nrow(d) < 200 || uniqueN(d$district) < 10) return(NULL)
    f <- tryCatch(fit_fe("y", rhs, d), error = function(e) { message(o$name, ": ", conditionMessage(e)); NULL })
    if (is.null(f)) return(NULL)
    terms_out <- setNames(rhs, c("Lead (t+1, placebo)", "Same month (t)", "Lag 1 (t-1)", "Lag 2 (t-2)",
                                 if (length(extra)) "Neighbouring districts (t)" else NULL))
    r <- tidy_fit(f, terms_out, list("Cumulative (t to t-2)" = paste0(x, c("_l0", "_l1", "_l2"))))
    r[, `:=`(spec = spec_name, outcome = o$name, units = if (standardise) "SD of outcome" else "outcome units",
             sd_outcome = sdy, period = paste(o$from, "to", o$to), districts = uniqueN(d$district))]
    r
  }))
}

specs <- list(
  list(name = "UCDP events (main)",              x = "ucdp_events"),
  list(name = "UCDP events + neighbours",        x = "ucdp_events", extra = "ucdp_events_nb_l0"),
  list(name = "UCDP fatalities",                 x = "ucdp_deaths"),
  list(name = "UCDP events, location <= 25 km",  x = "ucdp_events_prec12"),
  list(name = "ACLED violent events (2017-)",    x = "acled_events"),
  list(name = "ACLED explosions/remote violence (2017-)", x = "acled_remote")
)
specs <- Filter(function(s) paste0(s$x, "_l0") %in% names(dt), specs)
res <- rbindlist(lapply(specs, function(s) run_spec(s$name, s$x, if (is.null(s$extra)) character(0) else s$extra)))
# PM2.5 in ug/m3 for the text
res_pm <- run_spec("UCDP events (main), ug/m3", "ucdp_events", standardise = FALSE)[outcome == "PM2.5 anomaly (ACAG)"]
res <- rbind(res, res_pm)
# robustness: fire products without FIRMS static sources (type 2: gas flares and other persistent heat sources)
if ("Fire count (no static)" %in% names(dt)) {
  outcomes_all <- outcomes
  outcomes <- list(list(name = "Active fires, no static sources (log1p)", var = "Fire count (no static)", f = log1p, from = "2011-03", to = "2024-12"),
                   list(name = "FRP, no static sources (log1p)",          var = "FRP (no static)",        f = log1p, from = "2011-03", to = "2024-12"))
  res <- rbind(res, run_spec("UCDP events (main), fires without static sources", "ucdp_events"))
  outcomes <- outcomes_all
}
res[, q_bh := p.adjust(p, method = "BH"), by = spec]
res[, `:=`(ci_lo = est - 1.96 * se, ci_hi = est + 1.96 * se)]
setcolorder(res, c("spec", "outcome", "term", "est", "se", "ci_lo", "ci_hi", "p", "q_bh", "se_2way", "n", "districts", "period", "units"))
fwrite(res, file.path(tab_dir, "Table_S4_conflict_regression.csv"))
# copy kept in the repository (results/), cited in the Table S4 caption
if (dir.exists(file.path("..", "results"))) fwrite(res, file.path("..", "results", "Table_S4_conflict_regression.csv"))

# ---- Figure S9: coefficients by lag, main UCDP spec and ACLED check ----
term_levels <- c("Lead (t+1, placebo)", "Same month (t)", "Lag 1 (t-1)", "Lag 2 (t-2)", "Cumulative (t to t-2)")
pd <- res[spec %in% c("UCDP events (main)", "ACLED violent events (2017-)") & term %in% term_levels]
pd[, `:=`(term = factor(term, levels = rev(term_levels)),
          outcome = factor(outcome, levels = sapply(outcomes, `[[`, "name")),
          sig = fifelse(q_bh < 0.05, "q < 0.05 (BH)", "not significant"))]
p <- ggplot(pd, aes(est, term, colour = spec, shape = sig)) +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_pointrange(aes(xmin = ci_lo, xmax = ci_hi), position = position_dodge(width = 0.6), size = 0.25) +
  scale_shape_manual(values = c("q < 0.05 (BH)" = 16, "not significant" = 1)) +
  scale_colour_manual(values = c("UCDP events (main)" = "#0072B2", "ACLED violent events (2017-)" = "#D55E00")) +
  facet_wrap(~ outcome, ncol = 5, labeller = label_wrap_gen(18)) +
  labs(x = "Change in outcome (SD) per one-unit increase in log(1 + conflict events)", y = NULL) +
  theme_pub(8, show_legend = TRUE) + theme(legend.box = "vertical")
save_plot(p, "Figure_S9_conflict_regression", width = 12, height = 6)

# ---- Word table (main spec, contemporaneous + cumulative + placebo) ----
if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  wt <- res[spec == "UCDP events (main)" & term %in% c("Lead (t+1, placebo)", "Same month (t)", "Cumulative (t to t-2)")]
  wt[, cell := sprintf("%.3f (%.3f)%s", est, se, fifelse(q_bh < 0.01, "**", fifelse(q_bh < 0.05, "*", "")))]
  ww <- dcast(wt, outcome + n + period ~ term, value.var = "cell")
  ft <- flextable::autofit(flextable::flextable(ww))
  ft <- flextable::add_footer_lines(ft, paste(
    "Coefficients on log(1 + UCDP events) in SD units of each outcome; district-clustered SEs in parentheses.",
    "Fixed effects: district x calendar month and year-month. * q < 0.05, ** q < 0.01 (Benjamini-Hochberg across outcomes and terms)."))
  doc <- flextable::body_add_flextable(officer::read_docx(), ft)
  print(doc, target = file.path(tab_dir, "Table_S4_conflict_regression.docx"))
}
message("Conflict regressions: ", nrow(res), " estimates written to ", tab_dir)

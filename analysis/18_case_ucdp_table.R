# ============================================================
# 18_case_ucdp_table.R — UCDP conflict events in each case-study district
# during its documented event period vs the rest of the war.
# New column(s) for Table S1: links the case studies (Section 3.2) to the
# systematic UCDP analysis (Section 3.3), checks the case-study dating
# against an independent source, and shows which cases UCDP cannot see
# (non-violent economic and infrastructure processes).
# Inputs : <panel_dir>/conflict_district_month.rds (10_), events (00_config_v2.R)
# Output : <tab_dir>/Table_S1_ucdp_events_by_case.csv (+ .docx)
# ============================================================
if (!exists("war_start")) source("00_config_v2.R")
cp <- readRDS(file.path(panel_dir, "conflict_district_month.rds"))
case_ids <- c("Ma'arat al-Nu'man incendiary attack" = "C1", "Darayya incendiary attack" = "C2",
  "Homs civilian evacuations" = "C3", "Siege of Yarmouk Camp" = "C4",
  "Informal oil production, al-Malikiyah" = "C5", "Informal oil production, Deir-ez-Zor" = "C6",
  "Baniyas power station and refinery operations" = "C7", "Homs refinery operations" = "C8",
  "Essential services disrupted, Ma'arat al-Nu'man" = "C9", "ISIS occupation of Raqqa" = "C10",
  "Sugar production, Homs" = "C11", "Shaykh Najjar Industrial City operations" = "C12")

tab <- rbindlist(lapply(seq_len(nrow(events)), function(i) {
  x <- events[i]; s <- floor_date(x$event_start, "month"); e <- floor_date(x$event_end, "month")
  d <- cp[district == x$district & month_date >= war_start & month_date <= war_end]
  inn <- d$month_date >= s & d$month_date <= e
  data.table(ID = case_ids[[x$event_name]], `Case study` = x$event_name, District = x$district,
             `Event months` = sum(inn),
             `UCDP events per month, event period` = round(mean(d$ucdp_events[inn]), 1),
             `UCDP events per month, rest of war` = if (any(!inn)) round(mean(d$ucdp_events[!inn]), 1) else NA_real_,
             `UCDP deaths, event period` = sum(d$ucdp_deaths[inn]))
}))
tab[, ratio := round(`UCDP events per month, event period` / `UCDP events per month, rest of war`, 1)]
tab[, `UCDP coverage` := fifelse(`UCDP events per month, event period` < 1, "Little or no recorded violence (process not captured by UCDP)",
                         fifelse(is.na(ratio), "Event period is the whole war",
                         fifelse(ratio >= 1.5, "More violence than rest of war", "Similar to rest of war")))]
tab[, ratio := NULL]
tab[, num := as.integer(sub("C", "", ID))]; setorder(tab, num); tab[, num := NULL]
fwrite(tab, file.path(tab_dir, "Table_S1_ucdp_events_by_case.csv"))
if (requireNamespace("flextable", quietly = TRUE) && requireNamespace("officer", quietly = TRUE)) {
  ft <- flextable::fontsize(flextable::autofit(flextable::flextable(tab)), size = 8, part = "all")
  ft <- flextable::add_footer_lines(ft, paste("UCDP Georeferenced Event Dataset v26.1; events located to a district or better",
    "and dated to within a month, assigned to districts by coordinates. Rest of war = March 2011-December 2024 outside the event period."))
  print(flextable::body_add_flextable(officer::read_docx(), ft), target = file.path(tab_dir, "Table_S1_ucdp_events_by_case.docx"))
}
print(tab)

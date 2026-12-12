# Air pollution in Syria's war, 2000-2024 \u2014 Shiny explorer
# Companion to Danielak, deSouza & Koontz, "Understanding air pollution in conflict
# landscapes: insights from the Syrian civil war".
# Data bundle: ../analysis/17_shiny_data.R writes shiny/data/.
# Deploy: Posit Connect Cloud (see README.md in this folder).

library(shiny)
library(bslib)
library(plotly)
library(data.table)
library(DT)
library(ggplot2)
invisible(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE))

# ---------------- data ----------------
addResourcePath("appdata", "data")
geo_props <- local({
  g <- jsonlite::read_json("data/districts.geojson")
  rbindlist(lapply(g$features, function(f) as.data.table(f$properties)))
})
monthly <- as.data.table(readRDS("data/monthly.rds"))
cases   <- as.data.table(readRDS("data/cases.rds"))
acute   <- as.data.table(readRDS("data/acute_daily.rds"))
phases  <- as.data.table(readRDS("data/phases.rds"))
reg     <- if (file.exists("data/regression.rds")) as.data.table(readRDS("data/regression.rds")) else NULL

months    <- sort(unique(monthly$month_date))
districts <- sort(unique(monthly$district))
setkey(monthly, district, month_date)

VARS <- setNames(
  c("pm25_anomaly", "pm25", "no2", "fire_pm25", "fire_count", "frp", "o3", "s5p_no2", "s5p_co", "s5p_so2", "s5p_hcho", "ucdp_events", "ucdp_deaths"),
  c("PM2.5 compared with pre-war (\u00b5g/m\u00b3)",
    "PM2.5 (\u00b5g/m\u00b3)",
    "Nitrogen dioxide, NO\u2082 (10\u00b9\u2075 molecules/cm\u00b2)",
    "Smoke from fires, PM2.5 (\u00b5g/m\u00b3)",
    "Fires detected (per month)",
    "Fire intensity, FRP (MW per month)",
    "Ozone, O\u2083 (\u00b5g/m\u00b3)",
    "Nitrogen dioxide, Sentinel-5P (mol/m\u00b2)",
    "Carbon monoxide, Sentinel-5P (mol/m\u00b2)",
    "Sulfur dioxide, Sentinel-5P (mol/m\u00b2)",
    "Formaldehyde, Sentinel-5P (mol/m\u00b2)",
    "Conflict events (UCDP)",
    "Conflict deaths (UCDP)"))
VARS <- VARS[VARS %in% names(monthly)]
var_label <- setNames(names(VARS), VARS)
DIVERGING <- c("pm25_anomaly")
# pollutants that can be shown on the case-study chart, and the ones suited to each pathway
CASE_VARS <- VARS[!VARS %in% c("ucdp_events", "ucdp_deaths")]
SHORT_LAB <- c(pm25_anomaly = "PM2.5 vs pre-war", pm25 = "PM2.5", no2 = "NO\u2082", fire_pm25 = "Smoke PM2.5",
               fire_count = "Fires detected", frp = "Fire intensity (FRP)", o3 = "Ozone", s5p_no2 = "NO\u2082 (Sentinel-5P)",
               s5p_co = "CO (Sentinel-5P)", s5p_so2 = "SO\u2082 (Sentinel-5P)", s5p_hcho = "HCHO (Sentinel-5P)")
VAR_COLS <- c(pm25_anomaly = "#111827", pm25 = "#92400e", no2 = "#0072B2", fire_pm25 = "#D55E00", fire_count = "#CC79A7",
              frp = "#E69F00", o3 = "#56B4E9", s5p_no2 = "#009E73", s5p_co = "#6b7280", s5p_so2 = "#A6761D", s5p_hcho = "#7570B3")
SUGGESTED <- list("Fire" = c("fire_count", "frp", "fire_pm25", "s5p_co"),
                  "Transportation" = c("no2", "s5p_no2", "pm25_anomaly"),
                  "Oil / energy" = c("frp", "s5p_so2", "no2", "pm25_anomaly"),
                  "Essential service disruptions" = c("no2", "s5p_no2", "pm25_anomaly"),
                  "Industrial activity" = c("pm25_anomaly", "no2", "s5p_co"))
ACUTE_VARS <- setNames(c("fire_pm25", "no2", "frp"),
  c("Smoke from fires, PM2.5 (\u00b5g/m\u00b3)", "Nitrogen dioxide, NO\u2082 (10\u00b9\u2075 molecules/cm\u00b2)", "Fire intensity, FRP (MW)"))
PHASES <- setNames(c("early", "frag", "recon", "post2020"),
  c("Early conflict (Mar 2011\u20132013)", "Fragmentation / ISIS expansion (2014\u20132016)", "Reconsolidation / late conflict (2017\u20132019)", "Post-2020 conflict period (2020\u20132024)"))
PATHWAY_COLS <- c("Fire" = "#D55E00", "Transportation" = "#0072B2", "Oil / energy" = "#CC79A7",
                  "Essential service disruptions" = "#009E73", "Industrial activity" = "#E69F00")
SEQ <- list(c(0, "#0d0887"), c(0.17, "#5c01a6"), c(0.33, "#9c179e"), c(0.5, "#cc4778"),
            c(0.67, "#ed7953"), c(0.83, "#fdb42f"), c(1, "#f0f921"))
DIV <- list(c(0, "#2166ac"), c(0.17, "#67a9cf"), c(0.33, "#d1e5f0"), c(0.5, "#f7f7f7"),
            c(0.67, "#fddbc7"), c(0.83, "#ef8a62"), c(1, "#b2182b"))
SPEC_LABELS <- c("UCDP events (main)" = "Number of events (main analysis)",
                 "UCDP events + neighbours" = "Also counting events in neighbouring districts",
                 "UCDP fatalities" = "Number of deaths instead of events",
                 "UCDP events, location <= 25 km" = "Only precisely located events",
                 "UCDP events (main), fires without static sources" = "Fires without gas flares and other fixed heat sources",
                 "ACLED violent events (2017-)" = "ACLED events, 2017\u20132024",
                 "ACLED explosions/remote violence (2017-)" = "ACLED bombing and shelling, 2017\u20132024")
TERM_LABELS <- c("Lead (t+1, placebo)" = "Next month (check)", "Same month (t)" = "Same month",
                 "Lag 1 (t-1)" = "One month later", "Lag 2 (t-2)" = "Two months later",
                 "Cumulative (t to t-2)" = "Total over three months", "Neighbouring districts (t)" = "Neighbouring districts")
OUTCOME_LABELS <- c("PM2.5 anomaly (ACAG)" = "PM2.5", "NO2 (HSTCM, log)" = "Nitrogen dioxide (NO\u2082)",
                    "Fire-attributable PM2.5" = "Smoke from fires", "Active fires (log1p)" = "Fires detected",
                    "FRP (log1p)" = "Fire intensity (FRP)", "Surface O3" = "Ozone",
                    "Active fires, no static sources (log1p)" = "Fires detected", "FRP, no static sources (log1p)" = "Fire intensity (FRP)",
                    "Sentinel-5P NO2" = "NO\u2082 (Sentinel-5P)", "Sentinel-5P CO" = "Carbon monoxide (Sentinel-5P)",
                    "Sentinel-5P SO2" = "Sulphur dioxide (Sentinel-5P)", "Sentinel-5P HCHO" = "Formaldehyde (Sentinel-5P)")
lab_or <- function(x, map) ifelse(x %in% names(map), map[x], x)
METRIC_LABELS <- c("Fire PM2.5" = "smoke from fires (fire-attributable PM2.5)", "Daily NO2" = "nitrogen dioxide (NO\u2082)",
                   "Monthly PM2.5 anomaly" = "monthly PM2.5 compared with pre-war levels")
national <- monthly[, lapply(.SD, function(x) mean(x, na.rm = TRUE)), by = month_date,
                    .SDcols = setdiff(names(monthly), c("district", "month_date"))]
setorder(national, month_date)
gov_of <- setNames(geo_props$governorate, geo_props$name)
PATHWAYS <- names(PATHWAY_COLS)
start_t <- max(1, match(as.Date("2014-02-01"), months))
stat_row <- function(items) div(class = "stats", lapply(names(items), function(k) div(class = "stat", div(class = "k", k), div(class = "v", items[[k]]))))
fmt <- function(x, d = 1) ifelse(is.na(x), "\u2014", formatC(x, format = "f", digits = d, big.mark = ","))
fmt_s <- function(x, d = 1) ifelse(is.na(x), "\u2014", paste0(ifelse(x > 0, "+", ""), formatC(x, format = "f", digits = d)))
digits_for <- function(v) switch(v, no2 = 2, fire_pm25 = 2, s5p_no2 = 6, s5p_co = 4, fire_count = 0, frp = 0,
                                 ucdp_events = 0, ucdp_deaths = 0, 1)

value_range <- function(v) {
  if (v == "__phase") x <- unlist(phases[, -1]) else x <- monthly[[v]]
  q <- quantile(x, c(0.02, 0.98), na.rm = TRUE)
  if (v %in% c(DIVERGING, "__phase")) { m <- max(abs(q)); q <- c(-m, m) }
  if (diff(q) == 0) q[2] <- q[1] + 1
  q
}
floor_month <- function(d) as.Date(format(d, "%Y-%m-01"))
roll12 <- function(x) {
  n <- length(x); out <- rep(NA_real_, n)
  for (k in seq_len(n)) { w <- x[max(1, k - 6):min(n, k + 5)]; if (sum(!is.na(w)) >= 9) out[k] <- mean(w, na.rm = TRUE) }
  out
}

# ---------------- UI ----------------
theme <- bs_theme(version = 5, bg = "#fbfaf7", fg = "#1f2328", primary = "#b45309", secondary = "#5b6168",
                  base_font = font_collection("Source Sans 3", "Segoe UI", "system-ui", "sans-serif"),
                  heading_font = font_collection("Source Serif 4", "Georgia", "serif"))
css <- "
  .irs--shiny .irs-min, .irs--shiny .irs-max, .irs--shiny .irs-single, .irs--shiny .irs-grid-text { display: none; }
  .month-label { font-size: 1.35rem; font-weight: 700; font-variant-numeric: tabular-nums; }
  .case-desc { color: var(--bs-secondary); }
  .small-note { font-size: .85rem; color: var(--bs-secondary); }
  .takeaways li { margin-bottom: .6rem; }
  .vis { border-radius: 8px; padding: 10px 14px; height: 100%; }
  .vis h5 { font-size: 1rem; font-weight: 700; margin-bottom: .4rem; }
  .vis ul { padding-left: 1.1rem; margin: 0; font-size: .92rem; }
  .vis-yes { background: #e8f3ec; } .vis-partly { background: #fbf1df; } .vis-no { background: #f3e6e6; }
  table.guide td, table.guide th { font-size: .9rem; vertical-align: top; padding: 6px 8px; }
  .stats { display: grid; grid-template-columns: repeat(auto-fit, minmax(130px, 1fr)); gap: 8px; margin-bottom: 8px; }
  .stat { border: 1px solid rgba(0,0,0,.12); border-radius: 8px; padding: 8px 10px; background: rgba(255,255,255,.6); }
  .stat .k { font-size: .8rem; color: var(--bs-secondary); }
  .stat .v { font-size: 1.2rem; font-weight: 700; font-variant-numeric: tabular-nums; }
"

takeaways_ui <- tags$ol(class = "takeaways",
  tags$li(strong("Satellites can see large fires, but not every fire."), " The May 2019 incendiary attack near Khan Shaykhun (C1) shows up clearly: 127 fire detections in one day, more than in the whole week before. The November 2012 attack in Darayya (C2) left no fire detection on the day itself, only two small ones four and five days later, and the smoke signal there appears in only one of the two fire-emission inventories."),
  tags$li(strong("Fire detections are the best signal of violence; PM2.5 is not."), " Across all 62 districts, months with more fighting had more fires detected from space. Monthly PM2.5 did not rise, even within 5 km of the events we studied, because dust, weather and regional pollution swamp short, local bursts."),
  tags$li(strong("On average, war lowered pollution slightly after fighting."), " PM2.5, nitrogen dioxide and carbon monoxide were a little lower in the two months after violence, consistent with people leaving and economic activity stopping. The effect is small, about 0.6 \u00b5g/m\u00b3 of PM2.5 in a district-month with 20 conflict events."),
  tags$li(strong("Pollution moved with people."), " PM2.5 rose above pre-war levels in 61 of 62 districts early in the war. By 2020\u20132024, the largest increases were in northern border districts that took in displaced people (Harim +4.7, Ain Al Arab +4.5, Al Bab +4.4 \u00b5g/m\u00b3) and in the eastern oil belt, while central and southern districts fell below pre-war levels."),
  tags$li(strong("No single pollutant is enough."), " Each kind of conflict process shows up in a different measurement (see the table on the Case studies page). Researchers need several, chosen to match the process they are studying."),
  tags$li(strong("Much of war's environmental harm is invisible from space."), " Many small or brief fires, indoor smoke from generators and heaters, chemical attacks, and differences within districts smaller than one grid cell of the coarser products (a third of Syria's districts) cannot be measured this way. Ground monitoring in conflict-affected areas is still badly needed."))

visibility_ui <- layout_columns(col_widths = c(4, 4, 4),
  div(class = "vis vis-yes", h5("Visible from space"),
      tags$ul(tags$li("Large fires from attacks and bombing, as daily fire detections and fire intensity (C1)"),
              tags$li("More fires in months with more fighting, across all districts"),
              tags$li("Lasting changes over years, such as higher PM2.5 in the northern border districts where displaced people settled"))),
  div(class = "vis vis-partly", h5("Partly visible"),
      tags$ul(tags$li("Short changes in traffic, such as the rise in nitrogen dioxide during the Homs evacuation truce (C3), at the edge of what 25 km data can resolve"),
              tags$li("Sieges and lost electricity (C4, C9, C10), where PM2.5 differs from the rest of the war but other changes happen at the same time"),
              tags$li("Oil and energy sites (C5\u2013C8): flares and fires show up, but they are hard to separate from regional pollution"),
              tags$li("Factory closures such as the Hassia sugar plant (C11): PM2.5 in Homs fell below pre-war levels, but the district was already below them and the plant is a small part of it"))),
  div(class = "vis vis-no", h5("Not visible"),
      tags$ul(tags$li("Small or brief urban fires, like the Darayya attack (C2), which left no fire detection on the day"),
              tags$li("Any single event in monthly PM2.5, even within 5 km of where it happened"),
              tags$li("Indoor pollution, generator exhaust at street level, and chemical attacks"),
              tags$li("Anything inside districts smaller than one 25 km grid cell, for the coarser products"))))

guide_table <- data.table(
  `What happened` = c("Fires, bombing and incendiary attacks", "Evacuations, sieges and blocked roads",
                      "Damage to oil infrastructure and makeshift refining", "Power cuts and generator use",
                      "Factories closing and the economy shrinking", "People leaving or arriving"),
  `What to measure` = c("Daily fire detections and fire intensity (VIIRS 375 m, MODIS); smoke PM2.5 and Sentinel-5P carbon monoxide as support",
                        "Nitrogen dioxide, daily (Sentinel-5P at about 5 km from 2018; OMI-based products at 25 km before that)",
                        "Fire intensity (gas flares and refinery fires), Sentinel-5P sulfur dioxide for large sources, nitrogen dioxide",
                        "Nitrogen dioxide; night-time lights would add a direct measure of electricity",
                        "PM2.5 and nitrogen dioxide over years, compared with the same months before the war",
                        "PM2.5 and nitrogen dioxide over years in both the places people left and the places they went"),
  `What we found in Syria` = c("Visible for large fires (C1). At Darayya (C2), nothing on the day of the attack and two small fires days later. Across all districts, fire detections rise with fighting",
                               "A short nitrogen dioxide rise in Homs (C3); siege periods less clear (C4)",
                               "PM2.5 stayed above pre-war levels in the oil belt; individual refinery events hard to isolate (C5\u2013C8)",
                               "Higher nitrogen dioxide with almost no fire detections in Ma'arat al-Nu'man (C9), partly a regional peak",
                               "PM2.5 below pre-war levels after the Hassia factory closed (C11), although Homs was already below them",
                               "Largest increases in northern districts that took in displaced people"),
  `Less useful` = c("Monthly PM2.5", "PM2.5", "Ozone, formaldehyde", "PM2.5", "Short windows of a few months", "Single months"))

ui <- page_navbar(
  id = "nav",
  title = "Air pollution in Syria's war, 2000\u20132024",
  theme = theme, fillable = FALSE,
  header = tags$head(tags$style(HTML(css))),
  nav_panel("Start here",
    layout_columns(col_widths = c(6, 6),
      card(card_header("About this app"),
        p("This app accompanies our paper on air pollution during Syria's civil war. It looks at one question in two ways: did the war change the air Syrians breathed, and can we see that from space?"),
        h5("Twelve case studies"),
        p("Each case study starts with something we know happened: an incendiary attack, a siege, a refinery explosion, a factory that stopped working. We then ask whether it left a mark in the satellite record, and which kind of measurement picked it up. The case studies show how particular events affect the air, but twelve cases can't tell us how common those effects are."),
        h5("Recorded conflict events across Syria"),
        p("For the bigger picture, we took the 74,825 violent events that the UCDP conflict database records between March 2011 and December 2024 and places in a district, and counted them for each district and month. That lets us ask whether, across all of Syria, months with more fighting look different in the satellite data."),
        h5("What they show together"),
        p("Months with more fighting have more fires seen from space, and slightly cleaner air over the next couple of months: a little less fine particulate matter (PM2.5), nitrogen dioxide and carbon monoxide. That is what the case studies suggest too. Attacks cause short, local bursts of burning, while people leaving and the economy shutting down lower pollution more widely. Both effects are small on average."),
        p("The conflict database only records violence, though. Oil production, power cuts and idle factories don't appear in it, which is why the case studies are still needed. The table on the right shows this."),
        div(style = "display:flex; gap:10px; flex-wrap:wrap; margin-top:6px;",
            actionButton("go_cases", "Explore the case studies", class = "btn-primary"),
            actionButton("go_reg", "See how fighting relates to pollution", class = "btn-outline-primary"),
            actionButton("go_map", "Open the map", class = "btn-outline-secondary"))),
      card(card_header("Key takeaways"), takeaways_ui)
    ),
    layout_columns(col_widths = 12,
      card(card_header("How much fighting each case study saw"),
        p(class = "small-note", "Average number of violent events recorded each month in the case study's district, during the case study and during the rest of the war. Click a row to open that case study."),
        DTOutput("overview_table"))
    )
  ),
  nav_panel("Map",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("var", "Measure", choices = VARS, selected = "pm25_anomaly"),
        radioButtons("mode", "Show", c("Month by month" = "month", "War phases" = "phase"), inline = TRUE),
        conditionalPanel("input.mode == 'month'",
          div(class = "month-label", textOutput("month_label", inline = TRUE)),
          sliderInput("t", NULL, min = 1, max = length(months), value = start_t, step = 1, ticks = FALSE,
                      animate = animationOptions(interval = 700, loop = FALSE,
                                                 playButton = icon("play"), pauseButton = icon("pause"))),
          p(class = "small-note", "Press play to watch the map change month by month.")),
        conditionalPanel("input.mode == 'phase'",
          selectInput("phase", "Phase", choices = PHASES),
          p(class = "small-note", "How much PM2.5 changed in each phase of the war compared with before it (February 2000 to February 2011).")),
        selectInput("district", "District", choices = districts, selected = "Homs"),
        p(class = "small-note", "Click a district on the map to see its history. Triangles mark short events (C1\u2013C3) and circles longer processes (C4\u2013C12)."),
      ),
      layout_columns(col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(textOutput("map_title")), uiOutput("map_explain"), plotlyOutput("map", height = "520px")),
        card(full_screen = TRUE, card_header(textOutput("ts_title")),
             uiOutput("district_boxes"),
             plotlyOutput("ts", height = "380px"),
             p(class = "small-note", "The dashed grey line is the average of all 62 districts, for comparison. Coloured bands show when case studies in this district took place, and grey bars are recorded conflict events. The dotted line marks the month shown on the map."))
      )
    )
  ),
  nav_panel("District trends",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("trend_var", "Measure", choices = VARS, selected = "pm25_anomaly"),
        selectizeInput("trend_districts", "Districts to compare", choices = districts, multiple = TRUE,
                       selected = c("Homs", "Damascus", "Deir-ez-Zor", "Harim"), options = list(maxItems = 8)),
        checkboxInput("trend_smooth", "Show 12-month averages instead of monthly values", TRUE),
        p(class = "small-note", "The top chart compares the districts you pick with the average of all 62 districts. The panels below show every district, grouped by governorate, with the national average in grey for reference.")),
      card(full_screen = TRUE, card_header("Compare districts over time"), uiOutput("trend_explain"), plotlyOutput("trend_compare", height = "420px")),
      card(full_screen = TRUE, card_header("Every district, 2000\u20132024"), plotOutput("trend_small", height = "1500px"))
    )
  ),
  nav_panel("Case studies",
    card(card_header("What can and can't be seen from space"),
      p("Our twelve case studies show that some conflict events leave a clear mark in satellite data and others leave none. Whether an event is visible depends on what kind of pollution it produces, how large and long-lived it is, and which instrument is looking."),
      visibility_ui),
    card(card_header("Which measurement for which kind of event"),
      p(class = "small-note", "PM2.5 is the pollutant that matters most for health, and the only pollutant here with a long record before the war, but it is a poor detector of individual events. Matching the measurement to the process is the single most useful step for anyone studying air pollution in a conflict."),
      tableOutput("guide_table")),
    layout_sidebar(
      sidebar = sidebar(width = 300,
        checkboxGroupInput("case_type", "Type of case study", choices = c("Short events (days)" = "acute", "Longer processes (months to years)" = "long"),
                           selected = c("acute", "long")),
        checkboxGroupInput("case_path", "Pathway", choices = PATHWAYS, selected = PATHWAYS),
        selectInput("case", "Case study", choices = setNames(cases$id, paste(cases$id, cases$name, sep = " \u00b7 ")), selected = "C1"),
        uiOutput("case_meta")),
      card(card_header(textOutput("case_title")), uiOutput("case_boxes"),
           layout_columns(col_widths = c(8, 4),
             selectizeInput("case_vars", "Pollutants to show", choices = CASE_VARS, selected = "pm25_anomaly", multiple = TRUE,
                            options = list(plugins = list("remove_button"), maxItems = 5)),
             div(style = "padding-top:1.9rem", actionLink("case_suggest", "Show the measures suited to this kind of case"))),
           plotlyOutput("case_plot", height = "380px"), uiOutput("case_plot_note"),
           uiOutput("acute_wrap")),
      card(card_header(textOutput("case_table_title")), p(class = "small-note", "Click a row to open it. Use the filters on the left to narrow the list."), DTOutput("case_table"))
    )
  ),
  nav_panel("Fighting and pollution",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        if (!is.null(reg)) { sp <- unique(reg$spec[!grepl("ug/m3", reg$spec)]); selectInput("spec", "Version of the analysis", choices = setNames(sp, lab_or(sp, SPEC_LABELS))) },
        checkboxGroupInput("terms", "Timing", choices = setNames(names(TERM_LABELS)[1:5], TERM_LABELS[1:5]),
                           selected = c("Lead (t+1, placebo)", "Same month (t)", "Cumulative (t to t-2)")),
        p(class = "small-note", "Each point shows how much a measure changes, on average, when a district records more conflict events in a month. Each district is compared with itself over time and with the rest of the country in the same month, so seasons, weather and nationwide trends are taken out. Lines show 95% confidence intervals. Filled points stay statistically significant after allowing for the fact that we tested many measures at once."),
        p(class = "small-note", "\"Next month\" is a check: pollution shouldn't respond to fighting that hasn't happened yet.")),
      if (is.null(reg)) card(p("Run analysis/11_conflict_pollution_regression.R and 17_shiny_data.R to add these results."))
      else tagList(card(card_header("Where the data come from"),
                        layout_columns(col_widths = c(6, 6),
                          div(h5("The twelve case studies"),
                              p("The case studies come from the historical record of the war. We identified them from scholarship on Syria, news reporting (for example the BBC, Reuters, The Guardian and Enab Baladi) and humanitarian documentation (for example Human Rights Watch, UNRWA and PAX). We kept only events and processes that several sources describe, that can be dated at least to the month, and that can be placed in a single district. The sources for each case are listed in Table 1 of the paper.")),
                          div(h5("The conflict events"),
                              p("The events come from the UCDP Georeferenced Event Dataset (version 26.1), compiled by the Uppsala Conflict Data Program. UCDP records every incident in which an organised armed group or a government used force against another group or against civilians and at least one person was killed, with its date, place and death toll. It draws on news reports and specialist sources, and is coded by hand."),
                              p("UCDP lists 88,289 such events in Syria. We kept the 75,170 that are located at least to a district and dated to within a month, and placed each one in a district using its coordinates. Between March 2011 and December 2024 that leaves 74,825 events, in which an estimated 275,387 people were killed. Because UCDP only counts lethal violence, it does not record processes such as oil production, power cuts or factory closures."),
                              p(class = "small-note", "Sundberg, R. and Melander, E. (2013) Introducing the UCDP Georeferenced Event Dataset. ", em("Journal of Peace Research"), " 50(4): 523\u2013532. H\u00f6gbladh, S. (2026) UCDP GED Codebook version 26.1. Department of Peace and Conflict Research, Uppsala University.")))),
                   card(card_header("Reading these results alongside the case studies"),
                        p("These results use the recorded events in every district, so they don't depend on which case studies we picked."),
                        tags$ul(
                          tags$li(strong("More fighting, more fires."), " In months with more violence, satellites detect more fires and more intense burning. The Ma'arat al-Nu'man attack (C1) is one vivid example."),
                          tags$li(strong("Slightly cleaner air afterwards."), " PM2.5, nitrogen dioxide and carbon monoxide are a little lower in the two months after fighting. This fits case studies such as the Yarmouk siege (C4) and ISIS rule in Raqqa (C10), when fighting brought less traffic, industry and fuel use."),
                          tags$li(strong("The effects are small."), " They amount to a few hundredths of a standard deviation, small next to normal month-to-month swings."),
                          tags$li(strong("Some processes aren't covered."), " Oil production in al-Malikiyah (C5), the Baniyas refinery (C7) and the Hassia sugar factory (C11) involved little fighting, so only the case studies can tell us about them.")),
                        p(class = "small-note", "Mostly, pollution doesn't track next month's fighting, as expected. Fires do show a weaker link with next month's fighting, though, which suggests part of the fire signal comes from places that were fought over again and again.")),
                   card(full_screen = TRUE, card_header("How each measure changes in months with more conflict events"), plotlyOutput("coef", height = "520px")),
                   card(card_header("All estimates"), DTOutput("coef_table")))
    )
  ),
  nav_panel("About the data",
    card(card_body(
      h4("What's in this app"),
      p("Satellite-based estimates of air pollution for all 62 Syrian districts from 2000 to 2024, the twelve case studies from the paper, and an analysis of how recorded fighting relates to each measure."),
      h4("The measurements"),
      tags$ul(
        tags$li(strong("PM2.5"), " is fine particulate matter from the ACAG V5.GL.06 dataset: monthly, at about 1 km resolution, averaged over each district. \"Compared with pre-war\" subtracts the district's average for the same calendar month between February 2000 and February 2011."),
        tags$li(strong("Nitrogen dioxide (NO\u2082)"), " comes from the HSTCM dataset (Qin et al. 2024): daily, at about 25 km resolution, from 2007 to 2022."),
        tags$li(strong("Smoke from fires"), " is the part of PM2.5 that comes from fires, from Hu et al. (2025), averaging two fire inventories (GFED and QFED) at about 25 km. It drops sharply across Syria after 2019, so we only interpret it up to then."),
        tags$li(strong("Fires detected and fire intensity"), " come from the MODIS (1 km) and VIIRS (375 m, from 2012) satellite instruments, as recorded by NASA FIRMS, added up each month."),
        tags$li(strong("Ozone (O\u2083)"), " is the daily maximum 8-hour average from Wang et al. (2025), at about 10 km, from 2013 to 2022."),
        tags$li(strong("Sentinel-5P"), " measures nitrogen dioxide and carbon monoxide from mid-2018, and sulfur dioxide and formaldehyde from late 2018."),
        tags$li(strong("Conflict events and deaths"), " come from the UCDP Georeferenced Event Dataset (version 26.1). Each event is placed in a district using its coordinates.")),
      h4("Things to keep in mind"),
      tags$ul(
        tags$li("These are estimates from satellites and models. Syria has almost no ground monitors to check them against."),
        tags$li("A third of districts (21 of 62) are smaller than one 25 km grid cell, so nitrogen dioxide and fire smoke there also reflect the surrounding area."),
        tags$li("Dust, weather and pollution blown in from elsewhere affect these numbers too. The patterns show what happened alongside the war, not what the war caused.")),
      p("The code and data are on GitHub at ", a("github.com/pdez90/Syria_airpollution", href = "https://github.com/pdez90/Syria_airpollution", target = "_blank"),
        ". District boundaries are from OCHA.")
    ))
  ),
  nav_spacer(),
  nav_item(a("Code", href = "https://github.com/pdez90/Syria_airpollution", target = "_blank"))
)

# ---------------- server ----------------
server <- function(input, output, session) {

  observeEvent(input$go_cases, nav_select("nav", "Case studies"))
  observeEvent(input$go_reg, nav_select("nav", "Fighting and pollution"))
  observeEvent(input$go_map, nav_select("nav", "Map"))
  output$overview_table <- renderDT({
    t <- cases[, .(Case = paste(id, name), During = round(ucdp_event_pm, 1),
                   `Rest of war` = ifelse(is.na(ucdp_rest_pm), "\u2013", formatC(ucdp_rest_pm, format = "f", digits = 1)),
                   `In the conflict data?` = ifelse(ucdp_event_pm < 1, "Barely: not a violent process",
                                             ifelse(is.na(ucdp_rest_pm), "Yes, but spans the whole war",
                                             ifelse(ucdp_event_pm >= 1.5 * ucdp_rest_pm, "Yes: much more fighting than usual", "Yes: similar to the rest of the war"))))]
    datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 12, ordering = FALSE))
  })
  observeEvent(input$overview_table_rows_selected, {
    updateCheckboxGroupInput(session, "case_type", selected = c("acute", "long")); updateCheckboxGroupInput(session, "case_path", selected = PATHWAYS)
    updateSelectInput(session, "case", selected = cases$id[input$overview_table_rows_selected]); nav_select("nav", "Case studies")
  })

  cur_month <- reactive(months[input$t])
  output$month_label <- renderText(format(cur_month(), "%B %Y"))
  map_key <- reactive(if (input$mode == "phase") "__phase" else input$var)

  map_values <- reactive({
    if (input$mode == "phase") {
      v <- phases[match(geo_props$name, phases$district)][[input$phase]]
    } else {
      d <- monthly[J(geo_props$name, cur_month())]
      v <- d[[input$var]]
    }
    v
  })
  hover_text <- function(v) {
    lab <- if (input$mode == "phase") paste0(names(PHASES)[PHASES == input$phase], ": ", fmt_s(v), " \u00b5g/m\u00b3 compared with before the war")
           else paste0(format(cur_month(), "%b %Y"), ": ", fmt(v, digits_for(input$var)))
    paste0("<b>", geo_props$name, "</b><br>", geo_props$governorate, " governorate<br>", lab)
  }

  output$map_title <- renderText(if (input$mode == "phase") paste("Change in PM2.5 since before the war:", names(PHASES)[PHASES == input$phase])
                                 else var_label[[input$var]])
  output$map <- renderPlotly({
    key <- map_key(); rng <- value_range(key)
    v <- isolate(map_values()); txt <- isolate(hover_text(v))
    cs <- if (key %in% c(DIVERGING, "__phase")) DIV else SEQ
    cl <- cases[!is.na(lon)]
    # spread markers that share a district
    cl[, k := seq_len(.N), by = district][, n := .N, by = district]
    cl[n > 1, `:=`(lon = lon + 0.2 * cos(2 * pi * (k - 1) / n - pi / 2), lat = lat + 0.2 * sin(2 * pi * (k - 1) / n - pi / 2))]
    p <- plot_ly(source = "map") |>
      add_trace(type = "choropleth", geojson = "appdata/districts.geojson", featureidkey = "properties.name",
                locations = geo_props$name, z = v, zmin = rng[1], zmax = rng[2], colorscale = cs,
                customdata = geo_props$name, text = txt, hoverinfo = "text",
                marker = list(line = list(color = "white", width = 0.6)),
                colorbar = list(title = "", thickness = 12, len = 0.6)) |>
      add_trace(type = "scattergeo", lon = cl$lon, lat = cl$lat, mode = "markers+text", text = cl$id,
                textposition = "middle right", textfont = list(size = 10, color = "#111"),
                customdata = cl$id, hovertext = paste0(cl$id, " \u00b7 ", cl$name), hoverinfo = "text",
                marker = list(size = 11, color = unname(PATHWAY_COLS[cl$pathway]),
                              symbol = ifelse(cl$type == "acute", "triangle-up", "circle"),
                              line = list(color = "white", width = 1.2)), showlegend = FALSE) |>
      layout(geo = list(fitbounds = "locations", visible = FALSE, projection = list(type = "mercator"), bgcolor = "rgba(0,0,0,0)"),
             margin = list(l = 0, r = 0, t = 0, b = 0), paper_bgcolor = "rgba(0,0,0,0)") |>
      config(displaylogo = FALSE, topojsonURL = "topojson/")
    event_register(p, "plotly_click")
  })
  # month changes: restyle values only (smooth animation)
  observeEvent(list(input$t, input$phase), {
    v <- map_values()
    plotlyProxy("map", session) |>
      plotlyProxyInvoke("restyle", list(z = list(v), text = list(hover_text(v))), list(0))
  }, ignoreInit = TRUE)

  observeEvent(event_data("plotly_click", source = "map"), {
    e <- event_data("plotly_click", source = "map")
    cd <- e$customdata
    if (is.null(cd)) return()
    if (cd %in% districts) updateSelectInput(session, "district", selected = cd)
    else if (cd %in% cases$id) { c <- cases[id == cd]; updateSelectInput(session, "district", selected = c$district)
                                 updateSelectInput(session, "case", selected = cd) }
  })

  output$guide_table <- renderTable(guide_table, striped = TRUE, bordered = FALSE, width = "100%", class = "guide")

  output$map_explain <- renderUI({
    txt <- if (input$mode == "phase") {
      paste0("Each district's PM2.5 during this phase of the war, compared with the same calendar months before the war began (February 2000 to February 2011), averaged over the phase. ",
             "Orange means more pollution than before the war, blue means less.")
    } else {
      m <- cur_month(); mon <- format(m, "%B")
      yrs <- range(as.integer(format(monthly[month(month_date) == month(m) & month_date <= prewar_end_d, unique(month_date)], "%Y")))
      switch(input$var,
        pm25_anomaly = paste0("Each district's PM2.5 in ", format(m, "%B %Y"), ", minus its average for ", mon, " in ", yrs[1], "\u2013", yrs[2],
                              ", before the war began in March 2011. Comparing like months removes the normal seasonal cycle. Orange means more pollution than before the war, blue means less."),
        pm25 = paste0("Average PM2.5 in each district in ", format(m, "%B %Y"), ". This is the actual level, not a comparison. Choose \u201cPM2.5 compared with pre-war\u201d to see the change from before the war."),
        ucdp_events = paste0("Number of conflict events recorded by UCDP in each district in ", format(m, "%B %Y"), "."),
        ucdp_deaths = paste0("Number of people killed in conflict events recorded by UCDP in each district in ", format(m, "%B %Y"), "."),
        fire_count = paste0("Number of satellite fire detections in each district in ", format(m, "%B %Y"), ". Each detection is one fire pixel seen at one MODIS or VIIRS overpass, so a large fire can be counted many times."),
        frp = paste0("Total fire radiative power, a measure of how intensely fires burned, in each district in ", format(m, "%B %Y"), "."),
        paste0("Average level in each district in ", format(m, "%B %Y"), ". This is the actual level, not a comparison with before the war."))
    }
    p(class = "small-note", style = "margin:0 0 4px 0;", txt)
  })

  # ---- district panel ----
  output$ts_title <- renderText({
    gp <- geo_props[name == input$district]
    paste0(input$district, " district, ", gp$governorate, " governorate \u00b7 ", format(gp$area_sqkm, big.mark = ","), " km\u00b2")
  })
  output$district_boxes <- renderUI({
    d <- monthly[district == input$district]
    clim <- d[month_date <= prewar_end_d, mean(pm25, na.rm = TRUE)]
    war <- d[month_date >= as.Date("2011-03-01"), mean(pm25_anomaly, na.rm = TRUE)]
    items <- list()
    items[["PM2.5 before the war"]] <- paste(fmt(clim), "\u00b5g/m\u00b3")
    items[["Change during the war"]] <- paste(fmt_s(war), "\u00b5g/m\u00b3")
    if ("ucdp_events" %in% names(d)) items[["Conflict events, 2011\u20132024"]] <- fmt(sum(d$ucdp_events, na.rm = TRUE), 0)
    stat_row(items)
  })
  output$ts <- renderPlotly({
    v <- if (input$mode == "phase") "pm25_anomaly" else input$var
    d <- monthly[district == input$district]
    p <- plot_ly(d, x = ~month_date) |>
      add_lines(y = d[[v]], name = var_label[[v]], line = list(color = "#b45309", width = 1.3))
    if (v == "pm25") p <- add_lines(p, y = d$pm25_clim_prewar, name = "Pre-war average for the month", line = list(color = "grey", dash = "dot", width = 1))
    if (v == "pm25_anomaly") p <- add_lines(p, y = roll12(d$pm25_anomaly), name = "12-month average", line = list(color = "#1f2328", width = 2))
    p <- add_lines(p, x = national$month_date, y = if (v == "pm25_anomaly") roll12(national[[v]]) else national[[v]],
                   name = if (v == "pm25_anomaly") "All districts (12-month average)" else "All districts (average)",
                   line = list(color = "grey", dash = "dash", width = 1.4))
    y2 <- "ucdp_events" %in% names(d) && !v %in% c("ucdp_events", "ucdp_deaths")
    if (y2) p <- add_bars(p, y = d$ucdp_events, name = "Conflict events (right axis)", yaxis = "y2", marker = list(color = "rgba(90,90,90,.35)"))
    cs <- cases[district == input$district]
    shapes <- lapply(seq_len(nrow(cs)), function(i) list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1,
      x0 = cs$start[i] - 15, x1 = cs$end[i] + 15, line = list(width = 0),
      fillcolor = adjustcolor(PATHWAY_COLS[[cs$pathway[i]]], alpha.f = if (cs$type[i] == "acute") 0.6 else 0.15)))
    if (input$mode == "month") shapes <- c(shapes, list(list(type = "line", xref = "x", yref = "paper", y0 = 0, y1 = 1,
      x0 = cur_month(), x1 = cur_month(), line = list(color = "#1f2328", dash = "dot", width = 1))))
    layout(p, shapes = shapes, hovermode = "x unified", bargap = 0,
           xaxis = list(title = ""), yaxis = list(title = var_label[[v]], titlefont = list(size = 11)),
           yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, title = "", rangemode = "tozero", visible = y2),
           legend = list(orientation = "h", y = -0.15), margin = list(r = 40),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
      config(displaylogo = FALSE)
  })

  # ---- district trends ----
  trend_series <- function(x) if (isTRUE(input$trend_smooth)) roll12(x) else x
  output$trend_explain <- renderUI({
    v <- input$trend_var
    txt <- if (v == "pm25_anomaly") "Each line is a district's PM2.5 minus its average for the same calendar month before the war (February 2000 to February 2011). Above zero means more pollution than before the war."
           else "Each line is the district's monthly value. The grey dashed line is the average of all 62 districts."
    p(class = "small-note", style = "margin:0 0 4px 0;", txt)
  })
  output$trend_compare <- renderPlotly({
    v <- input$trend_var; req(length(input$trend_districts) > 0)
    pal <- c("#D55E00", "#0072B2", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#7F3C8D", "#1f2328")
    p <- plot_ly()
    for (k in seq_along(input$trend_districts)) {
      dn <- input$trend_districts[k]; d <- monthly[district == dn]
      p <- add_lines(p, x = d$month_date, y = trend_series(d[[v]]), name = dn, line = list(color = pal[k], width = 1.8))
    }
    p <- add_lines(p, x = national$month_date, y = trend_series(national[[v]]), name = "All districts",
                   line = list(color = "grey", dash = "dash", width = 2))
    layout(p, hovermode = "x unified", xaxis = list(title = ""), yaxis = list(title = var_label[[v]]),
           shapes = list(list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, x0 = as.Date("2011-03-01"), x1 = max(months),
                              fillcolor = "rgba(180,83,9,.06)", line = list(width = 0))),
           annotations = list(list(x = as.Date("2011-03-01"), y = 1, yref = "paper", text = "War begins", showarrow = FALSE, xanchor = "left", font = list(size = 11, color = "#5b6168"))),
           legend = list(orientation = "h", y = -0.12), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
      config(displaylogo = FALSE)
  })
  output$trend_small <- renderPlot({
    v <- input$trend_var
    d <- monthly[, .(district, month_date, y = get(v))]
    d[, y := trend_series(y), by = district]
    nat <- data.table(month_date = national$month_date, y = trend_series(national[[v]]))
    ord <- geo_props[order(governorate, name)]
    d[, panel := factor(paste0(district, " (", gov_of[district], ")"), levels = paste0(ord$name, " (", ord$governorate, ")"))]
    natf <- CJ(panel = levels(d$panel), month_date = nat$month_date)
    natf[, y := nat$y[match(month_date, nat$month_date)]]
    natf[, panel := factor(panel, levels = levels(d$panel))]
    ggplot(d, aes(month_date, y)) +
      annotate("rect", xmin = as.Date("2011-03-01"), xmax = max(months), ymin = -Inf, ymax = Inf, fill = "#b45309", alpha = 0.06) +
      { if (v == "pm25_anomaly") geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey50") } +
      geom_line(data = natf, aes(month_date, y), colour = "grey60", linewidth = 0.35, linetype = "dashed") +
      geom_line(colour = "#b45309", linewidth = 0.45) +
      facet_wrap(~ panel, ncol = 6, labeller = label_wrap_gen(22)) +
      scale_x_date(breaks = as.Date(c("2005-01-01", "2015-01-01")), date_labels = "%Y") +
      labs(x = NULL, y = var_label[[v]]) +
      theme_minimal(base_size = 10) +
      theme(strip.text = element_text(face = "bold", size = 8), panel.grid.minor = element_blank(),
            plot.background = element_rect(fill = "#fbfaf7", colour = NA))
  }, res = 96)

  # ---- case studies ----
  filtered_cases <- reactive(cases[type %in% input$case_type & pathway %in% input$case_path])
  observeEvent(list(input$case_type, input$case_path), {
    fc <- filtered_cases()
    ch <- if (nrow(fc)) setNames(fc$id, paste(fc$id, fc$name, sep = " \u00b7 ")) else character(0)
    sel <- if (isolate(input$case) %in% fc$id) isolate(input$case) else if (nrow(fc)) fc$id[1] else character(0)
    updateSelectInput(session, "case", choices = ch, selected = sel)
  }, ignoreInit = TRUE)
  output$case_table_title <- renderText({ n <- nrow(filtered_cases()); if (n == 12) "All twelve case studies" else paste(n, "of 12 case studies") })
  sel_case <- reactive({ req(input$case); cases[id == input$case] })
  output$case_title <- renderText({ c <- sel_case(); paste(c$id, "\u00b7", c$name) })
  output$case_meta <- renderUI({
    c <- sel_case()
    per <- if (c$start == c$end) format(c$start, "%d %b %Y") else paste(format(c$start, if (c$type == "acute") "%d %b %Y" else "%b %Y"), "\u2013",
                                                                         format(c$end, if (c$type == "acute") "%d %b %Y" else "%b %Y"))
    tagList(p(span(style = paste0("display:inline-block;width:12px;height:12px;border-radius:50%;margin-right:6px;background:", PATHWAY_COLS[[c$pathway]])),
              strong(c$pathway), " \u00b7 ", if (c$type == "acute") "short event" else "longer process"),
            p(class = "case-desc", c$description),
            p(strong("Where: "), c$district, " district"), p(strong("When: "), per),
            p(strong("Measured with: "), lab_or(c$metric, METRIC_LABELS)))
  })
  output$case_boxes <- renderUI({
    c <- sel_case()
    b <- list()
    if (c$type == "acute") {
      b[["Week before"]] <- fmt(c$before, 2); b[["During the event"]] <- fmt(c$during, 2); b[["Week after"]] <- fmt(c$after, 2)
    } else {
      b[["PM2.5 during the case study"]] <- paste(fmt_s(c$event_anom), "\u00b5g/m\u00b3")
      b[["PM2.5 in the rest of the war"]] <- if (is.na(c$rest_anom)) "covers whole war" else paste(fmt_s(c$rest_anom), "\u00b5g/m\u00b3")
      b[["Months above pre-war levels"]] <- paste0(c$pct_above, "%")
    }
    if (!is.na(c$ucdp_event_pm)) {
      b[["Conflict events per month, during"]] <- fmt(c$ucdp_event_pm, 1)
      b[["Conflict events per month, rest of war"]] <- if (is.na(c$ucdp_rest_pm)) "covers whole war" else fmt(c$ucdp_rest_pm, 1)
    }
    note <- if (c$type == "acute") "Values for the measure listed on the left, averaged over the district."
            else "PM2.5 values are differences from the same months before the war."
    tagList(stat_row(b), p(class = "small-note", note),
            if (!is.na(c$ucdp_event_pm) && c$ucdp_event_pm < 1)
              p(class = "small-note", strong("Almost no fighting was recorded here during this period."), " This was an economic or infrastructure change rather than violence, so it doesn't show up in conflict data. Only the case study captures it."))
  })
  observeEvent(input$case_suggest, updateSelectizeInput(session, "case_vars", selected = intersect(SUGGESTED[[sel_case()$pathway]], CASE_VARS)))
  case_vars <- reactive({ v <- input$case_vars; if (length(v) == 0) "pm25_anomaly" else v })
  output$case_plot <- renderPlotly({
    c <- sel_case(); v <- case_vars()
    d <- monthly[district == c$district & month_date >= as.Date("2011-03-01")]
    v <- v[sapply(v, function(k) sum(!is.na(d[[k]])) >= 4)]
    validate(need(length(v) > 0, "None of the selected pollutants has data for this district."))
    shade <- list(list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, x0 = c$start - 15, x1 = c$end + 15,
                       fillcolor = adjustcolor(PATHWAY_COLS[[c$pathway]], 0.2), line = list(width = 0)),
                  list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0, line = list(dash = "dot", color = "grey")))
    p <- plot_ly(d, x = ~month_date)
    if (length(v) == 1) {
      y <- d[[v]]
      p <- p |> add_lines(y = y, name = SHORT_LAB[[v]], line = list(color = if (v == "pm25_anomaly") "#b45309" else VAR_COLS[[v]], width = 1.1)) |>
        add_lines(y = roll12(y), name = "12-month average", line = list(color = "#1f2328", width = 2))
      ytitle <- var_label[[v]]
      ttl <- paste0(SHORT_LAB[[v]], " in ", c$district, " during the war. The shaded band is the case-study period.")
      if (v != "pm25_anomaly") shade <- shade[1]
    } else {
      for (k in v) {
        x <- d[[k]]; z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
        p <- p |> add_lines(y = z, name = SHORT_LAB[[k]], line = list(color = VAR_COLS[[k]], width = 1.3),
                            text = formatC(x, format = "g", digits = 3), hovertemplate = paste0(SHORT_LAB[[k]], ": %{y:.1f} SD (value %{text})<extra></extra>"))
      }
      ytitle <- "SD from wartime average"
      ttl <- paste0("Several pollutants in ", c$district, ", each compared with its own wartime average. The shaded band is the case-study period.")
    }
    p |>
      add_bars(y = if ("ucdp_events" %in% names(d)) d$ucdp_events else NA, name = "Conflict events (right axis)", yaxis = "y2",
               marker = list(color = "rgba(90,90,90,.22)"), hoverinfo = "y") |>
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, rangemode = "tozero", title = ""), bargap = 0,
             shapes = shade, yaxis = list(title = ytitle), xaxis = list(title = ""), hovermode = "x unified", margin = list(r = 50),
             legend = list(orientation = "h", y = -0.15), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             title = list(text = ttl, font = list(size = 13))) |>
      config(displaylogo = FALSE)
  })
  output$case_plot_note <- renderUI({
    c <- sel_case(); v <- case_vars()
    d <- monthly[district == c$district & month_date >= as.Date("2011-03-01")]
    s0 <- floor_month(c$start); e0 <- floor_month(c$end)
    cover <- lapply(v, function(k) {
      m <- d$month_date[!is.na(d[[k]])]
      if (length(m) == 0) return(paste0(SHORT_LAB[[k]], ": no data for this district."))
      txt <- paste0(SHORT_LAB[[k]], ": ", format(min(m), "%b %Y"), " to ", format(max(m), "%b %Y"))
      if (max(m) < s0 || min(m) > e0) txt <- paste0(txt, ", so it does not cover this case study")
      else if (min(m) > s0 || max(m) < e0) txt <- paste0(txt, ", so it covers only part of this case study")
      txt
    })
    how <- if (length(v) > 1) "With more than one pollutant, each line is shown as standard deviations (SD) from that pollutant's own average in this district during the war, so lines with different units can share one chart. A value of +2 means an unusually high month for that pollutant. Hover to see the actual value."
           else if (v == "pm25_anomaly") "PM2.5 is shown as the difference from the same calendar month before the war (February 2000 to February 2011)."
           else "Values are monthly averages for the district (monthly totals for fires and fire intensity)."
    tagList(p(class = "small-note", how),
            p(class = "small-note", strong("Data available: "), paste0(paste(unlist(cover), collapse = ". "), ".")),
            p(class = "small-note", "Only PM2.5 is compared with levels before the war. Peaks that appear in many districts in the same month (for example NO\u2082 in late 2011 or SO\u2082 in December 2023) are probably regional rather than local."))
  })
  output$acute_wrap <- renderUI(if (sel_case()$type == "acute") tagList(
    selectInput("acute_var", "Daily measure", choices = ACUTE_VARS, width = "420px",
                selected = if (sel_case()$metric == "Daily NO2") "no2" else "fire_pm25"),
    plotlyOutput("acute_plot", height = "320px")))
  output$acute_plot <- renderPlotly({
    c <- sel_case(); a <- acute[id == c$id]; req(nrow(a) > 0)
    av <- if (is.null(input$acute_var)) (if (a$metric[1] == "Fire PM2.5") "fire_pm25" else "no2") else input$acute_var
    ylab <- names(ACUTE_VARS)[ACUTE_VARS == av]
    a[, value := get(av)]
    plot_ly(a, x = ~date) |>
      add_bars(y = ~fire_count, name = "Fires detected (right axis)", yaxis = "y2", marker = list(color = "rgba(213,94,0,.25)")) |>
      add_trace(y = ~value, type = "scatter", mode = "lines+markers", name = ylab,
                line = list(color = PATHWAY_COLS[[c$pathway]], width = 2), marker = list(color = PATHWAY_COLS[[c$pathway]])) |>
      layout(shapes = list(list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, x0 = c$start - 0.5, x1 = c$end + 0.5,
                                fillcolor = "rgba(120,120,120,.18)", line = list(width = 0))),
             yaxis = list(title = ylab), yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, rangemode = "tozero", title = ""),
             xaxis = list(title = ""), legend = list(orientation = "h", y = -0.2), hovermode = "x unified",
             title = list(text = "Day by day, from a week before to a week after. Grey marks the event.", font = list(size = 13)), margin = list(r = 50),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
      config(displaylogo = FALSE)
  })
  output$case_table <- renderDT({
    t <- filtered_cases()[, .(Case = id, `What happened` = name, Pathway = pathway, District = district,
                   When = ifelse(type == "acute",
                                 ifelse(start == end, format(start, "%d %b %Y"), paste(format(start, "%d"), "\u2013", format(end, "%d %b %Y"))),
                                 paste(format(start, "%b %Y"), "\u2013", format(end, "%b %Y"))),
                   `What the satellites showed` = ifelse(type == "acute",
                     paste0(ifelse(metric == "Fire PM2.5", "Smoke from fires", "Nitrogen dioxide"), ": ", fmt(before, 2), " in the week before, ",
                            fmt(during, 2), " during, ", fmt(after, 2), " the week after"),
                     paste0("PM2.5 ", fmt_s(event_anom), " \u00b5g/m\u00b3 compared with pre-war levels during the case study",
                            ifelse(is.na(rest_anom), "", paste0(", ", fmt_s(rest_anom), " in the rest of the war")))))]
    datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 12, ordering = FALSE))
  })
  observeEvent(input$case_table_rows_selected, updateSelectInput(session, "case", selected = filtered_cases()$id[input$case_table_rows_selected]))

  # ---- regression ----
  if (!is.null(reg)) {
    reg_sel <- reactive(reg[spec == input$spec & term %in% input$terms])
    output$coef <- renderPlotly({
      d <- copy(reg_sel()); req(nrow(d) > 0)
      lev <- rev(unique(reg$outcome)); d[, yi := match(outcome, lev)]; levl <- lab_or(lev, OUTCOME_LABELS)
      cols <- c("Lead (t+1, placebo)" = "#999999", "Same month (t)" = "#0072B2", "Lag 1 (t-1)" = "#56B4E9",
                "Lag 2 (t-2)" = "#009E73", "Cumulative (t to t-2)" = "#D55E00", "Neighbouring districts (t)" = "#CC79A7")
      tms <- intersect(names(cols), unique(d$term)); off <- if (length(tms) > 1) seq(-0.3, 0.3, length.out = length(tms)) else 0
      p <- plot_ly()
      for (j in seq_along(tms)) {
        tm <- tms[j]; x <- d[term == tm]
        p <- add_trace(p, type = "scatter", mode = "markers", x = x$est, y = x$yi + off[j], name = lab_or(tm, TERM_LABELS),
                       error_x = list(type = "data", symmetric = FALSE, array = x$ci_hi - x$est, arrayminus = x$est - x$ci_lo, color = cols[[tm]]),
                       marker = list(color = ifelse(x$q_bh < 0.05, cols[[tm]], "white"), size = 9, line = list(color = cols[[tm]], width = 2)),
                       text = sprintf("%s, %s<br>%+.3f standard deviations (95%% interval %.3f to %.3f)<br>%s", lab_or(x$outcome, OUTCOME_LABELS), tolower(lab_or(tm, TERM_LABELS)), x$est, x$ci_lo, x$ci_hi,
                                      ifelse(x$q_bh < 0.05, "Significant after correction", "Not significant after correction")),
                       hoverinfo = "text")
      }
      layout(p, xaxis = list(title = "Change in standard deviations (points right of zero mean higher levels when there is more fighting)", zeroline = TRUE),
             yaxis = list(title = "", tickvals = seq_along(lev), ticktext = levl, range = c(0.4, length(lev) + 0.6)),
             legend = list(orientation = "h", y = -0.15),
             shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "grey"))),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
        config(displaylogo = FALSE)
    })
    output$coef_table <- renderDT({
      d <- reg_sel()[, .(Measure = lab_or(outcome, OUTCOME_LABELS), Timing = lab_or(term, TERM_LABELS),
                         `Change (SD)` = round(est, 3), `95% interval` = sprintf("%.3f to %.3f", ci_lo, ci_hi),
                         `p-value` = signif(p, 2), `Corrected (q)` = signif(q_bh, 2), `District-months` = n, Years = period)]
      datatable(d, rownames = FALSE, options = list(pageLength = 15, dom = "tip"))
    })
  }
}
prewar_end_d <- as.Date("2011-02-28")

shinyApp(ui, server)

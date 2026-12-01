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
  c("pm25_anomaly", "pm25", "no2", "fire_pm25", "fire_count", "frp", "o3", "s5p_no2", "s5p_co", "ucdp_events", "ucdp_deaths"),
  c("PM2.5 anomaly vs pre-war (\u00b5g/m\u00b3)",
    "PM2.5 (\u00b5g/m\u00b3)",
    "Tropospheric NO\u2082, HSTCM (10\u00b9\u2075 molec/cm\u00b2)",
    "Fire-attributable PM2.5 (\u00b5g/m\u00b3)",
    "Active-fire detections (monthly sum)",
    "Fire radiative power (MW, monthly sum)",
    "Surface O\u2083, MDA8 (\u00b5g/m\u00b3)",
    "Sentinel-5P NO\u2082 (mol/m\u00b2)",
    "Sentinel-5P CO (mol/m\u00b2)",
    "UCDP conflict events",
    "UCDP fatalities (best estimate)"))
VARS <- VARS[VARS %in% names(monthly)]
var_label <- setNames(names(VARS), VARS)
DIVERGING <- c("pm25_anomaly")
PHASES <- setNames(c("early", "frag", "recon", "post2020"),
  c("Early conflict (Mar 2011\u20132013)", "Fragmentation / ISIS expansion (2014\u20132016)", "Reconsolidation / late conflict (2017\u20132019)", "Post-2020 conflict period (2020\u20132024)"))
PATHWAY_COLS <- c("Fire" = "#D55E00", "Transportation" = "#0072B2", "Oil / energy" = "#CC79A7",
                  "Essential service disruptions" = "#009E73", "Industrial activity" = "#E69F00")
SEQ <- list(c(0, "#0d0887"), c(0.17, "#5c01a6"), c(0.33, "#9c179e"), c(0.5, "#cc4778"),
            c(0.67, "#ed7953"), c(0.83, "#fdb42f"), c(1, "#f0f921"))
DIV <- list(c(0, "#2166ac"), c(0.17, "#67a9cf"), c(0.33, "#d1e5f0"), c(0.5, "#f7f7f7"),
            c(0.67, "#fddbc7"), c(0.83, "#ef8a62"), c(1, "#b2182b"))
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
  .stats { display: grid; grid-template-columns: repeat(auto-fit, minmax(130px, 1fr)); gap: 8px; margin-bottom: 8px; }
  .stat { border: 1px solid rgba(0,0,0,.12); border-radius: 8px; padding: 8px 10px; background: rgba(255,255,255,.6); }
  .stat .k { font-size: .8rem; color: var(--bs-secondary); }
  .stat .v { font-size: 1.2rem; font-weight: 700; font-variant-numeric: tabular-nums; }
"

ui <- page_navbar(
  id = "nav",
  title = "Air pollution in Syria's war, 2000\u20132024",
  theme = theme, fillable = FALSE,
  header = tags$head(tags$style(HTML(css))),
  nav_panel("Start here",
    layout_columns(col_widths = c(6, 6),
      card(card_header("Two ways into the data"),
        p("The paper looks at conflict and air pollution in two complementary ways. This app follows the same structure."),
        h5("1. Twelve case studies (depth)"),
        p("We start from conflict processes that historians and humanitarian reports document in detail \u2014 an incendiary attack, an evacuation, a siege, informal oil production, a factory closing \u2014 and ask whether each one leaves a trace in a particular satellite product, and which product. The case studies explain mechanisms, but twelve purposively chosen cases cannot show how general an effect is."),
        h5("2. All recorded conflict events (breadth)"),
        p("We take every violent event in the UCDP Georeferenced Event Dataset (74,825 events, March 2011\u2013December 2024), count them by district and month, and ask whether, across all 62 districts, months with more violence go with changes in each pollution measure. This tests how typical the case-study patterns are, but UCDP only records violence: oil production, power cuts, industrial collapse or a siege as a lasting condition are not UCDP events."),
        h5("How they fit together"),
        p("Across all districts, violence goes with more satellite fire detections in the same month and with slightly lower PM2.5, NO\u2082 and CO over the following two months \u2014 small effects that match the case studies: combustion from attacks is local and short-lived, while depopulation and lost economic activity dominate district averages. The table on the right shows the link directly: UCDP records far more violence during the violent case studies than in the rest of the war, and almost none during the economic and infrastructure ones, which is why those still need case studies."),
        div(style = "display:flex; gap:10px; flex-wrap:wrap; margin-top:6px;",
            actionButton("go_cases", "Explore the case studies", class = "btn-primary"),
            actionButton("go_reg", "See the all-events analysis", class = "btn-outline-primary"),
            actionButton("go_map", "Open the map", class = "btn-outline-secondary"))),
      card(card_header("UCDP conflict events during each case study"),
        p(class = "small-note", "Events per month in the case-study district during its documented event period, compared with the rest of the war (March 2011\u2013December 2024)."),
        DTOutput("overview_table"))
    )
  ),
  nav_panel("Map explorer",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("var", "Measure", choices = VARS, selected = "pm25_anomaly"),
        radioButtons("mode", "View", c("By month" = "month", "By conflict phase" = "phase"), inline = TRUE),
        conditionalPanel("input.mode == 'month'",
          div(class = "month-label", textOutput("month_label", inline = TRUE)),
          sliderInput("t", NULL, min = 1, max = length(months), value = start_t, step = 1, ticks = FALSE,
                      animate = animationOptions(interval = 700, loop = FALSE,
                                                 playButton = icon("play"), pauseButton = icon("pause"))),
          p(class = "small-note", "Press play to animate month by month.")),
        conditionalPanel("input.mode == 'phase'",
          selectInput("phase", "Phase", choices = PHASES),
          p(class = "small-note", "Change in mean PM2.5 from the district's pre-conflict mean (Jan 2000\u2013Feb 2011).")),
        selectInput("district", "District", choices = districts, selected = "Homs"),
        p(class = "small-note", "Click a district on the map to select it. Triangles mark acute events (C1\u2013C3), circles long-duration processes (C4\u2013C12)."),
      ),
      layout_columns(col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(textOutput("map_title")), plotlyOutput("map", height = "560px")),
        card(full_screen = TRUE, card_header(textOutput("ts_title")),
             uiOutput("district_boxes"),
             plotlyOutput("ts", height = "380px"),
             p(class = "small-note", "Shaded bands: documented event periods of case studies in this district. Dotted line: the month shown on the map."))
      )
    )
  ),
  nav_panel("Case studies",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("case", "Case study", choices = setNames(cases$id, paste(cases$id, cases$name, sep = " \u00b7 ")), selected = "C1"),
        uiOutput("case_meta")),
      card(card_header(textOutput("case_title")), uiOutput("case_boxes"), plotlyOutput("case_plot", height = "360px"),
           uiOutput("acute_wrap")),
      card(card_header("All twelve case studies"), DTOutput("case_table"))
    )
  ),
  nav_panel("Conflict events & pollution",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        if (!is.null(reg)) selectInput("spec", "Specification", choices = unique(reg$spec[!grepl("ug/m3", reg$spec)])),
        checkboxGroupInput("terms", "Coefficients", choices = c("Lead (t+1, placebo)", "Same month (t)", "Lag 1 (t-1)", "Lag 2 (t-2)", "Cumulative (t to t-2)"),
                           selected = c("Lead (t+1, placebo)", "Same month (t)", "Cumulative (t to t-2)")),
        p(class = "small-note", "District-month regressions of each satellite metric on log(1 + UCDP conflict events), with district \u00d7 calendar-month and year-month fixed effects, district-clustered 95% intervals. Filled points: q < 0.05 after Benjamini\u2013Hochberg correction. Outcomes in standard-deviation units.")),
      if (is.null(reg)) card(p("Run analysis/11_conflict_pollution_regression.R and 17_shiny_data.R to add these results."))
      else tagList(card(card_header("How this relates to the case studies"),
                        p("This analysis uses every UCDP event in all 62 districts, so it does not depend on which case studies we chose. Read it alongside them:"),
                        tags$ul(
                          tags$li(strong("Active fires and fire radiative power rise in months with more violence."), " This is the systematic version of C1, where satellites recorded a one-day spike in fires during the Ma'arat al-Nu'man attack."),
                          tags$li(strong("PM2.5, NO\u2082 and Sentinel-5P CO are slightly lower in the two months after violence."), " This matches the suppressive case studies \u2014 the Yarmouk siege (C4), ISIS control of Raqqa (C10) \u2014 where fighting coincided with reduced activity rather than more pollution."),
                          tags$li(strong("All associations are small"), " (a few hundredths of a standard deviation), so the case-study patterns are real but not large on average."),
                          tags$li(strong("Processes without fighting are not covered."), " Informal oil production in al-Malikiyah (C5), the Baniyas refinery (C7) and the Hassia sugar factory (C11) have little or no UCDP violence; only the case studies speak to them.")),
                        p(class = "small-note", "The placebo lead (next month's events) is mostly not significant, but for fire radiative power it is when fatalities are used, suggesting part of the fire association reflects persistent fighting in the same districts.")),
                   card(full_screen = TRUE, card_header("Change in each metric per unit of log(1 + events)"), plotlyOutput("coef", height = "520px")),
                   card(card_header("Estimates"), DTOutput("coef_table")))
    )
  ),
  nav_panel("About",
    card(card_body(
      h4("What this app shows"),
      p("District-level satellite-derived air-pollution estimates for all 62 Syrian districts from 2000 to 2024, the twelve case studies (C1\u2013C12) analysed in the paper, and the association between UCDP conflict events and each measure."),
      h4("Measures"),
      tags$ul(
        tags$li(strong("PM2.5"), " \u2014 ACAG V5.GL.06 monthly surface PM2.5 (0.01\u00b0), area-weighted district means; the anomaly subtracts the district's pre-war (Jan 2000\u2013Feb 2011) mean for the same calendar month."),
        tags$li(strong("NO\u2082"), " \u2014 HSTCM-NO\u2082 (Qin et al. 2024), daily 0.25\u00b0 tropospheric columns, 2007\u20132022, monthly means."),
        tags$li(strong("Fire-attributable PM2.5"), " \u2014 Hu et al. (2025), mean of GFED- and QFED-based estimates, 0.25\u00b0; falls sharply nationwide after 2019."),
        tags$li(strong("Active fires and FRP"), " \u2014 MODIS Terra/Aqua and VIIRS S-NPP, monthly sums."),
        tags$li(strong("Surface O\u2083"), " \u2014 Wang et al. (2025), MDA8, 0.1\u00b0, 2013\u20132022."),
        tags$li(strong("Sentinel-5P"), " \u2014 TROPOMI NO\u2082 and CO columns, from mid-2018."),
        tags$li(strong("Conflict events"), " \u2014 UCDP Georeferenced Event Dataset v26.1, events located to a district or better and assigned to districts by their coordinates.")),
      h4("Read with care"),
      tags$ul(
        tags$li("These are satellite-derived and modelled estimates; Syria has almost no ground monitoring to check them against."),
        tags$li("21 of 62 districts are smaller than one 0.25\u00b0 grid cell, so NO\u2082 and fire-attributable PM2.5 there describe the wider area."),
        tags$li("Dust, meteorology and regional pollution also move these numbers. The patterns show correspondence with conflict processes, not causal effects.")),
      p("Code and data: ", a("github.com/pdez90/Syria_airpollution", href = "https://github.com/pdez90/Syria_airpollution", target = "_blank"),
        ". Boundaries: OCHA COD-AB Syria (admin-2).")
    ))
  ),
  nav_spacer(),
  nav_item(a("Code", href = "https://github.com/pdez90/Syria_airpollution", target = "_blank"))
)

# ---------------- server ----------------
server <- function(input, output, session) {

  observeEvent(input$go_cases, nav_select("nav", "Case studies"))
  observeEvent(input$go_reg, nav_select("nav", "Conflict events & pollution"))
  observeEvent(input$go_map, nav_select("nav", "Map explorer"))
  output$overview_table <- renderDT({
    t <- cases[, .(ID = id, `Case study` = name, District = district,
                   `Events/month, event period` = round(ucdp_event_pm, 1),
                   `Events/month, rest of war` = ifelse(is.na(ucdp_rest_pm), "whole war", formatC(ucdp_rest_pm, format = "f", digits = 1)),
                   `UCDP sees it?` = ifelse(ucdp_event_pm < 1, "No (non-violent process)",
                                     ifelse(is.na(ucdp_rest_pm), "Whole war",
                                     ifelse(ucdp_event_pm >= 1.5 * ucdp_rest_pm, "Yes, more violence", "Similar to rest of war"))))]
    datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 12, ordering = FALSE))
  })
  observeEvent(input$overview_table_rows_selected, {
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
    lab <- if (input$mode == "phase") paste0(names(PHASES)[PHASES == input$phase], ": ", fmt_s(v), " \u00b5g/m\u00b3")
           else paste0(format(cur_month(), "%b %Y"), ": ", fmt(v, digits_for(input$var)))
    paste0("<b>", geo_props$name, "</b><br>", geo_props$governorate, " governorate<br>", lab)
  }

  output$map_title <- renderText(if (input$mode == "phase") paste("PM2.5 change vs pre-conflict \u2014", names(PHASES)[PHASES == input$phase])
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

  # ---- district panel ----
  output$ts_title <- renderText({
    gp <- geo_props[name == input$district]
    paste0(input$district, " district \u00b7 ", gp$governorate, " \u00b7 ", format(gp$area_sqkm, big.mark = ","), " km\u00b2")
  })
  output$district_boxes <- renderUI({
    d <- monthly[district == input$district]
    clim <- d[month_date <= prewar_end_d, mean(pm25, na.rm = TRUE)]
    war <- d[month_date >= as.Date("2011-03-01"), mean(pm25_anomaly, na.rm = TRUE)]
    items <- list("Pre-war PM2.5 mean" = paste(fmt(clim), "\u00b5g/m\u00b3"), "War-period PM2.5 anomaly" = paste(fmt_s(war), "\u00b5g/m\u00b3"))
    if ("ucdp_events" %in% names(d)) items[["UCDP events 2011\u20132024"]] <- fmt(sum(d$ucdp_events, na.rm = TRUE), 0)
    stat_row(items)
  })
  output$ts <- renderPlotly({
    v <- if (input$mode == "phase") "pm25_anomaly" else input$var
    d <- monthly[district == input$district]
    p <- plot_ly(d, x = ~month_date) |>
      add_lines(y = d[[v]], name = var_label[[v]], line = list(color = "#b45309", width = 1.3))
    if (v == "pm25") p <- add_lines(p, y = d$pm25_clim_prewar, name = "Pre-war mean, same month", line = list(color = "grey", dash = "dot", width = 1))
    if (v == "pm25_anomaly") p <- add_lines(p, y = roll12(d$pm25_anomaly), name = "12-month centred mean", line = list(color = "#1f2328", width = 2))
    y2 <- "ucdp_events" %in% names(d) && !v %in% c("ucdp_events", "ucdp_deaths")
    if (y2) p <- add_bars(p, y = d$ucdp_events, name = "UCDP events (right axis)", yaxis = "y2", marker = list(color = "rgba(90,90,90,.35)"))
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

  # ---- case studies ----
  sel_case <- reactive(cases[id == input$case])
  output$case_title <- renderText({ c <- sel_case(); paste(c$id, "\u00b7", c$name) })
  output$case_meta <- renderUI({
    c <- sel_case()
    per <- if (c$start == c$end) format(c$start, "%d %b %Y") else paste(format(c$start, if (c$type == "acute") "%d %b %Y" else "%b %Y"), "\u2013",
                                                                         format(c$end, if (c$type == "acute") "%d %b %Y" else "%b %Y"))
    tagList(p(span(style = paste0("display:inline-block;width:12px;height:12px;border-radius:50%;margin-right:6px;background:", PATHWAY_COLS[[c$pathway]])),
              strong(c$pathway), " \u00b7 ", if (c$type == "acute") "acute event" else "long-duration process"),
            p(strong("District: "), c$district), p(strong("Event period: "), per),
            p(strong("Primary metric: "), c$metric), p(class = "case-desc", c$description))
  })
  output$case_boxes <- renderUI({
    c <- sel_case()
    b <- if (c$type == "acute") list("Week before" = fmt(c$before, 2), "Event" = fmt(c$during, 2), "Week after" = fmt(c$after, 2))
         else list("Event period vs pre-war" = paste(fmt_s(c$event_anom), "\u00b5g/m\u00b3"),
                   "Rest of war vs pre-war" = if (is.na(c$rest_anom)) "\u2014 (whole war)" else paste(fmt_s(c$rest_anom), "\u00b5g/m\u00b3"),
                   "Event months above pre-war" = paste0(c$pct_above, "%"))
    if (!is.na(c$ucdp_event_pm)) b <- c(b, list(
      "UCDP events / month, event period" = fmt(c$ucdp_event_pm, 1),
      "UCDP events / month, rest of war" = if (is.na(c$ucdp_rest_pm)) "\u2014 (whole war)" else fmt(c$ucdp_rest_pm, 1)))
    tagList(stat_row(b),
            if (!is.na(c$ucdp_event_pm) && c$ucdp_event_pm < 1)
              p(class = "small-note", "UCDP records almost no violence in this district during the event period: this process (economic or infrastructure change rather than fighting) is invisible to conflict-event data, which is why it is studied as a case study."))
  })
  output$case_plot <- renderPlotly({
    c <- sel_case(); d <- monthly[district == c$district & month_date >= as.Date("2011-03-01")]
    plot_ly(d, x = ~month_date) |>
      add_lines(y = ~pm25_anomaly, name = "Monthly PM2.5 anomaly", line = list(color = "#b45309", width = 1.1)) |>
      add_lines(y = roll12(d$pm25_anomaly), name = "12-month centred mean", line = list(color = "#1f2328", width = 2)) |>
      add_bars(y = if ("ucdp_events" %in% names(d)) d$ucdp_events else NA, name = "UCDP events (right axis)", yaxis = "y2",
               marker = list(color = "rgba(90,90,90,.22)")) |>
      layout(yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, rangemode = "tozero", title = ""), bargap = 0,
             shapes = list(list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, x0 = c$start - 15, x1 = c$end + 15,
                                fillcolor = adjustcolor(PATHWAY_COLS[[c$pathway]], 0.2), line = list(width = 0)),
                           list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 0, y1 = 0, line = list(dash = "dot", color = "grey"))),
             yaxis = list(title = "PM2.5 vs pre-war mean (\u00b5g/m\u00b3)"), xaxis = list(title = ""), hovermode = "x unified",
             legend = list(orientation = "h", y = -0.15), paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
             title = list(text = paste0("Monthly PM2.5 in ", c$district, ", March 2011\u2013December 2024 (shaded: event period)"), font = list(size = 13))) |>
      config(displaylogo = FALSE)
  })
  output$acute_wrap <- renderUI(if (sel_case()$type == "acute") plotlyOutput("acute_plot", height = "320px"))
  output$acute_plot <- renderPlotly({
    c <- sel_case(); a <- acute[id == c$id]; req(nrow(a) > 0)
    ylab <- if (a$metric[1] == "Fire PM2.5") "Fire-attributable PM2.5 (\u00b5g/m\u00b3)" else "HSTCM NO\u2082 (10\u00b9\u2075 molec/cm\u00b2)"
    plot_ly(a, x = ~date) |>
      add_bars(y = ~fire_count, name = "Active-fire detections (right axis)", yaxis = "y2", marker = list(color = "rgba(213,94,0,.25)")) |>
      add_trace(y = ~value, type = "scatter", mode = "lines+markers", name = paste(ylab, "(district mean)"),
                line = list(color = PATHWAY_COLS[[c$pathway]], width = 2), marker = list(color = PATHWAY_COLS[[c$pathway]])) |>
      layout(shapes = list(list(type = "rect", xref = "x", yref = "paper", y0 = 0, y1 = 1, x0 = c$start - 0.5, x1 = c$end + 0.5,
                                fillcolor = "rgba(120,120,120,.18)", line = list(width = 0))),
             yaxis = list(title = ylab), yaxis2 = list(overlaying = "y", side = "right", showgrid = FALSE, rangemode = "tozero", title = ""),
             xaxis = list(title = ""), legend = list(orientation = "h", y = -0.2), hovermode = "x unified",
             title = list(text = "Daily, seven days before to seven days after (grey: event days)", font = list(size = 13)),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
      config(displaylogo = FALSE)
  })
  output$case_table <- renderDT({
    t <- cases[, .(ID = id, `Case study` = name, Pathway = pathway, Type = ifelse(type == "acute", "Acute event", "Long-duration process"),
                   District = district,
                   `Event period` = ifelse(type == "acute", paste(format(start, "%d %b %Y"), "\u2013", format(end, "%d %b %Y")),
                                           paste(format(start, "%b %Y"), "\u2013", format(end, "%b %Y"))),
                   Result = ifelse(type == "acute",
                                   paste0(metric, ": ", fmt(before, 2), " \u2192 ", fmt(during, 2), " \u2192 ", fmt(after, 2), " (before \u2192 event \u2192 after)"),
                                   paste0("PM2.5 ", fmt_s(event_anom), " \u00b5g/m\u00b3 in event period vs ",
                                          ifelse(is.na(rest_anom), "\u2014 (whole war)", paste(fmt_s(rest_anom), "\u00b5g/m\u00b3")), " rest of war")))]
    datatable(t, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 12, ordering = FALSE))
  })
  observeEvent(input$case_table_rows_selected, updateSelectInput(session, "case", selected = cases$id[input$case_table_rows_selected]))

  # ---- regression ----
  if (!is.null(reg)) {
    reg_sel <- reactive(reg[spec == input$spec & term %in% input$terms])
    output$coef <- renderPlotly({
      d <- copy(reg_sel()); req(nrow(d) > 0)
      lev <- rev(unique(reg$outcome)); d[, yi := match(outcome, lev)]
      cols <- c("Lead (t+1, placebo)" = "#999999", "Same month (t)" = "#0072B2", "Lag 1 (t-1)" = "#56B4E9",
                "Lag 2 (t-2)" = "#009E73", "Cumulative (t to t-2)" = "#D55E00", "Neighbouring districts (t)" = "#CC79A7")
      tms <- intersect(names(cols), unique(d$term)); off <- if (length(tms) > 1) seq(-0.3, 0.3, length.out = length(tms)) else 0
      p <- plot_ly()
      for (j in seq_along(tms)) {
        tm <- tms[j]; x <- d[term == tm]
        p <- add_trace(p, type = "scatter", mode = "markers", x = x$est, y = x$yi + off[j], name = tm,
                       error_x = list(type = "data", symmetric = FALSE, array = x$ci_hi - x$est, arrayminus = x$est - x$ci_lo, color = cols[[tm]]),
                       marker = list(color = ifelse(x$q_bh < 0.05, cols[[tm]], "white"), size = 9, line = list(color = cols[[tm]], width = 2)),
                       text = sprintf("%s<br>%s: %.3f (95%% CI %.3f to %.3f)<br>p = %.3f, q = %.3f", x$outcome, tm, x$est, x$ci_lo, x$ci_hi, x$p, x$q_bh),
                       hoverinfo = "text")
      }
      layout(p, xaxis = list(title = "Change in outcome (SD) per unit of log(1 + events)", zeroline = TRUE),
             yaxis = list(title = "", tickvals = seq_along(lev), ticktext = lev, range = c(0.4, length(lev) + 0.6)),
             legend = list(orientation = "h", y = -0.15),
             shapes = list(list(type = "line", x0 = 0, x1 = 0, yref = "paper", y0 = 0, y1 = 1, line = list(dash = "dot", color = "grey"))),
             paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
        config(displaylogo = FALSE)
    })
    output$coef_table <- renderDT({
      d <- reg_sel()[, .(Outcome = outcome, Term = term, Estimate = round(est, 3), SE = round(se, 3),
                         `95% CI` = sprintf("%.3f to %.3f", ci_lo, ci_hi), p = signif(p, 2), q = signif(q_bh, 2), N = n, Period = period)]
      datatable(d, rownames = FALSE, options = list(pageLength = 15, dom = "tip"))
    })
  }
}
prewar_end_d <- as.Date("2011-02-28")

shinyApp(ui, server)

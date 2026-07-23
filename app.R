# ---------------------------------------------------------------------------
# Cyclosporiasis surveillance tracker
#
# Weekly NNDSS cyclosporiasis case counts by US state, with a clickable
# choropleth and per-state epi curves.
#
# Run with:  shiny::runApp("cyclospora-tracker")
# Data:      data-raw/fetch_data.R  (see README.md)
# ---------------------------------------------------------------------------

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(leaflet)
library(DT)
library(scales)
library(usmap)

# R/helpers.R is auto-sourced by Shiny.

source("data-raw/fetch_data.R")
source("data-raw/fetch_population.R")

# --- Load once at startup ---------------------------------------------------

weekly    <- load_weekly()
pop       <- load_population()
states_sf <- load_states_sf(shift = FALSE)

IS_SIMULATED <- any(weekly$source == "simulated")
YEARS        <- sort(unique(weekly$mmwr_year))
LATEST_YEAR  <- max(YEARS)
LATEST_WEEK  <- weekly |>
  filter(mmwr_year == LATEST_YEAR) |>
  pull(mmwr_week) |>
  max()

# --- Theme ------------------------------------------------------------------

safe_font <- function(name) {
  f <- try(font_google(name), silent = TRUE)
  if (inherits(f, "try-error")) NULL else f
}

app_theme <- bs_theme(
  version      = 5,
  bg           = INK,
  fg           = TEXT,
  primary      = ACCENT,
  secondary    = MUTED,
  base_font    = safe_font("IBM Plex Sans"),
  heading_font = safe_font("IBM Plex Sans Condensed"),
  code_font    = safe_font("IBM Plex Mono"),
  "card-bg"           = PANEL,
  "card-border-color" = RULE,
  "border-color"      = RULE
)

app_css <- HTML(sprintf("
  .value-box-title { letter-spacing: .08em; text-transform: uppercase; font-size: .72rem; }
  .bslib-value-box .value-box-value { font-family: 'IBM Plex Mono', monospace; }
  .eyebrow { color: %s; letter-spacing: .16em; text-transform: uppercase;
             font-size: .70rem; margin-bottom: .15rem; }
  .provenance { color: %s; font-size: .78rem; border-top: 1px solid %s;
                padding-top: .6rem; margin-top: .8rem; }
  .sim-banner { background: %s22; border: 1px solid %s; color: %s;
                border-radius: .4rem; padding: .5rem .75rem; font-size: .82rem; }
  .leaflet-container { background: %s !important; }
  .dataTables_wrapper { color: %s; }
", MUTED, MUTED, RULE, FLAG, FLAG, FLAG, INK, MUTED))

# Bootstrap 5.3 colour-mode overrides, so the chrome flips without a recompile
dark_css <- HTML(dark_mode_css())

# --- UI ---------------------------------------------------------------------

ui <- page_sidebar(
  theme = app_theme,
  title = "Cyclosporiasis surveillance",
  # Without this, page_sidebar makes every descendant a fill item: explicit
  # plot heights get overridden and the page is crushed into the viewport.
  # With it, the page scrolls and each card sizes to its declared content.
  fillable = FALSE,
  tags$head(tags$style(app_css), tags$style(dark_css)),
  
  sidebar = sidebar(
    width = 300,
    
    # bslib >= 0.7. Sets data-bs-theme on <html> and exposes "light"/"dark".
    input_dark_mode(id = "color_mode", mode = "light"),
    
    div(class = "eyebrow", "Season"),
    selectInput(
      "year", NULL,
      choices  = rev(YEARS),
      selected = LATEST_YEAR
    ),
    
    div(class = "eyebrow", "MMWR weeks"),
    sliderInput(
      "weeks", NULL,
      min = 1, max = 52, value = c(1, 52), step = 1, sep = "",
      animate = animationOptions(interval = 450, loop = TRUE)
    ),
    helpText(
      "Press play to step the map through the season. ",
      "Shaded band on epi curves is weeks ",
      SEASON_WEEKS[1], "-", SEASON_WEEKS[2], ", when domestically acquired ",
      "illness onsets cluster."
    ),
    
    div(class = "eyebrow", "Map metric"),
    radioButtons(
      "metric", NULL,
      choices = c(
        list("Cases in window" = "total"),
        if (!is.null(pop)) list("Cases per 100,000" = "rate"),
        list("Peak weekly cases" = "peak")
      ) |> unlist(),
      selected = "total"
    ),
    
    checkboxInput("log_scale", "Log colour scale", value = TRUE),
    
    hr(),
    actionButton("clear", "Clear state selection", class = "btn-sm btn-outline-secondary"),
    
    div(
      class = "provenance",
      if (IS_SIMULATED) {
        div(class = "sim-banner",
            strong("Simulated data."),
            " No surveillance file was found, so the app is running on ",
            "structurally realistic but epidemiologically meaningless counts. ",
            "Run data-raw/fetch_data.R to load NNDSS data.")
      } else {
        HTML(paste0(
          "Source: CDC NNDSS weekly tables. Counts are provisional and revised ",
          "as jurisdictions reconcile reports; recent weeks are undercounted ",
          "because of reporting lag."
        ))
      }
    )
  ),
  
  # --- Headline numbers ---
  layout_columns(
    fill = FALSE,
    col_widths = c(3, 3, 3, 3),
    value_box(
      title = "Cases in window", height = "110px",
      value = textOutput("kpi_total", inline = TRUE),
      showcase = NULL
    ),
    value_box(
      title = "Jurisdictions reporting", height = "110px",
      value = textOutput("kpi_states", inline = TRUE)
    ),
    value_box(
      title = "Peak week", height = "110px",
      value = textOutput("kpi_peak", inline = TRUE)
    ),
    value_box(
      title = "Vs same window, prior year", height = "110px",
      value = textOutput("kpi_yoy", inline = TRUE)
    )
  ),
  
  # --- Map + detail ---
  layout_columns(
    col_widths = c(7, 5),
    
    card(
      full_screen = TRUE,
      card_header("Click a state for detail"),
      card_body(
        padding = 0,
        leafletOutput("map", height = "520px")
      )
    ),
    
    card(
      full_screen = TRUE,
      card_header(textOutput("detail_title", inline = TRUE)),
      card_body(
        plotOutput("epi_curve",      height = "270px"),
        plotOutput("season_heatmap", height = "250px")
      )
    )
  ),
  
  # --- Supporting views ---
  navset_card_tab(
    nav_panel(
      "Ranking",
      plotOutput("ranking", height = "420px")
    ),
    nav_panel(
      "National trend",
      plotOutput("national", height = "420px")
    ),
    nav_panel(
      "Table",
      DTOutput("table")
    ),
    nav_panel(
      "Notes",
      card_body(
        markdown(paste0(
          "**What is counted.** NNDSS weekly tables report cases notified by ",
          "state and territorial health departments. Counts are *provisional*: ",
          "they are revised for months afterwards, and finalised annual data ",
          "routinely differ from the provisional weekly figures.\n\n",
          "**Reporting lag.** CDC works to roughly a six-week lag between ",
          "illness onset and a case appearing in surveillance. The last few ",
          "weeks of any season are always artificially low. Treat a downturn ",
          "at the right-hand edge of an epi curve as an artefact until it ",
          "survives two or three more weeks of data.\n\n",
          "**Confirmed vs probable.** CDC's cyclosporiasis surveillance ",
          "updates count laboratory-confirmed cases; individual states may ",
          "publish confirmed plus probable, so state dashboards can show ",
          "higher numbers than the federal total for the same jurisdiction.\n\n",
          "**Domestic vs travel-associated.** The weekly NNDSS table does not ",
          "split these. The seasonal band shaded on the epi curves is a ",
          "reasonable proxy for domestically acquired illness but not a ",
          "substitute for the case-level exposure data.\n\n",
          "**New York.** NNDSS reports New York State and New York City as ",
          "separate reporting areas. They are summed into a single New York ",
          "here; see `reporting_area_to_state()` in `R/helpers.R`.\n\n",
          "**Denominators.** Incidence uses Census Bureau state population ",
          "estimates for the matching year where available, and the nearest ",
          "available year otherwise."
        ))
      )
    )
  )
)

# --- Server -----------------------------------------------------------------

server <- function(input, output, session) {
  
  # Everything rendered server-side (ggplot PNGs, leaflet polygons) has to be
  # told the mode explicitly - CSS cannot reach it.
  pal <- reactive(palette_for(input$color_mode %||% "light"))
  
  selected_state <- reactiveVal(NULL)
  
  observeEvent(input$clear, selected_state(NULL))
  
  observeEvent(input$map_shape_click, {
    clicked <- input$map_shape_click$id
    if (!is.null(clicked) && identical(clicked, selected_state())) {
      selected_state(NULL)          # clicking the active state deselects it
    } else {
      selected_state(clicked)
    }
  })
  
  # --- Filtered data ---
  
  window_data <- reactive({
    weekly |>
      filter(
        mmwr_year == as.integer(input$year),
        mmwr_week >= input$weeks[1],
        mmwr_week <= input$weeks[2]
      )
  })
  
  # One row per state for the current window and metric
  state_metric <- reactive({
    d <- window_data() |>
      group_by(state) |>
      summarise(
        total = sum_or_na(cases),
        peak  = if (all(is.na(cases))) NA_real_ else max(cases, na.rm = TRUE),
        .groups = "drop"
      )
    
    if (!is.null(pop)) {
      yr <- as.integer(input$year)
      p  <- pop |>
        group_by(state) |>
        slice_min(abs(year - yr), n = 1, with_ties = FALSE) |>
        ungroup() |>
        select(state, population)
      d <- left_join(d, p, by = "state") |>
        mutate(rate = 1e5 * total / population)
    } else {
      d$population <- NA_real_
      d$rate       <- NA_real_
    }
    
    d$value <- switch(
      input$metric,
      total = d$total,
      peak  = d$peak,
      rate  = d$rate
    )
    d
  })
  
  metric_label <- reactive({
    switch(
      input$metric,
      total = "Cases",
      peak  = "Peak weekly cases",
      rate  = "Cases per 100,000"
    )
  })
  
  # --- KPIs ---
  
  output$kpi_total <- renderText({
    comma(sum(window_data()$cases, na.rm = TRUE))
  })
  
  output$kpi_states <- renderText({
    n <- window_data() |>
      group_by(state) |>
      summarise(t = sum_or_na(cases), .groups = "drop") |>
      filter(!is.na(t), t > 0) |>
      nrow()
    as.character(n)
  })
  
  output$kpi_peak <- renderText({
    d <- window_data() |>
      group_by(mmwr_week) |>
      summarise(t = sum(cases, na.rm = TRUE), .groups = "drop")
    if (!nrow(d) || all(d$t == 0)) return("--")
    wk <- d$mmwr_week[which.max(d$t)]
    paste0("Wk ", wk)
  })
  
  output$kpi_yoy <- renderText({
    yr <- as.integer(input$year)
    this_yr <- sum(window_data()$cases, na.rm = TRUE)
    prev <- weekly |>
      filter(
        mmwr_year == yr - 1L,
        mmwr_week >= input$weeks[1],
        mmwr_week <= input$weeks[2]
      ) |>
      pull(cases) |>
      sum(na.rm = TRUE)
    if (prev == 0) return("--")
    pct <- 100 * (this_yr - prev) / prev
    paste0(ifelse(pct >= 0, "+", ""), round(pct), "%")
  })
  
  # --- Map ---
  
  map_data <- reactive({
    left_join(states_sf, state_metric(), by = "state")
  })
  
  pal_fn <- reactive({
    v <- map_data()$value
    rng <- range(v, na.rm = TRUE)
    if (!is.finite(rng[2]) || rng[2] <= 0) rng <- c(0, 1)
    
    if (isTRUE(input$log_scale)) {
      colorNumeric(pal()$ramp, domain = log1p(c(0, rng[2])), na.color = pal()$rule)
    } else {
      colorNumeric(pal()$ramp, domain = c(0, rng[2]), na.color = pal()$rule)
    }
  })
  
  fill_for <- function(v) {
    p <- pal_fn()
    if (isTRUE(input$log_scale)) p(log1p(v)) else p(v)
  }
  
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(
      zoomControl = TRUE, minZoom = 3, maxZoom = 7, attributionControl = TRUE
    )) |>
      addProviderTiles(
        pal()$tiles,
        options = providerTileOptions(opacity = 0.55)
      ) |>
      setView(lng = -98.6, lat = 39.5, zoom = 4)
  })
  
  observe({
    d <- map_data()
    
    shown <- if (identical(input$metric, "rate")) {
      ifelse(is.na(d$value), "not reportable / no denominator", sprintf("%.2f", d$value))
    } else {
      ifelse(is.na(d$value), "not reportable", comma(d$value))
    }
    
    lbl <- sprintf(
      "<div style='font-family:IBM Plex Sans,sans-serif'>
         <strong>%s</strong><br/>%s: <span style='font-family:monospace'>%s</span>
       </div>",
      d$state, metric_label(), shown
    ) |> lapply(htmltools::HTML)
    
    leafletProxy("map", data = d) |>
      clearShapes() |>
      addPolygons(
        layerId      = ~state,
        fillColor    = fill_for(d$value),
        fillOpacity  = 0.85,
        color        = pal()$rule,
        weight       = 0.8,
        label        = lbl,
        highlightOptions = highlightOptions(
          weight = 2.5, color = pal()$accent, fillOpacity = 0.95, bringToFront = TRUE
        )
      ) |>
      addLegend(
        layerId  = "legend",
        position = "bottomright",
        colors   = c(fill_for(legend_breaks()), pal()$rule),
        labels   = c(legend_labels(), "not reportable"),
        title    = metric_label(),
        opacity  = 0.9
      )
  })
  
  legend_breaks <- reactive({
    v <- map_data()$value
    v <- v[is.finite(v)]
    mx <- if (length(v)) max(v) else 1
    if (mx <= 0) mx <- 1
    seq(0, mx, length.out = 5)
  })
  
  legend_labels <- reactive({
    b <- legend_breaks()
    if (identical(input$metric, "rate")) sprintf("%.2f", b) else comma(round(b))
  })
  
  # Outline the selected state without redrawing the whole layer
  observe({
    s <- selected_state()
    proxy <- leafletProxy("map") |> clearGroup("selection")
    if (!is.null(s)) {
      geom <- states_sf[states_sf$state == s, ]
      proxy |>
        addPolygons(
          data = geom, group = "selection",
          fill = FALSE, color = pal()$accent, weight = 3, opacity = 1
        )
    }
  })
  
  # --- Detail panel ---
  
  output$detail_title <- renderText({
    s <- selected_state()
    if (is.null(s)) "United States - all reporting jurisdictions" else s
  })
  
  detail_series <- reactive({
    s <- selected_state()
    d <- if (is.null(s)) weekly else filter(weekly, state == s)
    d |>
      group_by(mmwr_year, mmwr_week) |>
      summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop")
  })
  
  output$epi_curve <- renderPlot({
    p  <- pal()
    d  <- detail_series()
    yr <- as.integer(input$year)
    
    ggplot(d, aes(mmwr_week, cases, group = mmwr_year)) +
      season_band(p) +
      geom_line(
        data = filter(d, mmwr_year != yr),
        colour = p$muted, alpha = 0.35, linewidth = 0.4
      ) +
      geom_line(
        data = filter(d, mmwr_year == yr),
        colour = p$accent, linewidth = 1.1
      ) +
      annotate(
        "rect",
        xmin = input$weeks[1] - 0.5, xmax = input$weeks[2] + 0.5,
        ymin = -Inf, ymax = Inf,
        fill = NA, colour = p$text, linetype = "dotted", linewidth = 0.4
      ) +
      scale_x_continuous(limits = c(1, 53), breaks = seq(4, 52, 8)) +
      labs(
        title    = paste0("Weekly cases, ", yr, " against ",
                          min(YEARS), "-", max(YEARS)),
        subtitle = "Dotted box marks the selected week window",
        x = "MMWR week", y = "Cases"
      ) +
      theme_surveillance(p)
  }, bg = "transparent")
  
  output$season_heatmap <- renderPlot({
    p <- pal()
    d <- detail_series()
    ggplot(d, aes(mmwr_week, factor(mmwr_year), fill = cases)) +
      geom_tile() +
      scale_fill_gradientn(
        colours = p$ramp, trans = "log1p", name = "Cases",
        # linear breaks bunch up at the top under log1p; space them in
        # transformed units instead
        breaks = function(lims) {
          unique(round(expm1(seq(0, log1p(max(lims)), length.out = 5))))
        },
        guide = guide_colourbar(
          barheight = grid::unit(3.2, "cm"), barwidth = grid::unit(0.35, "cm")
        )
      ) +
      scale_x_continuous(limits = c(0.5, 53.5), breaks = seq(4, 52, 8), expand = c(0, 0)) +
      labs(title = "Seasonality", x = "MMWR week", y = NULL) +
      theme_surveillance(p)
  }, bg = "transparent")
  
  # --- Ranking ---
  
  output$ranking <- renderPlot({
    p <- pal()
    d <- state_metric() |>
      filter(!is.na(value)) |>
      slice_max(value, n = 20, with_ties = FALSE) |>
      mutate(state = reorder(state, value))
    
    validate(need(nrow(d) > 0, "No cases reported in this window."))
    
    ggplot(d, aes(value, state, fill = value)) +
      geom_col(width = 0.72) +
      scale_fill_gradientn(colours = p$ramp, guide = "none") +
      scale_x_continuous(expand = expansion(mult = c(0, 0.06))) +
      labs(
        title = paste0(metric_label(), ", ", input$year,
                       " weeks ", input$weeks[1], "-", input$weeks[2]),
        x = metric_label(), y = NULL
      ) +
      theme_surveillance(p, base_size = 13)
  }, bg = "transparent")
  
  # --- National trend ---
  
  output$national <- renderPlot({
    p <- pal()
    d <- weekly |>
      group_by(mmwr_year, mmwr_week, week_ending) |>
      summarise(cases = sum(cases, na.rm = TRUE), .groups = "drop") |>
      arrange(week_ending)
    
    ggplot(d, aes(week_ending, cases)) +
      geom_col(fill = p$accent, alpha = 0.85, width = 6) +
      scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
      labs(
        title    = "National weekly cases, all reporting jurisdictions",
        subtitle = "Provisional counts; the final weeks are incomplete",
        x = NULL, y = "Cases"
      ) +
      theme_surveillance(p, base_size = 13)
  }, bg = "transparent")
  
  # --- Table ---
  
  output$table <- renderDT({
    d <- state_metric() |>
      arrange(desc(total)) |>
      transmute(
        State = state,
        `Cases in window` = total,
        `Peak weekly` = peak,
        `Population` = ifelse(is.na(population), NA, round(population)),
        `Per 100,000` = ifelse(is.na(rate), NA, round(rate, 3))
      )
    
    # Empty columns are worse than absent ones - they look like missing data
    # rather than an absent denominator file
    if (all(is.na(d$Population))) d <- select(d, -Population, -`Per 100,000`)
    
    datatable(
      d,
      rownames  = FALSE,
      selection = "single",
      style     = "bootstrap5",
      class     = "table table-sm table-borderless",
      options   = list(pageLength = 15, dom = "tip")
    )
  })
  
  # Selecting a table row drives the map selection too
  observeEvent(input$table_rows_selected, ignoreNULL = FALSE, {
    i <- input$table_rows_selected
    if (length(i) != 1) return()
    d <- state_metric() |> arrange(desc(total))
    selected_state(d$state[i])
  })
}

shinyApp(ui, server)
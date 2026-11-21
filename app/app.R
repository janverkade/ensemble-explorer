# app/app.R ------------------------------------------------------------------
# Ensemble explorer: pick a stored run, check the DWD server, fetch the latest
# run in a background process, and show Tables I, II and III, each with a map.
# Run from RStudio ("Run App") or:  shiny::runApp("app")
# Needs: shiny, DT, callr (renv::install(c("shiny", "DT", "callr")))

library(shiny)
library(DT)
library(DBI)
library(leaflet)

# Shiny runs the app with app/ as working directory, so anchor all paths at the
# project root explicitly.
root <- if (file.exists("../load_all.R")) normalizePath("..") else normalizePath(".")
options(ensemble.root = root)
source(file.path(root, "load_all.R"))

src   <- sources$icon_eu_eps
units <- load_units()
map_polys <- load_map_polygons() |>
  inner_join(filter(units, level == "subbasin") |> select(subbasin_id, name, basin),
             by = "subbasin_id")
map_bbox <- sf::st_bbox(map_polys)
# label positions: a point guaranteed to lie inside each (possibly concave) polygon
map_centres <- local({
  xy <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(map_polys)))
  tibble::tibble(subbasin_id = map_polys$subbasin_id, lng = xy[, 1], lat = xy[, 2])
})
tz_choices <- c("UTC", "Europe/Amsterdam")
run_label  <- function(x) format(x, "%a %Y-%m-%d %H UTC")
sc_day <- map_scale("member", FALSE)   # colour classes, shared by maps and tables I-II
sc_tot <- map_scale("member", TRUE)

# "Saturday, November 21, 2026 06 UTC", independent of the system locale
forecast_label <- function(x) {
  wd <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  mo <- c("January", "February", "March", "April", "May", "June", "July", "August",
          "September", "October", "November", "December")
  sprintf("%s, %s %d, %d %s UTC", wd[lubridate::wday(x, week_start = 1)],
          mo[lubridate::month(x)], lubridate::mday(x), lubridate::year(x), format(x, "%H"))
}

# Unit selector for tables II and III, given the basin: the whole basin first,
# then its sub-basins from upstream to downstream
unit_choices <- function(basin_name) {
  d <- units |>
    filter(basin == basin_name) |>
    arrange(level != "basin", order) |>
    mutate(label = if_else(level == "basin", paste0(name, " (whole basin)"), name))
  setNames(d$subbasin_id, d$label)
}
whole_basin_id <- function(basin_name) units$subbasin_id[units$name == basin_name & units$level == "basin"]

with_db <- function(f) {
  con <- db_connect()
  on.exit(dbDisconnect(con))
  f(con)
}

# Ingest runs in a separate R process so the app stays responsive.
start_ingest <- function(status_file, log_file, workers = 2) {
  callr::r_bg(
    function(status_file, workers, root) {
      options(ensemble.root = root)
      source(file.path(root, "load_all.R"))
      library(DBI)
      src  <- sources$icon_eu_eps
      con  <- db_connect()
      on.exit(dbDisconnect(con))
      grid <- get_grid(src)
      w    <- build_cell_weights(grid, load_basins())
      run_pipeline(
        src, con, w, workers = workers,
        progress = function(i, n, f) writeLines(sprintf("download %d/%d", i, n), status_file),
        status   = function(x) writeLines(x, status_file))
    },
    args   = list(status_file = status_file, workers = workers, root = root),
    stdout = log_file, stderr = "2>&1")
}

note_days <- paste(
  "\u2248 = approximate: a 3 h / 6 h interval was split at local midnight.",
  "(n u) = the forecast covers only n hours of that day.")
note_stats <- paste(
  "Statistics across the ensemble members. Total = per-member total over the whole",
  "forecast, then the statistic (not a sum of the daily statistics).", note_days)

# Map panel shown next to each table
map_panel <- function(id) {
  tagList(
    h5(textOutput(paste0(id, "_title"))),
    htmlOutput(paste0(id, "_whole")),
    div(style = "background:#f4f6f8; border:1px solid #ccd;",
        leafletOutput(id, height = 520)))
}

note_click <- paste(
  "Click a cell to show that period",
  "(and, in tables II and III, that quantile or event) on the map.",
  "Click a sub-basin on the map to select it. The map period can also be set with the slider.")

ui <- fluidPage(
  titlePanel("Ensemble explorer"),
  sidebarLayout(
    sidebarPanel(
      width = 2,
      h4("Data"),
      selectInput("run", "Stored run", choices = NULL),
      actionButton("check", "Check DWD server"),
      verbatimTextOutput("server_msg", placeholder = TRUE),
      actionButton("fetch", "Fetch latest run", class = "btn-primary"),
      verbatimTextOutput("ingest_status", placeholder = TRUE),
      verbatimTextOutput("db_info", placeholder = TRUE),
      hr(),
      h4("Display"),
      selectInput("tz", "Display time zone", tz_choices, selected = "UTC"),
      selectInput("basin", "Basin", c("Maas", "Rijn")),
      conditionalPanel(
        "input.tabs == 'I'",
        tags$label("Ensemble member", `for` = "member"),
        div(style = "display:flex; gap:6px; align-items:flex-start;",
            actionButton("member_prev", "\u25C0"),
            numericInput("member", NULL, 1, min = 1, max = src$n_members,
                         step = 1, width = "90px"),
            actionButton("member_next", "\u25B6"))),
      conditionalPanel(
        "input.tabs == 'II' || input.tabs == 'III'",
        selectInput("unit", "Unit within basin", unit_choices("Maas"),
                    selected = whole_basin_id("Maas"))),
      conditionalPanel(
        "input.tabs == 'II'",
        selectInput("map_q", "Map: quantile",
                    setNames(c(quantile_levels, "mean"), c(quantile_labels, "Mean")),
                    selected = "50")),
      conditionalPanel(
        "input.tabs == 'III'",
        selectInput("map_event", "Map: event", event_labels, selected = "P \u2265 5 mm")),
      hr(),
      h4("Map period"),
      sliderInput("map_period", NULL, min = 1, max = 2, value = 1, step = 1,
                  ticks = FALSE, width = "100%",
                  animate = animationOptions(interval = 1500, loop = FALSE)),
      textOutput("map_period_label")
    ),
    mainPanel(
      width = 10,
      tabsetPanel(
        id = "tabs",
        tabPanel("I: basin precipitation", value = "I",
                 fluidRow(
                   column(7, h4(textOutput("title_I")), DTOutput("tab_I"),
                          p(em("Units run from upstream to downstream. Colours as on the map: daily totals",
                               "\u2265 5 mm yellow, \u2265 10 mm orange, \u2265 20 mm red;",
                               "the Total column (whole forecast) uses the map's total scale.",
                               note_days, note_click))),
                   column(5, map_panel("mapI")))),
        tabPanel("II: quantiles", value = "II",
                 fluidRow(
                   column(7, h4(textOutput("title_II")), DTOutput("tab_II"),
                          p(em(note_stats, "Colours as on the map (mm rows only).",
                               "Range = P100 \u2212 P0. Range / mean and SD / mean are relative",
                               "measures of ensemble spread (uncertainty); they are not shown (\u2013)",
                               "when the mean is below 0.1 mm, where a ratio is meaningless.",
                               note_click))),
                   column(5, map_panel("mapII")))),
        tabPanel("III: events", value = "III",
                 fluidRow(
                   column(7, h4(textOutput("title_III")), DTOutput("tab_III"),
                          p(em("Probability in % of each event (share of ensemble members).",
                               "P = 0 mm means at most 0.01 mm, P > 0 mm more than 0.01 mm",
                               "(this tolerance removes numerical noise); P \u2265 x mm means at least x mm.",
                               note_stats, note_click))),
                   column(5, map_panel("mapIII"))))
      )
    )
  )
)

# Polygons, labels and legend of one map. d: sf data with col, lab, is_sel, lng, lat.
add_layers <- function(m, d, sc) {
  m |>
    addPolygons(data = d, group = "units", layerId = ~subbasin_id,
                fillColor = ~col, fillOpacity = 0.85,
                color = ~ifelse(is_sel, "#000000", "#555555"),
                weight = ~ifelse(is_sel, 3.5, 1), label = ~lab,
                highlightOptions = highlightOptions(weight = 3, color = "#000000",
                                                    bringToFront = TRUE)) |>
    addLabelOnlyMarkers(
      data = d, lng = ~lng, lat = ~lat, group = "units",
      label = lapply(paste0("<b>", d$name, "</b><br>", map_fmt(d$value, sc)),
                     htmltools::HTML),
      labelOptions = labelOptions(
        noHide = TRUE, textOnly = TRUE, direction = "center",
        style = list("font-size" = "10px", "line-height" = "11px", "color" = "#111",
                     "text-align" = "center", "pointer-events" = "none",
                     "text-shadow" = "0 0 3px #fff, 0 0 3px #fff, 0 0 3px #fff"))) |>
    addLegend("bottomright", colors = sc$cols, labels = sc$labels,
              title = sc$title, opacity = 0.9)
}

server <- function(input, output, session) {
  status_file <- tempfile(fileext = ".status")
  log_file    <- tempfile(fileext = ".log")
  bg          <- reactiveVal(NULL)
  runs_ver    <- reactiveVal(0)
  jump_newest <- reactiveVal(TRUE)   # select the most recent run (at start and after an ingest)

  # --- stored runs ----------------------------------------------------------
  stored_runs <- reactive({
    runs_ver()
    with_db(list_runs)
  })
  observe({
    r <- stored_runs()
    ch <- setNames(as.numeric(r$run_time), run_label(r$run_time))
    keep <- isolate(input$run)
    sel  <- if (isolate(jump_newest()) || is.null(keep) || !nzchar(keep) ||
                !(keep %in% as.character(ch))) {
      if (length(ch)) ch[[1]]
    } else keep
    updateSelectInput(session, "run", choices = ch, selected = sel)
    jump_newest(FALSE)
  })

  output$db_info <- renderText(
    paste0("Database: ", paths$db, "\nStored runs: ", nrow(stored_runs())))

  # --- server check -----------------------------------------------------------
  server_run <- eventReactive(input$check, {
    withProgress(message = "Asking the DWD server...", value = 0.5,
                 latest_complete_run(src))
  })
  output$server_msg <- renderText({
    r <- server_run()
    if (nrow(r) == 0) return("No complete run found")
    stored <- with_db(\(con) run_is_stored(con, src$id, r$init))
    paste0("Latest complete run: ", run_label(r$init), "\n",
           if (stored) "Already stored" else "Not stored yet")
  })

  # --- ingest in the background ------------------------------------------------
  observeEvent(input$fetch, {
    p <- bg()
    if (!is.null(p) && p$is_alive()) {
      showNotification("An ingest is already running", type = "warning")
      return()
    }
    if (file.exists(status_file)) unlink(status_file)
    bg(start_ingest(status_file, log_file))
  })

  observe({
    p <- bg(); req(p)
    invalidateLater(1000)
    if (!p$is_alive()) {
      res <- tryCatch(p$get_result(), error = function(e) e)
      bg(NULL)
      jump_newest(TRUE)
      runs_ver(isolate(runs_ver()) + 1)
      if (inherits(res, "error")) {
        showNotification(paste("Ingest failed:", conditionMessage(res),
                               "\nLog:", log_file), type = "error", duration = NULL)
      } else {
        showNotification("Ingest finished", type = "message")
      }
    }
  })

  output$ingest_status <- renderText({
    invalidateLater(1000)
    if (is.null(bg())) return("No ingest running")
    if (file.exists(status_file)) readLines(status_file, warn = FALSE)[1] else "starting..."
  })

  # --- shared data --------------------------------------------------------------
  run_time <- reactive({
    req(input$run)
    lubridate::as_datetime(as.numeric(input$run), tz = "UTC")
  })
  p_run <- reactive({
    with_db(\(con) read_run(con, src$id, run_time()))
  })
  # ensemble member: typed, stepped with the spinner / arrow keys, or with the
  # buttons (which wrap around 40 -> 1 and 1 -> 40)
  member <- reactive({
    m <- suppressWarnings(as.integer(round(input$member)))
    req(!is.na(m))
    min(max(m, 1L), src$n_members)
  })
  observeEvent(input$member_next, {
    updateNumericInput(session, "member",
                       value = if (member() >= src$n_members) 1 else member() + 1)
  })
  observeEvent(input$member_prev, {
    updateNumericInput(session, "member",
                       value = if (member() <= 1) src$n_members else member() - 1)
  })

  # clicking a sub-basin of the other basin on a map switches the basin first and
  # then selects that unit (hence the pending unit)
  pending_unit <- reactiveVal(NULL)
  observeEvent(input$basin, {
    sel <- pending_unit() %||% whole_basin_id(input$basin)
    pending_unit(NULL)
    updateSelectInput(session, "unit", choices = unit_choices(input$basin), selected = sel)
  })

  unit_name <- reactive({
    req(input$unit)
    units$name[units$subbasin_id == input$unit]
  })

  # common DT options for tables II and III
  stats_dt <- function(d, first_col) {
    datatable(d, rownames = FALSE, selection = list(mode = "single", target = "cell"),
              options = list(
                dom = "t", pageLength = 50, ordering = FALSE,
                columnDefs = list(list(className = "dt-center", targets = seq_len(ncol(d) - 1)))))
  }

  # --- Table I -------------------------------------------------------------------
  output$title_I <- renderText({
    req(input$run)
    sprintf("Forecast time: %s; member %s; calendar days in %s",
            forecast_label(run_time()), member(), input$tz)
  })

  output$tab_I <- renderDT({
    req(input$run)
    daily <- table_calendar_day(p_run(), member(), input$tz)
    tab   <- table_I(daily, units, input$basin)
    disp  <- table_I_display(tab)
    d     <- dplyr::rename(disp$data, Unit = label)
    k     <- length(disp$day_cols)
    total <- paste0("\u03A3 ", input$basin)

    datatable(d, rownames = FALSE, selection = list(mode = "single", target = "cell"),
              options = list(
                dom = "t", pageLength = 50, ordering = FALSE,
                columnDefs = list(
                  list(className = "dt-center", targets = seq_len(k + 1)),  # days + Total
                  list(visible = FALSE, targets = seq(k + 2, ncol(d) - 1)))))  |>  # v_* columns
      formatStyle("Unit", target = "row",
                  fontWeight = styleEqual(total, "bold"),
                  backgroundColor = styleEqual(total, "#eef2f7")) |>
      formatStyle(disp$day_cols, valueColumns = disp$val_cols,
                  backgroundColor = styleInterval(sc_day$cuts, sc_day$cols)) |>
      formatStyle("Total", valueColumns = "v_tot", fontWeight = "bold",
                  backgroundColor = styleInterval(sc_tot$cuts, sc_tot$cols))
  })

  # --- Table II: quantiles ---------------------------------------------------------
  output$title_II <- renderText({
    req(input$run, input$unit)
    sprintf("Forecast time: %s; %s: quantiles over %d members; calendar days in %s",
            forecast_label(run_time()), unit_name(), src$n_members, input$tz)
  })

  output$tab_II <- renderDT({
    req(input$run, input$unit)
    t2 <- table_II(table_members_day(p_run(), input$unit, input$tz))
    d  <- t2$data
    k  <- length(t2$day_cols)
    datatable(d, rownames = FALSE, selection = list(mode = "single", target = "cell"),
              options = list(
                dom = "t", pageLength = 50, ordering = FALSE,
                columnDefs = list(
                  list(className = "dt-center", targets = seq_len(k + 1)),
                  list(visible = FALSE, targets = seq(k + 2, ncol(d) - 1))))) |>
      formatStyle("Statistic", target = "row",
                  borderTop = styleEqual("Mean", "2px solid #777")) |>
      formatStyle(t2$day_cols, valueColumns = t2$val_cols,
                  backgroundColor = styleInterval(sc_day$cuts, sc_day$cols)) |>
      formatStyle("Total", valueColumns = "v_tot", fontWeight = "bold",
                  backgroundColor = styleInterval(sc_tot$cuts, sc_tot$cols))
  })

  # --- Table III: events ---------------------------------------------
  output$title_III <- renderText({
    req(input$run, input$unit)
    sprintf("Forecast time: %s; %s: probability (%%) of events over %d members; calendar days in %s",
            forecast_label(run_time()), unit_name(), src$n_members, input$tz)
  })

  output$tab_III <- renderDT({
    req(input$run, input$unit)
    t3 <- table_III(table_members_day(p_run(), input$unit, input$tz))
    stats_dt(t3) |>
      formatStyle("Total", fontWeight = "bold")
  })

  # --- Maps: basin-averaged values, linked to the tables ---------------------------
  map_data <- reactive({
    req(input$run)
    map_units_long(p_run(), input$tz)
  })
  n_days <- reactive(nrow(map_data()$hdr))
  period_labels <- reactive(c(map_data()$hdr$col, "Total forecast"))

  observeEvent(map_data(), {
    k <- n_days() + 1L
    updateSliderInput(session, "map_period", min = 1, max = k,
                      value = min(isolate(input$map_period) %||% 1L, k))
  })
  map_k <- reactive({
    req(input$map_period)
    min(input$map_period, n_days() + 1L)
  })
  output$map_period_label <- renderText(period_labels()[map_k()])

  # One map. what: "member" | "quantile" | "event"; param: reactive giving the
  # member number / quantile ("0".."100", "mean") / event label;
  # selected: reactive giving the unit to outline (or NULL)
  make_map <- function(id, what, param, selected = reactive(NULL)) {
    vals <- reactive({
      req(param())
      map_values(map_data(), what, param(), map_k())
    })
    sc <- reactive(map_scale(what, map_k() == n_days() + 1L))

    what_label <- reactive({
      switch(what,
             member   = sprintf("member %d", param()),
             quantile = if (param() == "mean") sprintf("mean of %d members", src$n_members)
                        else sprintf("quantile P%s over %d members", param(), src$n_members),
             event    = paste("probability", param()))
    })

    output[[paste0(id, "_title")]] <- renderText({
      req(input$run)
      sprintf("Map: %s, %s, in %s", what_label(), period_labels()[map_k()], input$tz)
    })

    output[[paste0(id, "_whole")]] <- renderUI({
      v  <- vals()
      sc <- sc()
      ids <- setNames(c(whole_basin_id("Maas"), whole_basin_id("Rijn")), c("Maas", "Rijn"))
      chips <- imap(ids, \(uid, nm) {
        x <- v$value[v$subbasin_id == uid]
        tags$span(style = "display:inline-block; margin-right:18px;",
                  tags$span(style = paste0("display:inline-block; width:14px; height:14px;",
                                           "border:1px solid #555; vertical-align:middle;",
                                           "background:", map_colour(x, sc), ";")),
                  tags$b(paste0(" Whole ", nm, ": ")), map_fmt(x, sc))
      })
      div(style = "margin:4px 0 8px 0;", chips)
    })

    # data frame of the polygons with their colours, labels and selection
    build <- function() {
      v   <- vals()
      sc  <- sc()
      sel <- selected()
      d   <- map_polys |>
        left_join(v, by = "subbasin_id") |>
        left_join(map_centres, by = "subbasin_id") |>
        mutate(col  = map_colour(value, sc),
               lab  = paste0(name, ": ", map_fmt(value, sc)),
               is_sel = subbasin_id %in% sel) |>
        arrange(is_sel)                       # selected unit drawn last, on top
      list(d = d, sc = sc)
    }

    # No background map, just the polygons. The layers are drawn into the map itself
    # (not only through the proxy below): a map in a tab that is not showing ignores
    # proxy messages, so without this it would stay empty until a table was clicked.
    output[[id]] <- renderLeaflet({
      req(input$run)
      m <- leaflet(options = leafletOptions(zoomSnap = 0.25)) |>
        fitBounds(map_bbox[["xmin"]], map_bbox[["ymin"]],
                  map_bbox[["xmax"]], map_bbox[["ymax"]])
      b <- tryCatch(isolate(build()), error = function(e) NULL)
      if (!is.null(b)) m <- add_layers(m, b$d, b$sc)
      m
    })
    outputOptions(output, id, suspendWhenHidden = FALSE)

    # Updates through the proxy. Also redrawn when the tab changes, so a map that
    # missed updates while its tab was hidden catches up when it is shown.
    observe({
      input$tabs
      b <- build()
      leafletProxy(id) |>
        clearGroup("units") |>
        clearControls() |>
        add_layers(b$d, b$sc)
    })
  }

  make_map("mapI",   "member",   member)
  make_map("mapII",  "quantile", reactive(input$map_q),     selected = reactive(input$unit))
  make_map("mapIII", "event",    reactive(input$map_event), selected = reactive(input$unit))

  # --- clicking a sub-basin on a map -----------------------------------------------
  # tables II / III: select that unit; table I: switch to that unit's basin
  pick_unit <- function(uid, set_unit) {
    b <- units$basin[units$subbasin_id == uid]
    if (length(b) != 1) return()
    if (b == input$basin) {
      if (set_unit) updateSelectInput(session, "unit", selected = uid)
    } else {
      if (set_unit) pending_unit(uid)
      updateSelectInput(session, "basin", selected = b)
    }
  }
  observeEvent(input$mapI_shape_click,   pick_unit(input$mapI_shape_click$id,   FALSE))
  observeEvent(input$mapII_shape_click,  pick_unit(input$mapII_shape_click$id,  TRUE))
  observeEvent(input$mapIII_shape_click, pick_unit(input$mapIII_shape_click$id, TRUE))

  # --- clicking a table cell ----------------------------------------------------------
  # Column 0 holds the row labels, columns 1..K the days, K + 1 the total; DT reports
  # the columns of the selected cell 0-based (rownames = FALSE).
  period_of_cell <- function(cells) {
    if (is.null(cells) || nrow(cells) == 0) return(NULL)
    col <- cells[1, 2]
    if (col >= 1 && col <= n_days() + 1L) as.integer(col) else NULL
  }
  set_period <- function(per) if (!is.null(per)) updateSliderInput(session, "map_period", value = per)

  observeEvent(input$tab_I_cells_selected, set_period(period_of_cell(input$tab_I_cells_selected)))

  observeEvent(input$tab_II_cells_selected, {
    cells <- input$tab_II_cells_selected
    set_period(period_of_cell(cells))
    r <- if (!is.null(cells) && nrow(cells) > 0) cells[1, 1] else NA
    if (!is.na(r) && r <= length(quantile_levels)) {
      updateSelectInput(session, "map_q", selected = as.character(quantile_levels[r]))
    } else if (!is.na(r) && r == length(quantile_levels) + 1L) {
      updateSelectInput(session, "map_q", selected = "mean")
    }                                        # range / ratio rows: no map
  })

  observeEvent(input$tab_III_cells_selected, {
    cells <- input$tab_III_cells_selected
    set_period(period_of_cell(cells))
    r <- if (!is.null(cells) && nrow(cells) > 0) cells[1, 1] else NA
    if (!is.na(r) && r <= length(event_labels)) {
      updateSelectInput(session, "map_event", selected = event_labels[r])
    }
  })
}

shinyApp(ui, server)

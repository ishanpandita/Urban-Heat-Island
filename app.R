library(shiny)
library(bslib)
library(leaflet)
library(plotly)
library(httr)
library(jsonlite)
library(dplyr)

source(file.path("R", "geocode.R"))
source(file.path("R", "weather.R"))
source(file.path("R", "analysis.R"))
source(file.path("R", "summary.R"))

# Styles the dashboard with a teal climate palette and responsive search controls.
dashboard_theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "minty",
  primary = "#087F73",
  secondary = "#F4A261",
  success = "#278A64",
  info = "#3196A8",
  warning = "#E69B28",
  danger = "#D45B65",
  body_bg = "#F3F7F6",
  body_color = "#233746"
)

ui <- bslib::page_navbar(
  title = "Urban Heat Island ",
  theme = dashboard_theme,
  fillable = FALSE,
  navbar_options = bslib::navbar_options(bg = "#087F73", theme = "dark"),
  header = shiny::tags$head(
    shiny::tags$style(shiny::HTML("
      body { background: #f3f7f6; }
      .navbar { box-shadow: 0 3px 14px rgba(20, 54, 68, .14); }
      .dashboard-hero {
        padding: 1.6rem 1.8rem; border-radius: 1rem; color: #fff;
        background: linear-gradient(115deg, #087f73 0%, #159c91 58%, #43b7a3 100%);
        box-shadow: 0 10px 24px rgba(8, 127, 115, .18);
      }
      .dashboard-hero h1 { margin: .25rem 0 .45rem; font-size: clamp(1.45rem, 3vw, 2rem); font-weight: 750; }
      .dashboard-hero p { margin: 0; color: rgba(255,255,255,.9); }
      .hero-eyebrow { font-size: .75rem; letter-spacing: .12em; font-weight: 700; text-transform: uppercase; }
      .search-card { margin-top: 1rem; border: 0; box-shadow: 0 6px 20px rgba(20,54,68,.10); }
      .search-action { padding-top: 1.85rem; }
      .search-action .btn { min-height: 2.8rem; width: 100%; font-weight: 700; }
      .search-hint { color: #637985; font-size: .85rem; margin: .45rem 0 0; }
      .status-wrap { margin: 1rem 0; }
      .status-wrap .alert { border: 0; border-radius: .75rem; box-shadow: 0 3px 10px rgba(20,54,68,.06); }
      .metric-box { min-height: 8rem; }
      .card { border: 1px solid rgba(31, 74, 88, .08); box-shadow: 0 5px 16px rgba(20,54,68,.07); }
      .card-header { font-weight: 700; }
      .map-instruction { color: #637985; font-size: .85rem; font-weight: 400; }
      .summary-card .card-body { line-height: 1.65; }
      .app-footnote { border-left: 4px solid #43b7a3; padding-left: .8rem; }
      @media (max-width: 700px) {
        .dashboard-hero { padding: 1.25rem; }
        .search-action { padding-top: 0; }
        .metric-box { min-height: 7rem; }
      }
    "))
  ),
  bslib::nav_panel(
    "Overview",
    shiny::div(
      class = "dashboard-hero mb-4",
      shiny::tags$div(class = "hero-eyebrow", "Urban heat "),
      shiny::tags$h1("Explore neighborhood heat"),
      shiny::tags$p("Search a place or click anywhere on the map to check local conditions.")
    ),
    bslib::card(
      class = "search-card",
      fill = FALSE,
      bslib::card_body(
        fill = FALSE,
        fillable = FALSE,
        bslib::layout_columns(
          col_widths = c(9, 3),
          fill = FALSE,
          fillable = FALSE,
          shiny::textInput(
            "area",
            "Search an Indian area",
            value = "Sector 62, Noida",
            placeholder = "e.g. Sector 62, Noida"
          ),
          shiny::div(
            class = "search-action",
            shiny::actionButton(
              "search_button",
              "Search area",
              class = "btn-primary",
              icon = shiny::icon("magnifying-glass")
            )
          )
        ),
        shiny::p(
          class = "search-hint",
          "Map selection uses the clicked coordinates directly; no reverse-geocoding key is needed."
        )
      )
    ),
    shiny::div(class = "status-wrap", shiny::uiOutput("status_message")),
    shiny::uiOutput("kpis"),
    bslib::layout_columns(
      col_widths = c(7, 5),
      fill = FALSE,
      fillable = FALSE,
      bslib::card(
        fill = FALSE,
        bslib::card_header(
          "NCR heat context ",
          shiny::tags$span(class = "map-instruction", "• click the map to select a point")
        ),
        bslib::card_body(
          fill = FALSE,
          fillable = FALSE,
          leaflet::leafletOutput("map", height = "480px")
        )
      ),
      bslib::card(
        class = "summary-card",
        fill = FALSE,
        bslib::card_header("Heat and mitigation summary"),
        bslib::card_body(
          fill = FALSE,
          fillable = FALSE,
          shiny::uiOutput("summary")
        )
      )
    ),
    shiny::tags$p(
      class = "text-muted small mt-4 app-footnote",
      "Live data comes from weather models with a grid of several km, so nearby sectors get similar values. Land-cover (OSM) and Landsat surface temperature are planned future work."
    )
  ),
  bslib::nav_panel(
    "Charts",
    bslib::layout_columns(
      fill = FALSE,
      fillable = FALSE,
      bslib::card(
        fill = FALSE,
        bslib::card_header("Past and next 24 hours"),
        bslib::card_body(fill = FALSE, fillable = FALSE, plotly::plotlyOutput("hourly_chart", height = "340px"))
      ),
      bslib::card(
        fill = FALSE,
        bslib::card_header("30-day temperature"),
        bslib::card_body(fill = FALSE, fillable = FALSE, plotly::plotlyOutput("history_chart", height = "340px"))
      )
    ),
    bslib::card(
      fill = FALSE,
      bslib::card_header("Searched area"),
      bslib::card_body(fill = FALSE, fillable = FALSE, plotly::plotlyOutput("ranking_chart", height = "420px"))
    )
  ),
  bslib::nav_panel(
    "Stats",
    bslib::card(
      fill = FALSE,
      bslib::card_header("ANOVA: 30-day mean temperature by area type"),
      shiny::uiOutput("anova_line"),
      shiny::tableOutput("anova_table")
    ),
    bslib::card(
      fill = FALSE,
      bslib::card_header("Linear model: temperature ~ wind + humidity + elevation"),
      shiny::uiOutput("lm_line"),
      shiny::tableOutput("lm_table")
    ),
    bslib::card(
      fill = FALSE,
      bslib::card_header("Correlation matrix (pairwise correlations)"),
      shiny::uiOutput("correlation_line"),
      shiny::tableOutput("correlation_table")
    )
  ),
  footer = shiny::tags$div(
    class = "text-center text-muted small py-3",
    "Urban Heat Island dashboard | Developed By ISHAN PANDITA"
  ),
  id = "main_nav"
)

# Wires user searches to live weather, historical comparisons, visualizations, and fallbacks.
server <- function(input, output, session) {
  result <- shiny::reactiveVal(NULL)
  loading <- shiny::reactiveVal(FALSE)
  search_request <- shiny::reactiveVal(NULL)
  map_selection <- shiny::reactiveVal(NULL)

  # Converts a typed place name or map click into a common search request.
  shiny::observeEvent(input$search_button, {
    shiny::req(nzchar(trimws(input$area)))
    selected <- map_selection()
    coordinates <- if (!is.null(selected) && identical(trimws(input$area), selected$label)) {
      list(lat = selected$lat, lon = selected$lon)
    } else {
      NULL
    }
    search_request(list(name = trimws(input$area), coordinates = coordinates))
  }, ignoreInit = TRUE)

  # Selects the clicked map coordinates and immediately requests their weather.
  shiny::observeEvent(input$map_click, {
    click <- input$map_click
    shiny::req(click$lat, click$lng)
    label <- sprintf("Map pin %.4f, %.4f", click$lat, click$lng)
    map_selection(list(label = label, lat = click$lat, lon = click$lng))
    shiny::updateTextInput(session, "area", value = label)
    search_request(list(
      name = label,
      coordinates = list(lat = click$lat, lon = click$lng)
    ))
  }, ignoreInit = TRUE)

  # Executes a search and reports API failures while substituting the bundled sample data.
  shiny::observeEvent(search_request(), {
    request <- search_request()
    shiny::req(request)
    loading(TRUE)
    on.exit(loading(FALSE), add = TRUE)

    shiny::withProgress(message = "Fetching location and weather data", value = 0, {
      requested_name <- request$name
      coordinates <- request$coordinates
      sample <- read.csv("data/cached_sample.csv", stringsAsFactors = FALSE)
      geo <- if (is.null(coordinates)) geocode_area(requested_name) else list(error = NULL)
      geo_failed <- !is.null(geo$error)
      live <- NULL
      hourly <- NULL
      messages <- character()

      if (geo_failed) {
        messages <- c(messages, geo$error)
        sample_index <- 1
        query_tokens <- unlist(strsplit(
          tolower(gsub("[^[:alnum:]]+", " ", requested_name)),
          "\\s+"
        ))
        token_scores <- rep(0, NROW(sample))
        for (token in query_tokens) {
          if (nchar(token) >= 3) {
            token_scores <- token_scores +
              as.integer(grepl(token, tolower(sample$name), fixed = TRUE))
          }
        }
        if (max(token_scores) > 0) {
          sample_index <- which.max(token_scores)
        }
        selected_sample <- sample[sample_index, , drop = FALSE]
        display_name <- requested_name
        latitude <- selected_sample$lat[[1]]
        longitude <- selected_sample$lon[[1]]
        current <- list(
          temperature = selected_sample$temperature[[1]],
          apparent_temperature = selected_sample$apparent_temperature[[1]],
          humidity = selected_sample$humidity[[1]],
          wind = selected_sample$wind[[1]]
        )
        history <- list(
          daily = NULL,
          mean_temperature = selected_sample$mean_temperature[[1]],
          mean_wind = selected_sample$wind[[1]],
          mean_humidity = selected_sample$humidity[[1]],
          elevation = selected_sample$elevation[[1]]
        )
        reference <- sample
      } else {
        if (is.null(coordinates)) {
          display_name <- geo$display_name
          latitude <- geo$lat
          longitude <- geo$lon
        } else {
          display_name <- paste0(
            "Map-selected point (", round(coordinates$lat, 4), ", ",
            round(coordinates$lon, 4), ")"
          )
          latitude <- coordinates$lat
          longitude <- coordinates$lon
        }
        shiny::incProgress(0.15, detail = "Fetching current conditions")
        live <- get_live_weather(latitude, longitude)
        if (!is.null(live$error)) {
          messages <- c(messages, live$error)
        }

        sample_index <- which.min(
          (sample$lat - latitude)^2 + (sample$lon - longitude)^2
        )
        selected_sample <- sample[sample_index, , drop = FALSE]
        if (is.null(live$error)) {
          current <- as.list(live$current[1, , drop = FALSE])
          hourly <- live$hourly
        } else {
          current <- list(
            temperature = selected_sample$temperature[[1]],
            apparent_temperature = selected_sample$apparent_temperature[[1]],
            humidity = selected_sample$humidity[[1]],
            wind = selected_sample$wind[[1]]
          )
          hourly <- NULL
        }

        shiny::incProgress(0.15, detail = "Fetching 30-day history")
        history <- get_history(latitude, longitude)
        if (!is.null(history$error)) {
          messages <- c(messages, history$error)
          history$mean_temperature <- selected_sample$mean_temperature[[1]]
          history$mean_wind <- selected_sample$wind[[1]]
          history$mean_humidity <- selected_sample$humidity[[1]]
          history$elevation <- selected_sample$elevation[[1]]
          history$daily <- NULL
        }

        shiny::incProgress(0.1, detail = "Loading comparison locations")
        ncr_result <- tryCatch(
          load_ncr_history(),
          # Converts a cache-loading failure into an empty result so sample data can be used.
          error = function(error) list(data = data.frame(), errors = conditionMessage(error))
        )
        reference <- ncr_result$data
        if (NROW(reference) == 0) {
          messages <- c(messages, "NCR history is unavailable; using the bundled illustrative sample.")
          reference <- sample
        }
        if (length(ncr_result$errors) > 0) {
          messages <- c(messages, "Some NCR archive records could not be refreshed; supplementing available records with the illustrative sample.")
          missing_sample <- sample[!sample$name %in% reference$name, , drop = FALSE]
          if (NROW(missing_sample) > 0) {
            reference <- dplyr::bind_rows(reference, missing_sample)
          }
        }
      }

      if (is.null(history$daily)) {
        messages <- c(messages, "Showing illustrative cached sample values where live or historical data are unavailable.")
      }

      tier_result <- risk_tier(history$mean_temperature, reference$mean_temperature)
      ranking_result <- rank_locations(
        requested_name,
        history$mean_temperature,
        reference
      )
      analysis_data <- reference
      if (NROW(history) > 0) {
        searched_row <- data.frame(
          name = paste("Searched area:", requested_name),
          lat = latitude,
          lon = longitude,
          type = "Searched area",
          mean_temperature = history$mean_temperature,
          wind = history$mean_wind,
          humidity = history$mean_humidity,
          elevation = history$elevation,
          stringsAsFactors = FALSE
        )
        analysis_data <- dplyr::bind_rows(analysis_data, searched_row)
      }
      anova_result <- run_area_anova(analysis_data)
      lm_result <- run_temperature_lm(analysis_data)
      correlation_result <- run_correlation(analysis_data)
      summary <- generate_summary(list(
        risk_tier = tier_result$data$tier[[1]],
        temperature = current$temperature,
        apparent_temperature = current$apparent_temperature,
        humidity = current$humidity,
        wind = current$wind
      ))
      result(list(
        name = requested_name,
        display_name = display_name,
        lat = latitude,
        lon = longitude,
        current = current,
        hourly = hourly,
        history = history,
        reference = reference,
        analysis_data = analysis_data,
        risk = tier_result,
        ranking = ranking_result,
        anova = anova_result,
        lm = lm_result,
        correlation = correlation_result,
        summary = summary,
        messages = unique(messages),
        live_available = !is.null(live) && is.null(live$error),
        historical_available = !is.null(history$daily),
        sample_note = if (geo_failed) "Using cached illustrative sample." else NULL
      ))
      shiny::incProgress(0.6, detail = "Preparing dashboard")
    })
  }, ignoreInit = TRUE)

  # Shows current progress or the latest friendly data-source notices.
  output$status_message <- shiny::renderUI({
    if (loading()) {
      return(shiny::div(
        class = "alert alert-info",
        shiny::span(class = "spinner-border spinner-border-sm", role = "status"),
        " Fetching data; this can take a short while on the first NCR comparison."
      ))
    }
    data <- result()
    if (is.null(data)) {
      return(shiny::div(
        class = "alert alert-secondary",
        "Search an area to load live conditions and its 30-day comparison."
      ))
    }
    if (length(data$messages) > 0) {
      return(shiny::div(
        class = "alert alert-warning",
        shiny::tags$strong("Data notice: "),
        paste(data$messages, collapse = " ")
      ))
    }
    shiny::div(
      class = "alert alert-success",
      paste("Showing live weather for", data$display_name)
    )
  })

  # Renders the six headline metrics for the selected location.
  output$kpis <- shiny::renderUI({
    data <- result()
    if (is.null(data)) {
      return(NULL)
    }
    difference <- data$history$mean_temperature - mean(
      data$reference$mean_temperature,
      na.rm = TRUE
    )
    if (!is.finite(difference)) {
      difference <- NA_real_
    }
    values <- list(
      Temperature = paste0(round(data$current$temperature, 1), " °C"),
      `Feels like` = paste0(round(data$current$apparent_temperature, 1), " °C"),
      Humidity = paste0(round(data$current$humidity), "%"),
      Wind = paste0(round(data$current$wind, 1), " km/h"),
      `Risk tier` = paste0(
        data$risk$data$tier[[1]], " (", round(data$risk$data$percentile[[1]]), "th %ile)"
      ),
      `Vs NCR avg` = paste0(ifelse(difference > 0, "+", ""), round(difference, 1), " °C")
    )
    themes <- c(
      Temperature = "danger",
      `Feels like` = "warning",
      Humidity = "info",
      Wind = "success",
      `Risk tier` = "primary",
      `Vs NCR avg` = "secondary"
    )
    cards <- list()
    for (label in names(values)) {
      cards[[length(cards) + 1]] <- shiny::div(
        class = "metric-box",
        bslib::value_box(
          title = label,
          value = values[[label]],
          showcase = NULL,
          theme = themes[[label]]
        )
      )
    }
    do.call(
      bslib::layout_columns,
      c(list(col_widths = rep(2, 6), fill = FALSE, fillable = FALSE), cards)
    )
  })

  # Draws the searched point and the NCR reference locations on an interactive map.
  output$map <- leaflet::renderLeaflet({
    data <- result()
    points <- read.csv("data/ncr_points.csv", stringsAsFactors = FALSE)
    map <- leaflet::leaflet() |>
      leaflet::addTiles(
        urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap contributors</a>"
      ) |>
      leaflet::addCircleMarkers(
        data = points,
        lng = ~lon,
        lat = ~lat,
        radius = 5,
        color = "#1488A8",
        fillColor = "#32B6C7",
        fillOpacity = 0.75,
        label = ~paste(name, "(", type, ")")
      ) |>
      leaflet::addLegend(
        position = "bottomright",
        colors = c("#32B6C7", "#D45B65"),
        labels = c("NCR reference point", "Selected location"),
        opacity = 1,
        title = "Map markers"
      )
    if (is.null(data)) {
      map <- leaflet::setView(map, lng = 77.2, lat = 28.6, zoom = 9)
    } else {
      map <- leaflet::addCircleMarkers(
        map,
        lng = data$lon,
        lat = data$lat,
        radius = 9,
        color = "#d1495b",
        fillColor = "#d1495b",
        fillOpacity = 1,
        label = paste("Searched area:", data$name)
      )
      map <- leaflet::setView(map, lng = data$lon, lat = data$lat, zoom = 11)
    }
    map
  })

  # Plots the requested 48-hour temperature series or labels the fallback sample clearly.
  output$hourly_chart <- plotly::renderPlotly({
    data <- result()
    shiny::req(data)
    if (is.null(data$hourly) || NROW(data$hourly) == 0) {
      sample <- read.csv("data/cached_sample.csv", stringsAsFactors = FALSE)
      plotly::plot_ly(
        sample,
        x = ~name,
        y = ~temperature,
        type = "bar",
        text = ~sample_note,
        hoverinfo = "x+y+text"
      ) |>
        plotly::layout(
          title = "Cached sample temperatures (hourly series unavailable)",
          xaxis = list(title = "Sample NCR location", tickangle = -35),
          yaxis = list(title = "Temperature (°C)")
        )
    } else {
      plotly::plot_ly(
        data$hourly,
        x = ~time,
        y = ~temperature,
        type = "scatter",
        mode = "lines",
        line = list(color = "#d1495b"),
        hovertemplate = "%{x|%b %d, %H:%M}<br>%{y:.1f} °C<extra></extra>"
      ) |>
        plotly::layout(
          title = "Open-Meteo hourly air temperature",
          xaxis = list(title = "Local time"),
          yaxis = list(title = "Temperature (°C)")
        )
    }
  })

  # Plots actual daily history when available, otherwise shows labeled cached 30-day means.
  output$history_chart <- plotly::renderPlotly({
    data <- result()
    shiny::req(data)
    if (is.null(data$history$daily)) {
      plotly::plot_ly(
        data$reference,
        x = ~name,
        y = ~mean_temperature,
        type = "bar",
        color = ~type,
        hovertemplate = "%{x}<br>%{y:.1f} °C<extra></extra>"
      ) |>
        plotly::layout(
          title = "Illustrative cached sample 30-day means (history unavailable)",
          xaxis = list(title = "Sample NCR location", tickangle = -35),
          yaxis = list(title = "30-day mean temperature (°C)")
        )
    } else {
      plotly::plot_ly(
        data$history$daily,
        x = ~date,
        y = ~temperature,
        type = "scatter",
        mode = "lines+markers",
        line = list(color = "#3678a8"),
        hovertemplate = "%{x|%b %d}<br>%{y:.1f} °C<extra></extra>"
      ) |>
        plotly::layout(
          title = "Open-Meteo archive daily mean air temperature",
          xaxis = list(title = "Date"),
          yaxis = list(title = "Temperature (°C)")
        )
    }
  })

  # Plots the searched location and NCR locations in descending temperature order.
  output$ranking_chart <- plotly::renderPlotly({
    data <- result()
    shiny::req(data)
    plotly::plot_ly(
      data$ranking$data,
      x = ~mean_temperature,
      y = ~reorder(name, mean_temperature),
      type = "bar",
      orientation = "h",
      color = ~type,
      hovertemplate = "%{y}<br>%{x:.1f} °C<extra></extra>"
    ) |>
      plotly::layout(
        title = data$ranking$interpretation,
        xaxis = list(title = "30-day mean temperature (°C)"),
        yaxis = list(title = "")
      )
  })

  # Renders the rule-based summary and an explicit future-work badge when applicable.
  output$summary <- shiny::renderUI({
    data <- result()
    shiny::req(data)
    content <- lapply(strsplit(data$summary$text, "\n", fixed = TRUE)[[1]], shiny::tags$p)
    if (!is.null(data$summary$ai_mode_badge)) {
      content <- c(
        list(shiny::tags$span(
          data$summary$ai_mode_badge,
          class = "badge bg-secondary mb-3"
        )),
        content
      )
    }
    if (!is.null(data$summary$ai_mode_badge) || !data$summary$used_llm) {
      content <- c(
        content,
        list(shiny::tags$p(class = "text-muted small", "Rule-based project summary; no AI-generated advice is provided."))
      )
    }
    do.call(shiny::tagList, content)
  })

  # Displays the ANOVA table and its plain-English interpretation.
  output$anova_line <- shiny::renderUI({
    data <- result()
    shiny::req(data)
    shiny::tags$p(data$anova$interpretation)
  })
  output$anova_table <- shiny::renderTable({
    data <- result()
    shiny::req(data)
    data$anova$data
  }, rownames = FALSE)

  # Displays the linear-model coefficients and its plain-English interpretation.
  output$lm_line <- shiny::renderUI({
    data <- result()
    shiny::req(data)
    shiny::tags$p(data$lm$interpretation)
  })
  output$lm_table <- shiny::renderTable({
    data <- result()
    shiny::req(data)
    data$lm$data
  }, rownames = FALSE)

  # Displays the pairwise correlation table and its plain-English interpretation.
  output$correlation_line <- shiny::renderUI({
    data <- result()
    shiny::req(data)
    shiny::tags$p(data$correlation$interpretation)
  })
  output$correlation_table <- shiny::renderTable({
    data <- result()
    shiny::req(data)
    data$correlation$data
  }, rownames = FALSE)
}

shiny::shinyApp(ui = ui, server = server)

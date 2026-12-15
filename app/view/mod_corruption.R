# app/view/corruption.R
# Corruption & Governance Analysis Module

box::use(
  shiny[moduleServer, NS, reactive, req, tags, div, icon, h2, h3, h4, p, strong,
        fluidRow, column, selectInput, renderUI, uiOutput, observeEvent,
        renderText, textOutput],
  bslib[card, card_header, card_body, value_box],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, add_trace, config],
  leaflet[leafletOutput, renderLeaflet],
  dplyr[filter, arrange, desc, mutate, group_by, summarise, across, select, pull],
  stats[setNames, reorder, lm, predict, coef],
  utils[head],
  app/logic/shared_filters[apply_common_filters],
  app/logic/custom_regions[filter_by_region],
  app/logic/country_data[country_values, with_coordinates],
  app/logic/view_figures[domain_figures, shown],
  app/logic/wbes_map[create_wbes_map, get_country_coordinates],
  app/logic/chart_utils[chart_download_button, create_chart_caption, map_with_caption],
  app/logic/survey_charts[gifts_chart, empty_chart]
)

# Helper function to create chart container with download button and caption
chart_with_download <- function(ns, output_id, height = "400px", title = NULL,
                                description = NULL) {
  div(
    class = "position-relative",
    if (!is.null(title)) h4(title, class = "text-primary-teal mb-2"),
    div(
      class = "position-absolute",
      style = "top: 5px; right: 10px; z-index: 100;",
      chart_download_button(ns(output_id))
    ),
    plotlyOutput(ns(output_id), height = height),
    create_chart_caption(output_id, description)
  )
}

#' @export
ui <- function(id) {
  ns <- NS(id)

  div(
    class = "container-fluid py-4",

    fluidRow(column(12, h2(icon("balance-scale"), " Corruption & Governance", class = "text-primary mb-4"))),

    # KPIs
    fluidRow(
      class = "mb-4",
      column(3, uiOutput(ns("kpi_corruption"))),
      column(3, uiOutput(ns("kpi_bribery"))),
      column(3, uiOutput(ns("kpi_affected_firms"))),
      column(3, uiOutput(ns("kpi_depth")))
    ),

    # Tab-specific filters (Region and Firm Size are in sidebar)
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_body(class = "py-2",
            fluidRow(
              column(4, selectInput(ns("indicator"), "Indicator",
                choices = c("Corruption as Obstacle" = "IC.FRM.CORR.ZS",
                           "Bribery Incidence" = "IC.FRM.BRIB.ZS",
                           "Bribery Depth" = "bribery_depth_pct"))),
              column(4, selectInput(ns("sort"), "Sort By",
                choices = c("Highest First" = "desc", "Lowest First" = "asc")))
            )
          )
        )
      )
    ),

    # Geographic Distribution Map
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_header(icon("map-marked-alt"), " Geographic Distribution of Corruption"),
          card_body(
            fluidRow(
              column(4,
                selectInput(
                  ns("map_indicator"),
                  "Map Indicator",
                  choices = c(
                    "Corruption as Obstacle (%)" = "corruption_obstacle_pct",
                    "Bribery Incidence (%)" = "bribery_incidence_pct"
                  )
                )
              )
            ),
            map_with_caption(
              ns, "corruption_map", height = "400px", title = "Corruption Indicators by Country",
              description = paste(
                "Each circle is a country in view, sized and colored by the indicator chosen above:",
                "bigger, darker circles mean a higher share of firms. Tap or click a circle to see",
                "its figure."
              )
            )
          )
        )
      )
    ),

    # Main Charts
    fluidRow(
      class = "mb-4",
      column(8,
        card(
          card_header(icon("chart-bar"), " Corruption by Country"),
          card_body(
            chart_with_download(
              ns, "bar_chart", height = "450px", title = "Corruption by Country",
              description = paste(
                "Each bar is a country's value for the indicator picked above, corruption as a",
                "major obstacle or bribery incidence (% of firms). Only 20 countries show, the",
                "highest or lowest per Sort By, colored from green (low) to red (high)."
              )
            )
          )
        )
      ),
      column(4,
        card(
          card_header(icon("globe-africa"), " Regional Comparison"),
          card_body(
            chart_with_download(
              ns, "regional_chart", height = "450px", title = "Regional Comparison",
              description = paste(
                "Each bar is a region's Governance Severity Index: the average of its countries'",
                "corruption obstacle and bribery incidence shares (%). Longer bars mean firms",
                "there face more corruption pressure."
              )
            )
          )
        )
      )
    ),

    # Analysis Charts
    fluidRow(
      class = "mb-4",
      column(6,
        card(
          card_header(icon("project-diagram"), " Corruption vs. Capacity Utilization"),
          card_body(
            chart_with_download(
              ns, "scatter_growth", height = "350px",
              title = "Corruption vs. Capacity Utilization",
              description = paste(
                "Each dot is a country in view: corruption as a major obstacle (% of firms)",
                "across, capacity utilization (%) up, redder for more corruption. A dashed trend",
                "line falling to the right means more corruption goes with less capacity used."
              )
            )
          )
        )
      ),
      column(6,
        card(
          card_header(icon("chart-line"), " Corruption vs. Access to Finance"),
          card_body(
            chart_with_download(
              ns, "scatter_investment", height = "350px",
              title = "Corruption vs. Access to Finance",
              description = paste(
                "Dots are countries colored by region, with corruption as an obstacle (% of firms)",
                "across and access to finance as an obstacle (% of firms) up. A dashed trend line",
                "rising to the right means the two tend to move together."
              )
            )
          )
        )
      )
    ),

    # Firm Size Analysis
    fluidRow(
      class = "mb-4",
      column(6,
        card(
          card_header(icon("layer-group"), " Corruption by Firm Size"),
          card_body(
            chart_with_download(
              ns, "firm_size_box", height = "350px", title = "Corruption by Firm Size",
              description = paste(
                "Each box is one firm size: for every country in view, the share of its firms of",
                "that size naming corruption a major obstacle (%). The box holds the middle half",
                "of countries; the line inside is the median."
              )
            )
          )
        )
      ),
      column(6,
        card(
          card_header(icon("chart-area"), " Bribery Depth vs. Breadth"),
          card_body(
            chart_with_download(
              ns, "bribery_scatter", height = "350px", title = "Bribery Depth vs. Breadth",
              description = paste(
                "Each dot is a country in view: breadth across, the % of firms asked for a bribe at",
                "least once in six dealings with officials, and depth up, the % of those dealings",
                "in which a bribe was asked for. The dashed line is the trend across countries."
              )
            )
          )
        )
      )
    ),

    # Gifts expected, by type of transaction (corr1, corr4, corr6, corr10)
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_header(icon("hand-holding-usd"), " Gifts Expected, by Transaction"),
          card_body(
            chart_with_download(
              ns, "gifts_by_transaction", height = "320px", title = "Gifts Expected, by Transaction",
              description = paste(
                "Share of firms expecting to give a gift or informal payment, averaged over the",
                "countries in view: in meetings with tax officials, for an operating licence or an",
                "electrical connection (each among the firms that had that dealing), and to get",
                "things done in general (all firms)."
              )
            )
          )
        )
      )
    ),

    # Insights
    fluidRow(
      column(12,
        card(
          card_header(icon("lightbulb"), " Key Insights"),
          card_body(
            uiOutput(ns("insights"))
          )
        )
      )
    )
  )
}

#' @export
server <- function(id, wbes_data, global_filters = NULL) {
  moduleServer(id, function(input, output, session) {

    # Filtered data with global filters
    filtered <- reactive({
      req(wbes_data())

      # Get filters - always access global_filters() to establish reactive dependency
      filters <- if (!is.null(global_filters)) global_filters() else NULL

      # Country values for these filters, from the firms they keep (survey-weighted,
      # latest survey unless the Year filter says otherwise): app/logic/country_data.R.
      with_coordinates(country_values(wbes_data(), filters), wbes_data())
    })

    # Country values per firm size: each country's own small, medium and large
    # firms (survey-weighted), one row per country and size. The firm-size boxes
    # are built from these.
    by_size <- reactive({
      req(wbes_data())
      filters <- if (!is.null(global_filters)) global_filters() else NULL
      country_values(wbes_data(), filters, group = "firm_size")
    })

    # Get indicator label for chart titles
    indicator_label <- reactive({
      switch(input$indicator,
        "IC.FRM.CORR.ZS" = "Corruption as Obstacle (%)",
        "IC.FRM.BRIB.ZS" = "Bribery Incidence (%)",
        "bribery_depth_pct" = "Bribery Depth (% of dealings)",
        "Corruption"
      )
    })

    # KPIs
    output$kpi_corruption <- renderUI({
      req(filtered())
      val <- round(mean(filtered()$IC.FRM.CORR.ZS, na.rm = TRUE), 1)
      div(class = "card bg-danger text-white h-100",
        div(class = "card-body text-center",
          h2(paste0(val, "%")),
          p("Corruption as Major Obstacle")))
    })

    output$kpi_bribery <- renderUI({
      req(filtered())
      val <- domain_figures(filtered())$bribery
      div(class = "card bg-warning text-dark h-100",
        div(class = "card-body text-center",
          h2(shown(val, "%")),
          p("Bribery Incidence Rate")))
    })

    output$kpi_affected_firms <- renderUI({
      req(filtered())
      d <- filtered()
      affected <- sum(d$IC.FRM.CORR.ZS > 20, na.rm = TRUE)
      total <- sum(!is.na(d$IC.FRM.CORR.ZS))
      pct <- round(affected / total * 100, 1)
      div(class = "card bg-info text-white h-100",
        div(class = "card-body text-center",
          h2(paste0(pct, "%")),
          p("Countries with High Corruption")))
    })

    # Bribery depth (graft2): the share of public transactions where a gift or
    # informal payment was requested. (This box once showed a made-up "severity
    # index", the average of two other figures.)
    output$kpi_depth <- renderUI({
      req(filtered())
      v <- filtered()$bribery_depth_pct
      val <- if (is.null(v) || all(is.na(v))) "n.a." else paste0(round(mean(v, na.rm = TRUE), 1), "%")
      div(class = "card bg-secondary text-white h-100",
        div(class = "card-body text-center",
          h2(val),
          p("Bribery Depth (% of dealings)")))
    })

    # Gifts expected, by transaction
    output$gifts_by_transaction <- renderPlotly({
      req(filtered())
      gifts_chart(filtered())
    })

    # Interactive Map
    output$corruption_map <- renderLeaflet({
      req(filtered(), wbes_data())
      d <- filtered()
      coords <- get_country_coordinates(wbes_data())

      # Get selected map indicator (use dedicated map_indicator input)
      indicator <- if (!is.null(input$map_indicator)) input$map_indicator else "corruption_obstacle_pct"

      # Determine color palette based on indicator
      palette_info <- switch(indicator,
        "corruption_obstacle_pct" = list(palette = "Reds", label = "Corruption as Obstacle (%)"),
        "bribery_incidence_pct" = list(palette = "Oranges", label = "Bribery Incidence (%)"),
        list(palette = "Reds", label = indicator)
      )

      create_wbes_map(
        data = d,
        coordinates = coords,
        indicator_col = indicator,
        indicator_label = palette_info$label,
        color_palette = palette_info$palette
      )
    })

    # Bar chart
    output$bar_chart <- renderPlotly({
      req(filtered())
      d <- filtered()
      indicator <- input$indicator

      if (is.null(d) || !indicator %in% names(d)) return(NULL)

      # Get indicator label for axis title
      ind_label <- switch(indicator,
        "IC.FRM.CORR.ZS" = "Corruption as Obstacle (%)",
        "IC.FRM.BRIB.ZS" = "Bribery Incidence (%)",
        "bribery_depth_pct" = "Bribery Depth (% of dealings)",
        indicator
      )

      # Sort data
      if (input$sort == "desc") {
        d <- arrange(d, desc(.data[[indicator]]))
      } else {
        d <- arrange(d, .data[[indicator]])
      }

      d <- head(d, 20)
      # Re-arrange in opposite order for correct horizontal bar display
      if (input$sort == "desc") {
        d <- arrange(d, .data[[indicator]])
      } else {
        d <- arrange(d, desc(.data[[indicator]]))
      }
      d$country <- factor(d$country, levels = unique(d$country))

      plot_ly(d, y = ~country, x = ~get(indicator), type = "bar",
              orientation = "h",
              marker = list(color = ~get(indicator),
                           colorscale = list(c(0, "#2E7D32"), c(0.5, "#F4A460"), c(1, "#dc3545"))),
              text = ~paste0(country, ": ", round(get(indicator), 1), "%"),
              hoverinfo = "text") |>
        layout(
          title = list(text = ind_label, font = list(size = 14), x = 0.5, y = 0.98),
          xaxis = list(title = ind_label, titlefont = list(size = 12)),
          yaxis = list(title = "", titlefont = list(size = 10)),
          margin = list(l = 120, r = 20, t = 40, b = 40),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Regional chart - aggregate from filtered data to respect sector filter
    output$regional_chart <- renderPlotly({
      req(filtered())
      d <- filtered()

      if (is.null(d) || nrow(d) == 0 || !"region" %in% names(d)) {
        return(plot_ly() |> layout(annotations = list(list(text = "No regional data available", showarrow = FALSE))))
      }

      # Use friendly column names with fallbacks
      corr_col <- if ("corruption_obstacle_pct" %in% names(d)) "corruption_obstacle_pct" else "IC.FRM.CORR.ZS"
      brib_col <- if ("bribery_incidence_pct" %in% names(d)) "bribery_incidence_pct" else "IC.FRM.BRIB.ZS"

      # Check if at least one column exists
      has_corr <- corr_col %in% names(d)
      has_brib <- brib_col %in% names(d)

      if (!has_corr && !has_brib) {
        return(plot_ly() |> layout(annotations = list(list(text = "Corruption data columns not found", showarrow = FALSE))))
      }

      # Aggregate by region from filtered data
      regional <- d |>
        filter(!is.na(region)) |>
        group_by(region) |>
        summarise(
          corruption = if (has_corr) mean(get(corr_col), na.rm = TRUE) else NA_real_,
          bribery = if (has_brib) mean(get(brib_col), na.rm = TRUE) else NA_real_,
          .groups = "drop"
        )

      # Calculate corruption index from available columns
      if (has_corr && has_brib) {
        regional$corruption_index <- (regional$corruption + regional$bribery) / 2
      } else if (has_corr) {
        regional$corruption_index <- regional$corruption
      } else {
        regional$corruption_index <- regional$bribery
      }

      regional <- regional |>
        filter(!is.na(region), !is.na(corruption_index)) |>
        arrange(desc(corruption_index))

      if (nrow(regional) == 0) {
        return(plot_ly() |> layout(annotations = list(list(text = "No valid regional data", showarrow = FALSE))))
      }

      plot_ly(regional, x = ~corruption_index, y = ~reorder(region, corruption_index),
              type = "bar", orientation = "h",
              marker = list(color = "#dc3545"),
              text = ~paste0(region, ": ", round(corruption_index, 1), "%"),
              hoverinfo = "text") |>
        layout(
          xaxis = list(title = "Governance Severity Index"),
          yaxis = list(title = ""),
          margin = list(l = 150),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Scatter - Corruption vs Growth
    output$scatter_growth <- renderPlotly({
      req(filtered())
      d <- filtered() |> filter(!is.na(IC.FRM.CORR.ZS), !is.na(IC.FRM.CAPU.ZS))

      if (nrow(d) == 0) {
        return(plot_ly() |> layout(annotations = list(list(text = "No data available", showarrow = FALSE))))
      }

      p <- plot_ly(d, x = ~IC.FRM.CORR.ZS, y = ~IC.FRM.CAPU.ZS,
              type = "scatter", mode = "markers",
              name = "Countries",
              text = ~paste0(country, "<br>Corruption: ", round(IC.FRM.CORR.ZS, 1),
                           "%<br>Capacity: ", round(IC.FRM.CAPU.ZS, 1), "%"),
              hoverinfo = "text",
              marker = list(size = 10,
                           color = ~IC.FRM.CORR.ZS,
                           colorscale = list(c(0, "#2E7D32"), c(1, "#dc3545")),
                           opacity = 0.7,
                           line = list(color = "white", width = 1)))

      # Add trend line if enough data points
      if (nrow(d) >= 3) {
        model <- tryCatch(lm(IC.FRM.CAPU.ZS ~ IC.FRM.CORR.ZS, data = d), error = function(e) NULL)
        if (!is.null(model)) {
          x_seq <- seq(min(d$IC.FRM.CORR.ZS, na.rm = TRUE), max(d$IC.FRM.CORR.ZS, na.rm = TRUE), length.out = 50)
          y_pred <- predict(model, newdata = data.frame(IC.FRM.CORR.ZS = x_seq))
          r_squared <- round(summary(model)$r.squared, 2)
          slope <- round(coef(model)[2], 3)

          p <- p |> add_trace(
            x = x_seq, y = y_pred,
            type = "scatter", mode = "lines",
            name = paste0("Trend (R\u00b2=", r_squared, ")"),
            line = list(color = "#6C757D", dash = "dash", width = 2),
            hovertemplate = paste0("Trend Line<br>Slope: ", slope, "<br>R\u00b2: ", r_squared, "<extra></extra>"),
            inherit = FALSE
          )
        }
      }

      p |> layout(
          xaxis = list(title = "Corruption Obstacle (%)"),
          yaxis = list(title = "Capacity Utilization (%)"),
          legend = list(orientation = "h", y = -0.2, x = 0.5, xanchor = "center"),
          margin = list(b = 80),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Scatter - Corruption vs Investment
    output$scatter_investment <- renderPlotly({
      req(filtered())
      d <- filtered() |> filter(!is.na(IC.FRM.CORR.ZS), !is.na(IC.FRM.FINA.ZS))

      if (nrow(d) == 0) {
        return(plot_ly() |> layout(annotations = list(list(text = "No data available", showarrow = FALSE))))
      }

      p <- plot_ly(d, x = ~IC.FRM.CORR.ZS, y = ~IC.FRM.FINA.ZS,
              type = "scatter", mode = "markers",
              name = "Countries",
              text = ~paste0(country, "<br>Corruption: ", round(IC.FRM.CORR.ZS, 1),
                           "%<br>Finance Obstacle: ", round(IC.FRM.FINA.ZS, 1), "%"),
              hoverinfo = "text",
              marker = list(size = 10,
                           color = ~region,
                           opacity = 0.7,
                           line = list(color = "white", width = 1)))

      # Add trend line if enough data points
      if (nrow(d) >= 3) {
        model <- tryCatch(lm(IC.FRM.FINA.ZS ~ IC.FRM.CORR.ZS, data = d), error = function(e) NULL)
        if (!is.null(model)) {
          x_seq <- seq(min(d$IC.FRM.CORR.ZS, na.rm = TRUE), max(d$IC.FRM.CORR.ZS, na.rm = TRUE), length.out = 50)
          y_pred <- predict(model, newdata = data.frame(IC.FRM.CORR.ZS = x_seq))
          r_squared <- round(summary(model)$r.squared, 2)
          slope <- round(coef(model)[2], 3)

          p <- p |> add_trace(
            x = x_seq, y = y_pred,
            type = "scatter", mode = "lines",
            name = paste0("Trend (R\u00b2=", r_squared, ")"),
            line = list(color = "#6C757D", dash = "dash", width = 2),
            hovertemplate = paste0("Trend Line<br>Slope: ", slope, "<br>R\u00b2: ", r_squared, "<extra></extra>"),
            inherit = FALSE
          )
        }
      }

      p |> layout(
          xaxis = list(title = "Corruption Obstacle (%)"),
          yaxis = list(title = "Finance as Obstacle (%)"),
          legend = list(orientation = "h", y = -0.2, x = 0.5, xanchor = "center"),
          margin = list(b = 80),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)",
          showlegend = TRUE
        ) |>
        config(displayModeBar = FALSE)
    })

    # Box plot by firm size
    output$firm_size_box <- renderPlotly({
      req(by_size())
      d <- by_size()

      plot_ly(d, y = ~IC.FRM.CORR.ZS, x = ~firm_size, type = "box",
              marker = list(color = "#1B6B5F"),
              line = list(color = "#1B6B5F")) |>
        layout(
          xaxis = list(title = ""),
          yaxis = list(title = "Corruption Obstacle (%)"),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Bribery scatter
    output$bribery_scatter <- renderPlotly({
      req(filtered())
      if (!"bribery_depth_pct" %in% names(filtered())) return(empty_chart("Bribery depth not available"))
      d <- filtered() |> filter(!is.na(IC.FRM.BRIB.ZS), !is.na(bribery_depth_pct))

      if (nrow(d) == 0) {
        return(plot_ly() |> layout(annotations = list(list(text = "No data available", showarrow = FALSE))))
      }

      p <- plot_ly(d, x = ~IC.FRM.BRIB.ZS, y = ~bribery_depth_pct,
              type = "scatter", mode = "markers",
              name = "Countries",
              text = ~country,
              marker = list(size = 12,
                           color = "#1B6B5F",
                           opacity = 0.7,
                           line = list(color = "white", width = 1)))

      # Add trend line if enough data points
      if (nrow(d) >= 3) {
        model <- tryCatch(lm(bribery_depth_pct ~ IC.FRM.BRIB.ZS, data = d), error = function(e) NULL)
        if (!is.null(model)) {
          x_seq <- seq(min(d$IC.FRM.BRIB.ZS, na.rm = TRUE), max(d$IC.FRM.BRIB.ZS, na.rm = TRUE), length.out = 50)
          y_pred <- predict(model, newdata = data.frame(IC.FRM.BRIB.ZS = x_seq))
          r_squared <- round(summary(model)$r.squared, 2)
          slope <- round(coef(model)[2], 3)

          p <- p |> add_trace(
            x = x_seq, y = y_pred,
            type = "scatter", mode = "lines",
            name = paste0("Trend (R\u00b2=", r_squared, ")"),
            line = list(color = "#6C757D", dash = "dash", width = 2),
            hovertemplate = paste0("Trend Line<br>Slope: ", slope, "<br>R\u00b2: ", r_squared, "<extra></extra>"),
            inherit = FALSE
          )
        }
      }

      p |> layout(
          xaxis = list(title = "Breadth: Firms Asked for a Bribe (%)"),
          yaxis = list(title = "Depth: Dealings with a Bribe Request (%)"),
          legend = list(orientation = "h", y = -0.2, x = 0.5, xanchor = "center"),
          margin = list(b = 80),
          paper_bgcolor = "rgba(0,0,0,0)",
          plot_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Insights
    output$insights <- renderUI({
      req(filtered())
      d <- filtered()

      avg_corruption <- round(mean(d$IC.FRM.CORR.ZS, na.rm = TRUE), 1)
      avg_bribery <- round(mean(d$IC.FRM.BRIB.ZS, na.rm = TRUE), 1)
      worst_country <- d |> arrange(desc(IC.FRM.CORR.ZS)) |> head(1)
      best_country <- d |> arrange(IC.FRM.CORR.ZS) |> head(1)

      div(
        tags$ul(
          tags$li(tags$strong("Average Corruption Perception: "),
                 paste0(avg_corruption, "% of firms report corruption as a major obstacle")),
          tags$li(tags$strong("Bribery Prevalence: "),
                 paste0(avg_bribery, "% of firms report bribery incidence")),
          tags$li(tags$strong("Highest Concern: "),
                 paste0(worst_country$country, " (", round(worst_country$IC.FRM.CORR.ZS, 1), "%)")),
          tags$li(tags$strong("Best Performance: "),
                 paste0(best_country$country, " (", round(best_country$IC.FRM.CORR.ZS, 1), "%)")),
          tags$li(tags$strong("Key Finding: "),
                 "Countries with higher corruption tend to have lower capacity utilization and higher financing obstacles.")
        )
      )
    })
  })
}

# app/view/mod_infrastructure.R
# Infrastructure Constraints Analysis Module

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h3, h4, p,
        fluidRow, column, selectInput, renderUI, uiOutput, observeEvent],
  bslib[card, card_header, card_body, navset_card_tab, nav_panel],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, add_trace, config],
  leaflet[leafletOutput, renderLeaflet],
  dplyr[filter, arrange, mutate, group_by, summarise],
  stats[setNames, predict, lm],
  utils[write.csv],
  app/logic/shared_filters[apply_common_filters],
  app/logic/custom_regions[filter_by_region],
  app/logic/country_data[country_values, with_coordinates],
  app/logic/view_figures[domain_figures, shown, medians_available],
  app/logic/wbes_map[create_wbes_map, get_country_coordinates],
  app/logic/chart_utils[chart_download_button, create_chart_caption, map_with_caption],
  app/logic/survey_charts[electricity_source_pie, infra_problems_chart, infra_region_heatmap,
                          outage_losses_chart]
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
  
  tags$div(
    class = "infrastructure-container",
    
    fluidRow(
      column(12,
        tags$div(
          class = "page-header mb-4",
          h2(icon("bolt"), "Infrastructure Constraints Analysis", class = "text-primary-teal"),
          p(class = "lead text-muted",
            "Analyze power, water, and transport infrastructure impacts on business operations")
        )
      )
    ),
    
    # KPI Row
    fluidRow(
      class = "mb-4",
      column(3, uiOutput(ns("kpi_outages"))),
      column(3, uiOutput(ns("kpi_duration"))),
      column(3, uiOutput(ns("kpi_generator"))),
      column(3, uiOutput(ns("kpi_losses")))
    ),

    # Geographic Map
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_header(icon("map-marked-alt"), "Geographic Distribution of Infrastructure"),
          card_body(
            fluidRow(
              column(4,
                selectInput(
                  ns("map_indicator"),
                  "Map Indicator",
                  choices = c(
                    "Power Outages/Month" = "power_outages_per_month",
                    "Outage Duration (median hrs)" = "outage_duration_hrs",
                    "Generator Usage (%)" = "firms_with_generator_pct",
                    "Water Shortages, All Firms (%, surveys from 2023)" = "water_insufficiency_pct",
                    "Water Shortages, Manufacturers (%, older surveys)" = "water_insufficiency_mfg_pct",
                    "Losses from Outages (% of sales, firms with outages)" = "outage_losses_affected_pct"
                  )
                )
              )
            ),
            map_with_caption(
              ns, "infra_map", height = "400px", title = "Infrastructure Indicators by Country",
              description = paste(
                "Each circle is a country in view, sized by the indicator picked above; bigger,",
                "darker circles mean higher values. Water shortages cover all firms in surveys from",
                "2023 and manufacturers in older ones, shown as separate indicators."
              )
            )
          )
        )
      )
    ),

    # Page-specific filters
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_body(
            class = "py-2",
            fluidRow(
              column(6,
                selectInput(ns("infra_indicator"), "Indicator",
                  choices = c(
                    "Power Outages" = "power_outages_per_month",
                    "Outage Duration" = "outage_duration_hrs",
                    "Generator Usage" = "firms_with_generator_pct",
                    "Water Shortages, All Firms (surveys from 2023)" = "water_insufficiency_pct",
                    "Water Shortages, Manufacturers (older surveys)" = "water_insufficiency_mfg_pct"
                  )
                )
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
        card_header(icon("chart-bar"), "Infrastructure Quality by Country"),
        card_body(
          chart_with_download(
            ns, "infra_bar_chart", height = "450px", title = "Infrastructure Quality by Country",
            description = paste(
              "Each bar is one of the 15 countries in view with the highest value on the chosen",
              "indicator, the highest at the top. Colors run from green for lower values to red",
              "for higher, so red marks the tightest constraint."
            )
          )
        )
      )
    ),
    column(4,
      card(
        card_header(icon("chart-pie"), "Electricity Source"),
        card_body(
          chart_with_download(
            ns, "power_source_pie", height = "450px", title = "Electricity Source",
            description = paste(
              "The slices split the electricity firms use: the average share drawn from their own",
              "or a shared generator, over the countries in view, and the rest from the grid or",
              "other sources."
            )
          )
        )
      )
    )
  ),

    # Secondary Analysis
    fluidRow(
      class = "mb-4",
      column(6,
      card(
        card_header(icon("chart-line"), "Outages vs. Productivity"),
        card_body(
          chart_with_download(
            ns, "outage_productivity", height = "350px",
            title = "Power Outages vs. Capacity Utilization",
            description = paste(
              "Each dot is a country in view, placed by power outages per month (across) and",
              "capacity utilization (up), and colored green to red as outages rise. The dashed",
              "line is the fitted trend across those countries."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(icon("exclamation-triangle"), "Infrastructure Problems Firms Report"),
        card_body(
          chart_with_download(
            ns, "infra_problems", height = "350px", title = "Infrastructure Problems Firms Report",
            description = paste(
              "Each bar is the share of firms naming electricity or transport a major obstacle, or",
              "reporting water shortages or internet disruptions, averaged over the countries in",
              "view that were asked."
            )
          )
        )
      )
    )
  ),

    # Losses from power outages (in4, in4_c)
    fluidRow(
      class = "mb-4",
      column(12,
      card(
        card_header(icon("bolt"), "Losses from Power Outages"),
        card_body(
          chart_with_download(
            ns, "outage_losses", height = "420px", title = "Sales Lost to Power Outages",
            description = paste(
              "Each bar is one of the 15 countries in view where firms that had power outages lost",
              "the largest share of their annual sales to them (average over those firms). The",
              "hover adds the median for all firms, which the World Bank publishes and which is",
              "0 wherever most firms had no outage."
            )
          )
        )
      )
    )
  ),

    # Regional Heatmap
    fluidRow(
      column(12,
      card(
        card_header(icon("th"), "Regional Infrastructure Heatmap"),
        card_body(
          chart_with_download(
            ns, "infra_heatmap", height = "400px", title = "Regional Infrastructure Heatmap",
            description = paste(
              "Rows are the regions in view and columns five infrastructure measures, each cell",
              "the average of the region's countries in its own unit. Shading compares regions",
              "within a column, from green (lowest) to red (highest)."
            )
          )
        )
      )
    )
  )
  )
}

#' @export
server <- function(id, wbes_data, global_filters = NULL) {
  moduleServer(id, function(input, output, session) {

    # Filtered data - uses global filters from sidebar
    filtered_data <- reactive({
      req(wbes_data())

      # Get filters - always access global_filters() to establish reactive dependency
      filters <- if (!is.null(global_filters)) global_filters() else NULL

      # Country values for these filters, from the firms they keep (survey-weighted,
      # latest survey unless the Year filter says otherwise): app/logic/country_data.R.
      data <- with_coordinates(country_values(wbes_data(), filters), wbes_data())

      data
    })

    # Interactive Map
    output$infra_map <- renderLeaflet({
      req(filtered_data(), wbes_data())
      d <- filtered_data()
      coords <- get_country_coordinates(wbes_data())

      # Get selected map indicator (use dedicated map_indicator input)
      indicator <- if (!is.null(input$map_indicator)) input$map_indicator else "power_outages_per_month"

      # Determine color palette based on indicator
      palette_info <- switch(indicator,
        "power_outages_per_month" = list(palette = "YlOrRd", label = "Power Outages/Month"),
        "outage_duration_hrs" = list(palette = "YlOrRd", label = "Outage Duration (median hrs)"),
        "firms_with_generator_pct" = list(palette = "Oranges", label = "Generator Usage (%)"),
        "water_insufficiency_pct" = list(palette = "Blues", label = "Water Shortages, All Firms (%)"),
        "water_insufficiency_mfg_pct" = list(palette = "Blues", label = "Water Shortages, Manufacturers (%)"),
        "outage_losses_affected_pct" = list(palette = "Reds", label = "Sales Lost to Outages (%)"),
        list(palette = "YlOrRd", label = indicator)
      )

      create_wbes_map(
        data = d,
        coordinates = coords,
        indicator_col = indicator,
        indicator_label = palette_info$label,
        color_palette = palette_info$palette
      )
    })

    # KPIs
    output$kpi_outages <- renderUI({
      req(filtered_data())
      avg <- domain_figures(filtered_data())$outages
      tags$div(class = "kpi-box",
        tags$div(class = "kpi-value", shown(avg)),
        tags$div(class = "kpi-label", "Avg Outages/Month")
      )
    })
    
    output$kpi_duration <- renderUI({
      req(filtered_data())
      avg <- domain_figures(filtered_data())$outage_duration
      filters <- if (!is.null(global_filters)) global_filters() else NULL
      tags$div(class = "kpi-box kpi-box-coral",
        tags$div(class = "kpi-value", shown(avg, "h")),
        tags$div(class = "kpi-label", "Outage Duration (median)"),
        # the public data has medians only in its published tables (view_figures)
        if (!medians_available(wbes_data(), filters)) {
          tags$div(class = "kpi-label small", "Not in the public data for these filters")
        }
      )
    })
    
    output$kpi_generator <- renderUI({
      req(filtered_data())
      avg <- domain_figures(filtered_data())$generator
      tags$div(class = "kpi-box kpi-box-warning",
        tags$div(class = "kpi-value", shown(avg, "%")),
        tags$div(class = "kpi-label", "Own Generator")
      )
    })
    
    # Share of firms naming electricity a major or very severe obstacle (in12).
    # (This box once showed "Sales Lost", an estimate of 0.8% per monthly outage.)
    output$kpi_losses <- renderUI({
      req(filtered_data())
      avg <- round(mean(filtered_data()$electricity_obstacle, na.rm = TRUE), 1)
      tags$div(class = "kpi-box kpi-box-success",
        tags$div(class = "kpi-value", paste0(avg, "%")),
        tags$div(class = "kpi-label", "Electricity a Major Obstacle")
      )
    })
    
    # Sales lost to outages: average among firms with outages, median for all firms
    output$outage_losses <- renderPlotly({
      req(filtered_data())
      outage_losses_chart(filtered_data())
    })

    # Bar chart
    output$infra_bar_chart <- renderPlotly({
      req(filtered_data())
      data <- filtered_data()
      indicator <- input$infra_indicator

      # Check if indicator exists in data
      if (!indicator %in% names(data) || nrow(data) == 0) {
        return(
          plot_ly() |>
            layout(
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE),
              annotations = list(
                list(
                  text = if (!indicator %in% names(data)) {
                    paste0("Missing data: ", indicator, " column not found in dataset")
                  } else {
                    "No data available for selected region"
                  },
                  showarrow = FALSE,
                  font = list(size = 14, color = "#666666")
                )
              ),
              paper_bgcolor = "rgba(0,0,0,0)"
            ) |>
            config(displayModeBar = FALSE)
        )
      }

      # Filter out NA values for the indicator
      data <- filter(data, !is.na(.data[[indicator]]))

      if (nrow(data) == 0) {
        return(
          plot_ly() |>
            layout(
              xaxis = list(visible = FALSE),
              yaxis = list(visible = FALSE),
              annotations = list(
                list(
                  text = paste0("No ", gsub("_", " ", indicator), " data available for selected region"),
                  showarrow = FALSE,
                  font = list(size = 14, color = "#666666")
                )
              ),
              paper_bgcolor = "rgba(0,0,0,0)"
            ) |>
            config(displayModeBar = FALSE)
        )
      }

      # Get indicator label for chart title
      ind_label <- switch(indicator,
        "power_outages_per_month" = "Power Outages per Month",
        "outage_duration_hrs" = "Median Outage Duration (hours)",
        "firms_with_generator_pct" = "Firms with Generator (%)",
        "water_insufficiency_pct" = "Firms with Water Shortages (%, surveys from 2023)",
        "water_insufficiency_mfg_pct" = "Manufacturers with Water Shortages (%, older surveys)",
        gsub("_", " ", tools::toTitleCase(indicator))
      )

      # Get top 15, then arrange ascending so factor levels display correctly in horizontal bar
      data <- arrange(data, desc(.data[[indicator]]))[1:15, ]
      data <- arrange(data, .data[[indicator]])
      data$country <- factor(data$country, levels = unique(data$country))

      plot_ly(data,
              y = ~country,
              x = ~get(indicator),
              type = "bar",
              orientation = "h",
              marker = list(
                color = ~get(indicator),
                colorscale = list(c(0, "#2E7D32"), c(0.5, "#F4A460"), c(1, "#dc3545"))
              )) |>
        layout(
          title = list(text = ind_label, font = list(size = 14), x = 0.5, y = 0.98),
          xaxis = list(title = ind_label, titlefont = list(size = 12)),
          yaxis = list(title = ""),
          margin = list(l = 120, r = 20, t = 40, b = 40),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })
    
    # Electricity source pie: share of electricity from generators (in10)
    output$power_source_pie <- renderPlotly({
      req(filtered_data())
      electricity_source_pie(filtered_data())
    })

    # Outages vs productivity scatter
    output$outage_productivity <- renderPlotly({
      req(filtered_data())
      data <- filtered_data()
      # Only countries with both figures can be placed; plotly would drop the
      # others with a warning on every render (an error in the browser tests,
      # which run with warnings as errors).
      data <- data[!is.na(data$power_outages_per_month) &
                     !is.na(data$capacity_utilization_pct), , drop = FALSE]
      req(nrow(data) >= 2)
      
      plot_ly(data,
              x = ~power_outages_per_month,
              y = ~capacity_utilization_pct,
              type = "scatter",
              mode = "markers",
              text = ~country,
              marker = list(
                size = 12,
                color = ~power_outages_per_month,
                colorscale = list(c(0, "#2E7D32"), c(1, "#dc3545")),
                opacity = 0.7
              ),
              hovertemplate = "%{text}<br>Outages: %{x:.1f}<br>Capacity: %{y:.1f}%<extra></extra>") |>
        add_trace(
          x = c(0, max(data$power_outages_per_month, na.rm = TRUE)),
          y = predict(lm(capacity_utilization_pct ~ power_outages_per_month, data = data),
                      newdata = data.frame(power_outages_per_month = c(0, max(data$power_outages_per_month, na.rm = TRUE)))),
          type = "scatter",
          mode = "lines",
          text = NULL,
          line = list(color = "#6C757D", dash = "dash"),
          showlegend = FALSE,
          hoverinfo = "skip"
        ) |>
        layout(
          xaxis = list(title = "Power Outages per Month"),
          yaxis = list(title = "Capacity Utilization (%)"),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })
    
    # Infrastructure problems firms report (in12, in11, in17, in21)
    output$infra_problems <- renderPlotly({
      req(filtered_data())
      infra_problems_chart(filtered_data())
    })

    # Heatmap: region averages of the countries in view
    output$infra_heatmap <- renderPlotly({
      req(filtered_data())
      infra_region_heatmap(filtered_data())
    })
  })
}

# app/view/mod_mobile_ui.R
# Mobile UI Module using shinyMobile (Framework7)
# Provides mobile-optimized interface for the WBES Dashboard

box::use(
  shiny[moduleServer, NS, reactive, reactiveVal, req, tags, tagList, HTML, icon, div, h2, h3, h4, p, span,
        fluidRow, column, selectInput, actionButton, observeEvent, renderUI, uiOutput,
        updateSelectInput, downloadButton, renderText, textOutput, invalidateLater, isolate, observe],
  shinyMobile[f7Page, f7TabLayout, f7Navbar, f7Tabs, f7Tab, f7Card, f7Block,
              f7List, f7ListItem, f7Select, f7Button, f7Accordion,
              f7AccordionItem, f7Icon, f7Chip],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, config],
  leaflet[leafletOutput, renderLeaflet],
  rlang[`%||%`],
  app/logic/kpi_tiles[kpi_figure, kpi_number],
  app/logic/chart_utils[create_chart_caption],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, informal_survey_bars],
  app/logic/view_figures[DEFAULT_FILTERS, view_data, filter_choices, headline_figures,
                         density_variables, density_defaults, indicator_values, value_summary,
                         indicator_label, regional_means, countries_in_view, country_rows,
                         country_facts, country_metric, domain_figures, informal_coverage,
                         year_span, shown],
  app/logic/view_charts[world_map, obstacles_chart, regional_chart, infrastructure_gauge,
                        finance_gauge, density_chart, fit_table, country_radar_chart]
)

#' Mobile UI - Main interface
#' @export
ui <- function(id) {
  ns <- NS(id)

  f7Page(
    title = "Business Environment Benchmarking | Kwiz Computing Technologies",
    options = list(
      theme = "ios",
      dark = FALSE,
      filled = TRUE,
      color = "#1B6B5F",
      touch = list(
        tapHold = TRUE,
        tapHoldDelay = 750
      )
    ),

    f7TabLayout(
      navbar = f7Navbar(
        title = "Business Environment",
        hairline = TRUE,
        left_panel = TRUE,
        right_panel = FALSE
      ),

      # Main content tabs
      f7Tabs(
        id = ns("mobile_tabs"),
        animated = TRUE,
        swipeable = FALSE,

        # Overview Tab
        f7Tab(
          tabName = "Overview",
          icon = f7Icon("globe"),
          active = TRUE,

          # KPI Cards in grid layout (no swiper to avoid conflicts)
          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$div(
              class = "kpi-grid-mobile",
              uiOutput(ns("kpi_countries_mobile")),
              uiOutput(ns("kpi_firms_mobile")),
              uiOutput(ns("kpi_years_mobile")),
              uiOutput(ns("kpi_indicators_mobile"))
            ),
            uiOutput(ns("kpi_scope_mobile"))
          ),

          # Map Card
          f7Card(
            title = "Business Environment Map",
            # Use standard selectInput instead of f7Select for better compatibility
            selectInput(
              inputId = ns("map_indicator_mobile"),
              label = "Select Indicator",
              choices = c(
                "Power Outages" = "power_outages_per_month",
                "Access to Credit" = "firms_with_credit_line_pct",
                "Bribery Incidence" = "bribery_incidence_pct",
                "Capacity Utilization" = "capacity_utilization_pct"
              ),
              width = "100%"
            ),
            leafletOutput(ns("world_map_mobile"), height = "300px"),
            create_chart_caption("world_map_mobile", description = paste(
              "Each circle is a surveyed country, sized and colored by the indicator chosen above:",
              "bigger, darker red circles mean higher values. Tap a circle to see its figure."
            ))
          ),

          # Top Obstacles Card
          f7Card(
            title = "Top Business Obstacles",
            plotlyOutput(ns("obstacles_chart_mobile"), height = "300px"),
            create_chart_caption("obstacles_chart_mobile", description = paste(
              "Each bar is the share of firms that name this issue as a major obstacle, averaged",
              "over the countries in view. Longer bars mean more firms are held back by it."
            ))
          ),

          # Regional Comparison Card
          f7Card(
            title = "Regional Comparison",
            plotlyOutput(ns("regional_comparison_mobile"), height = "280px"),
            create_chart_caption("regional_comparison_mobile", description = paste(
              "Three bars per region: its countries' average outages per month, share of firms",
              "with a credit line (%) and bribery incidence (%). Units differ, so compare one",
              "color across regions."
            ))
          ),

          # Gauges in a row
          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h4("Quality Indices", style = "color: #1B6B5F; margin-bottom: 10px;"),
            tags$div(
              style = "display: grid; grid-template-columns: 1fr 1fr; gap: 10px;",
              tags$div(
                plotlyOutput(ns("infrastructure_gauge_mobile"), height = "180px"),
                create_chart_caption("infrastructure_gauge_mobile", description = paste(
                  "A 0 to 100 score: 10 points off per average monthly power outage in the",
                  "countries in view, so higher is better."
                ))
              ),
              tags$div(
                plotlyOutput(ns("finance_gauge_mobile"), height = "180px"),
                create_chart_caption("finance_gauge_mobile", description = paste(
                  "The average share of firms with a bank loan or credit line in the countries in",
                  "view, from 0 to 100%."
                ))
              )
            )
          ),

          # Density Plots Section
          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h4("Distribution Analysis", style = "color: #1B6B5F; margin-bottom: 5px;"),
            tags$p("Explore distribution of key business metrics", style = "font-size: 12px; color: #666;")
          ),

          # Distribution Plot 1 with navigation
          f7Card(
            title = NULL,
            # Navigation controls row
            tags$div(
              style = "display: flex; align-items: center; gap: 4px; margin-bottom: 10px;",
              actionButton(ns("prev_1_mobile"), label = NULL, icon = icon("chevron-left"),
                          class = "btn-sm", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;"),
              tags$div(style = "flex: 1; min-width: 0;",
                selectInput(
                  ns("density_var_1_mobile"),
                  label = NULL,
                  choices = c("Loading..." = ""),
                  width = "100%"
                )
              ),
              actionButton(ns("next_1_mobile"), label = NULL, icon = icon("chevron-right"),
                          class = "btn-sm", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;"),
              actionButton(ns("auto_scroll_1_mobile"), label = NULL, icon = icon("play"),
                          class = "btn-sm btn-outline-primary", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;", title = "Auto-scroll"),
              actionButton(ns("stop_scroll_1_mobile"), label = NULL, icon = icon("stop"),
                          class = "btn-sm btn-outline-secondary", style = "width: 32px; padding: 4px 6px; display: none; flex-shrink: 0;", title = "Stop")
            ),
            plotlyOutput(ns("density_plot_1_mobile"), height = "200px"),
            create_chart_caption("density_plot_1_mobile", description = paste(
              "How the chosen indicator spreads across the countries in view: the curve peaks",
              "where most countries sit. Dashed red marks the mean, dotted blue the median."
            )),
            uiOutput(ns("density_stats_1_mobile")),
            # Distribution fit table
            tags$div(
              style = "margin-top: 10px;",
              tags$h6(icon("table"), " Best Fit", style = "color: #1B6B5F; font-size: 12px;"),
              uiOutput(ns("dist_fit_table_1_mobile"))
            )
          ),

          # Distribution Plot 2 with navigation
          f7Card(
            title = NULL,
            # Navigation controls row
            tags$div(
              style = "display: flex; align-items: center; gap: 4px; margin-bottom: 10px;",
              actionButton(ns("prev_2_mobile"), label = NULL, icon = icon("chevron-left"),
                          class = "btn-sm", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;"),
              tags$div(style = "flex: 1; min-width: 0;",
                selectInput(
                  ns("density_var_2_mobile"),
                  label = NULL,
                  choices = c("Loading..." = ""),
                  width = "100%"
                )
              ),
              actionButton(ns("next_2_mobile"), label = NULL, icon = icon("chevron-right"),
                          class = "btn-sm", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;"),
              actionButton(ns("auto_scroll_2_mobile"), label = NULL, icon = icon("play"),
                          class = "btn-sm btn-outline-primary", style = "width: 32px; padding: 4px 6px; flex-shrink: 0;", title = "Auto-scroll"),
              actionButton(ns("stop_scroll_2_mobile"), label = NULL, icon = icon("stop"),
                          class = "btn-sm btn-outline-secondary", style = "width: 32px; padding: 4px 6px; display: none; flex-shrink: 0;", title = "Stop")
            ),
            plotlyOutput(ns("density_plot_2_mobile"), height = "200px"),
            create_chart_caption("density_plot_2_mobile", description = paste(
              "The same view for a second indicator, to compare two spreads. Dashed red marks the",
              "mean, dotted blue the median."
            )),
            uiOutput(ns("density_stats_2_mobile")),
            # Distribution fit table
            tags$div(
              style = "margin-top: 10px;",
              tags$h6(icon("table"), " Best Fit", style = "color: #1B6B5F; font-size: 12px;"),
              uiOutput(ns("dist_fit_table_2_mobile"))
            )
          )
        ),

        # Profiles Tab
        f7Tab(
          tabName = "Profiles",
          icon = f7Icon("person_crop_circle"),

          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h3("Country Profile", class = "text-color-primary"),
            selectInput(
              ns("country_select_mobile"),
              label = "Select Country",
              choices = c("Loading..." = ""),
              width = "100%"
            )
          ),

          # Country KPIs
          f7Block(
            strong = TRUE,
            inset = TRUE,
            uiOutput(ns("country_kpis_mobile"))
          ),

          # Country radar chart
          f7Card(
            title = "Performance Radar",
            plotlyOutput(ns("country_radar_mobile"), height = "300px"),
            create_chart_caption("country_radar_mobile", description = paste(
              "Each spoke scores the economy from 0 to 100, further out is better: outages (5 points",
              "off each), credit access, 100 minus bribery, capacity use, and exporters and female",
              "ownership (each doubled). A spoke without data is left out."
            ))
          ),

          # Country key indicators
          f7Card(
            title = "Key Indicators",
            f7Accordion(
              id = ns("country_indicators_accordion"),
              f7AccordionItem(
                title = "Infrastructure",
                uiOutput(ns("country_infrastructure_mobile"))
              ),
              f7AccordionItem(
                title = "Finance",
                uiOutput(ns("country_finance_mobile"))
              ),
              f7AccordionItem(
                title = "Governance",
                uiOutput(ns("country_governance_mobile"))
              )
            )
          )
        ),

        # Benchmarks Tab
        f7Tab(
          tabName = "Compare",
          icon = f7Icon("chart_bar"),

          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h3("Cross-Country Comparison", class = "text-color-primary"),
            f7Select(
              inputId = ns("benchmark_indicator_mobile"),
              label = "Select Indicator",
              choices = c(
                "Power Outages" = "power_outages_per_month",
                "Access to Credit" = "firms_with_credit_line_pct",
                "Bribery Incidence" = "bribery_incidence_pct",
                "Capacity Utilization" = "capacity_utilization_pct",
                "Female Workers" = "female_workers_pct",
                "Female Ownership" = "female_ownership_pct"
              )
            )
          ),

          # Benchmark Chart
          f7Card(
            title = "Country Ranking",
            plotlyOutput(ns("benchmark_chart_mobile"), height = "400px"),
            create_chart_caption("benchmark_chart_mobile", description = paste(
              "Each bar is one of the 20 countries in view with the highest value on the indicator",
              "chosen above, highest at the top."
            ))
          ),

          # Regional summary
          f7Card(
            title = "Regional Averages",
            plotlyOutput(ns("regional_avg_mobile"), height = "250px"),
            create_chart_caption("regional_avg_mobile", description = paste(
              "Each bar is a region's average of the indicator chosen above over its countries in",
              "view, sorted from highest to lowest."
            ))
          )
        ),

        # Domains Tab
        f7Tab(
          tabName = "Domains",
          icon = f7Icon("layers"),

          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h3("Domain Analysis", class = "text-color-primary"),
            uiOutput(ns("data_notes_domains_mobile"))
          ),

          # Domain selection accordion
          f7Accordion(
            id = ns("domain_accordion"),

            f7AccordionItem(
              title = "Infrastructure",
              icon = f7Icon("bolt"),
              uiOutput(ns("domain_infrastructure_mobile"))
            ),

            f7AccordionItem(
              title = "Access to Finance",
              icon = f7Icon("creditcard"),
              uiOutput(ns("domain_finance_mobile"))
            ),

            f7AccordionItem(
              title = "Corruption",
              icon = f7Icon("exclamationmark_shield"),
              uiOutput(ns("domain_corruption_mobile"))
            ),

            f7AccordionItem(
              title = "Workforce",
              icon = f7Icon("person_2"),
              uiOutput(ns("domain_workforce_mobile"))
            ),

            f7AccordionItem(
              title = "Performance",
              icon = f7Icon("chart_line_uptrend_xyaxis"),
              uiOutput(ns("domain_performance_mobile"))
            ),

            f7AccordionItem(
              title = "Crime & Security",
              icon = f7Icon("shield"),
              uiOutput(ns("domain_crime_mobile"))
            ),

            f7AccordionItem(
              title = "Informal Sector",
              icon = f7Icon("bag"),
              uiOutput(ns("domain_informal_mobile"))
            )
          )
        ),

        # Filters Tab
        f7Tab(
          tabName = "Filters",
          icon = f7Icon("slider_horizontal_3"),

          f7Block(
            strong = TRUE,
            inset = TRUE,
            tags$h3("Data Filters", class = "text-color-primary"),
            tags$p("The same filters as the desktop sidebar: a change here changes both views.",
                   class = "text-color-gray")
          ),

          f7Card(
            title = "Global Filters",

            selectInput(
              ns("mobile_region_filter"),
              label = "Region",
              choices = c("All Regions" = "all"),
              width = "100%"
            ),

            selectInput(
              ns("mobile_sector_filter"),
              label = "Sector",
              choices = c("All Sectors" = "all"),
              width = "100%"
            ),

            selectInput(
              ns("mobile_size_filter"),
              label = "Firm Size",
              choices = c("All Sizes" = "all"),
              width = "100%"
            ),

            selectInput(
              ns("mobile_income_filter"),
              label = "Income Group",
              choices = c("All Income Levels" = "all"),
              width = "100%"
            ),

            selectInput(
              ns("mobile_year_filter"),
              label = "Survey Year",
              choices = c("Latest Year (per country)" = "latest", "All Years" = "all"),
              selected = "latest",
              multiple = TRUE,
              width = "100%"
            ),

            f7Button(
              inputId = ns("reset_filters_mobile"),
              label = "Reset All Filters",
              color = "red",
              fill = FALSE
            )
          ),

          # Active filters display, and what the public data leaves out
          f7Block(
            strong = TRUE,
            inset = TRUE,
            uiOutput(ns("active_filters_display")),
            uiOutput(ns("data_notes_filters_mobile"))
          )
        )
      )
    )
  )
}

#' Mobile UI Server
#' @export
server <- function(id, wbes_data, global_filters = NULL, wb_prefetched_data = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # One filter state for both views. The phone shows the sidebar's filters; its
    # Filters tab sets them (main.R copies a change here to the sidebar), so the
    # phone and desktop always show the same figures for the same filters.
    view_filters <- reactive(if (!is.null(global_filters)) global_filters() else DEFAULT_FILTERS)

    # The Filters tab mirrors the sidebar: the same choices and the same selections
    observeEvent(list(wbes_data(), view_filters()), {
      req(wbes_data())
      f <- view_filters()
      ch <- filter_choices(wbes_data(), f$custom_regions, f$custom_sectors)
      pick <- function(x, default) if (is.null(x) || length(x) == 0) default else x
      shiny::updateSelectInput(session, "mobile_region_filter", choices = ch$region,
                               selected = pick(f$region, "all"))
      shiny::updateSelectInput(session, "mobile_sector_filter", choices = ch$sector,
                               selected = pick(f$sector, "all"))
      shiny::updateSelectInput(session, "mobile_size_filter", choices = ch$firm_size,
                               selected = pick(f$firm_size, "all"))
      shiny::updateSelectInput(session, "mobile_income_filter", choices = ch$income,
                               selected = pick(f$income, "all"))
      shiny::updateSelectInput(session, "mobile_year_filter", choices = ch$year,
                               selected = pick(f$year, "latest"))
    })

    # Country values for the filters, with map coordinates: the same rows the
    # desktop pages show (app/logic/view_figures.R).
    filtered_data <- reactive({
      req(wbes_data())
      view_data(wbes_data(), view_filters())
    })

    headline <- reactive({
      req(wbes_data())
      headline_figures(wbes_data(), view_filters(), filtered_data())
    })

    # Headline figures: one definition each, the same as the desktop Overview
    kpi_card <- function(title, value, label, colour) {
      f7Card(
        title = title,
        tags$div(
          class = "kpi-mobile",
          kpi_figure(value, class = "kpi-mobile-value", style = paste0("color: ", colour, ";")),
          tags$p(label, style = "color: #666; margin: 0;")
        )
      )
    }

    output$kpi_countries_mobile <- renderUI({
      h <- headline()
      kpi_card("Economies", h$economies, h$labels$economies, "#1B6B5F")
    })

    output$kpi_firms_mobile <- renderUI({
      h <- headline()
      kpi_card("Firms", h$firms, h$labels$firms, "#F49B7A")
    })

    output$kpi_years_mobile <- renderUI({
      h <- headline()
      kpi_card("Years", h$years_text, h$labels$years, "#2E7D32")
    })

    output$kpi_indicators_mobile <- renderUI({
      h <- headline()
      kpi_card("Indicators", h$indicators, h$labels$indicators, "#17a2b8")
    })

    # With the public data, the same lines on the Domains and Filters tabs as
    # under the headline figures (and in the desktop sidebar)
    notes_ui <- function() {
      lapply(headline()$notes, function(line) {
        tags$p(class = "text-color-gray", style = "font-size: 12px; margin: 4px 0 0;", line)
      })
    }
    output$data_notes_domains_mobile <- renderUI(tagList(notes_ui()))
    output$data_notes_filters_mobile <- renderUI(tagList(notes_ui()))

    output$kpi_scope_mobile <- renderUI({
      h <- headline()
      tagList(lapply(c(h$scope, h$notes), function(line) {
        tags$p(class = "text-color-gray", style = "font-size: 12px; margin: 4px 0 0;", line)
      }))
    })

    output$world_map_mobile <- renderLeaflet({
      req(filtered_data())
      world_map(filtered_data(), input$map_indicator_mobile %||% "power_outages_per_month",
                for_mobile = TRUE)
    })

    output$obstacles_chart_mobile <- renderPlotly({
      req(filtered_data())
      obstacles_chart(filtered_data(), for_mobile = TRUE)
    })

    output$regional_comparison_mobile <- renderPlotly({
      req(filtered_data())
      regional_chart(filtered_data(), for_mobile = TRUE)
    })

    output$infrastructure_gauge_mobile <- renderPlotly({
      req(filtered_data())
      infrastructure_gauge(filtered_data(), for_mobile = TRUE)
    })

    output$finance_gauge_mobile <- renderPlotly({
      req(filtered_data())
      finance_gauge(filtered_data(), for_mobile = TRUE)
    })

    # ============================================================
    # Density Plots: the same indicators, figures and fits as the desktop
    # ============================================================

    available_density_vars_mobile <- reactive({
      req(filtered_data())
      density_variables(filtered_data())
    })

    observeEvent(available_density_vars_mobile(), {
      choices <- available_density_vars_mobile()
      if (length(choices) > 0) {
        defaults <- density_defaults(choices)
        keep <- function(current, default) if (!is.null(current) && current %in% choices) current else default
        shiny::updateSelectInput(session, "density_var_1_mobile", choices = choices,
                                 selected = keep(isolate(input$density_var_1_mobile), defaults[1]))
        shiny::updateSelectInput(session, "density_var_2_mobile", choices = choices,
                                 selected = keep(isolate(input$density_var_2_mobile), defaults[2]))
      }
    })

    stats_line_mobile <- function(col) {
      st <- value_summary(indicator_values(filtered_data(), col))
      if (is.null(st)) return(NULL)
      tags$div(
        class = "small text-color-gray",
        style = "font-size: 11px; display: flex; flex-wrap: wrap; gap: 8px;",
        tags$span(tags$strong("N: "), st$n),
        tags$span(tags$strong("Min: "), st$min),
        tags$span(tags$strong("Max: "), st$max),
        tags$span(tags$strong("SD: "), st$sd)
      )
    }

    output$density_plot_1_mobile <- renderPlotly({
      req(filtered_data(), input$density_var_1_mobile)
      density_chart(filtered_data(), input$density_var_1_mobile, "#1B6B5F", for_mobile = TRUE)
    })

    output$density_plot_2_mobile <- renderPlotly({
      req(filtered_data(), input$density_var_2_mobile)
      density_chart(filtered_data(), input$density_var_2_mobile, "#9c27b0", for_mobile = TRUE)
    })

    output$density_stats_1_mobile <- renderUI({
      req(filtered_data(), input$density_var_1_mobile)
      stats_line_mobile(input$density_var_1_mobile)
    })

    output$density_stats_2_mobile <- renderUI({
      req(filtered_data(), input$density_var_2_mobile)
      stats_line_mobile(input$density_var_2_mobile)
    })

    # ============================================================
    # Navigation Controls for Density Plots
    # ============================================================

    # Reactive values to track auto-scroll state
    auto_scroll_active_1_mobile <- reactiveVal(FALSE)
    auto_scroll_active_2_mobile <- reactiveVal(FALSE)

    # Helper function to get next/previous index
    get_nav_index_mobile <- function(current, choices, direction = "next") {
      if (length(choices) == 0) return(NULL)
      current_idx <- which(choices == current)
      if (length(current_idx) == 0) current_idx <- 1

      if (direction == "next") {
        new_idx <- if (current_idx >= length(choices)) 1 else current_idx + 1
      } else {
        new_idx <- if (current_idx <= 1) length(choices) else current_idx - 1
      }
      choices[new_idx]
    }

    # Plot 1 Navigation
    observeEvent(input$prev_1_mobile, {
      auto_scroll_active_1_mobile(FALSE)
      choices <- available_density_vars_mobile()
      if (length(choices) > 0) {
        new_val <- get_nav_index_mobile(input$density_var_1_mobile, choices, "prev")
        shiny::updateSelectInput(session, "density_var_1_mobile", selected = new_val)
      }
    })

    observeEvent(input$next_1_mobile, {
      auto_scroll_active_1_mobile(FALSE)
      choices <- available_density_vars_mobile()
      if (length(choices) > 0) {
        new_val <- get_nav_index_mobile(input$density_var_1_mobile, choices, "next")
        shiny::updateSelectInput(session, "density_var_1_mobile", selected = new_val)
      }
    })

    observeEvent(input$auto_scroll_1_mobile, {
      auto_scroll_active_1_mobile(TRUE)
    })

    observeEvent(input$stop_scroll_1_mobile, {
      auto_scroll_active_1_mobile(FALSE)
    })

    # Auto-scroll observer for plot 1
    observe({
      if (auto_scroll_active_1_mobile()) {
        invalidateLater(4000)
        choices <- isolate(available_density_vars_mobile())
        if (length(choices) > 0) {
          current <- isolate(input$density_var_1_mobile)
          new_val <- get_nav_index_mobile(current, choices, "next")
          shiny::updateSelectInput(session, "density_var_1_mobile", selected = new_val)
        }
      }
    })

    # Plot 2 Navigation
    observeEvent(input$prev_2_mobile, {
      auto_scroll_active_2_mobile(FALSE)
      choices <- available_density_vars_mobile()
      if (length(choices) > 0) {
        new_val <- get_nav_index_mobile(input$density_var_2_mobile, choices, "prev")
        shiny::updateSelectInput(session, "density_var_2_mobile", selected = new_val)
      }
    })

    observeEvent(input$next_2_mobile, {
      auto_scroll_active_2_mobile(FALSE)
      choices <- available_density_vars_mobile()
      if (length(choices) > 0) {
        new_val <- get_nav_index_mobile(input$density_var_2_mobile, choices, "next")
        shiny::updateSelectInput(session, "density_var_2_mobile", selected = new_val)
      }
    })

    observeEvent(input$auto_scroll_2_mobile, {
      auto_scroll_active_2_mobile(TRUE)
    })

    observeEvent(input$stop_scroll_2_mobile, {
      auto_scroll_active_2_mobile(FALSE)
    })

    # Auto-scroll observer for plot 2
    observe({
      if (auto_scroll_active_2_mobile()) {
        invalidateLater(4000)
        choices <- isolate(available_density_vars_mobile())
        if (length(choices) > 0) {
          current <- isolate(input$density_var_2_mobile)
          new_val <- get_nav_index_mobile(current, choices, "next")
          shiny::updateSelectInput(session, "density_var_2_mobile", selected = new_val)
        }
      }
    })

    # Distribution fits: the desktop's ranked table, its best two rows
    output$dist_fit_table_1_mobile <- renderUI({
      req(filtered_data(), input$density_var_1_mobile)
      tags$div(style = "font-size: 10px;", fit_table(filtered_data(), input$density_var_1_mobile, top = 2))
    })

    output$dist_fit_table_2_mobile <- renderUI({
      req(filtered_data(), input$density_var_2_mobile)
      tags$div(style = "font-size: 10px;", fit_table(filtered_data(), input$density_var_2_mobile, top = 2))
    })

    # ============================================================
    # Compare: every economy in view, and region averages of its economies
    # ============================================================
    output$benchmark_chart_mobile <- renderPlotly({
      req(filtered_data())
      indicator <- input$benchmark_indicator_mobile %||% "power_outages_per_month"
      d <- filtered_data()
      if (!indicator %in% names(d)) return(NULL)
      values <- tapply(d[[indicator]], d$country, function(v) if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE))
      top <- utils::head(sort(values[!is.na(values)], decreasing = TRUE), 20)
      top <- data.frame(country = names(top), value = as.numeric(top), stringsAsFactors = FALSE)
      top$country <- factor(top$country, levels = rev(top$country))
      plot_ly(top, y = ~country, x = ~value, type = "bar", orientation = "h",
              marker = list(color = "#1B6B5F")) |>
        layout(
          xaxis = list(title = indicator_label(indicator)),
          yaxis = list(title = "", tickfont = list(size = 10)),
          margin = list(l = 100, r = 20, t = 10, b = 40)
        ) |>
        config(displayModeBar = FALSE)
    })

    output$regional_avg_mobile <- renderPlotly({
      req(filtered_data())
      indicator <- input$benchmark_indicator_mobile %||% "power_outages_per_month"
      regional <- regional_means(filtered_data(), indicator)
      regional <- regional[!is.na(regional[[indicator]]), , drop = FALSE]
      regional <- regional[order(-regional[[indicator]]), , drop = FALSE]
      regional$region <- factor(regional$region, levels = regional$region)
      plot_ly(regional, x = ~region, y = regional[[indicator]], type = "bar",
              marker = list(color = "#F49B7A")) |>
        layout(
          xaxis = list(title = "", tickangle = 45, tickfont = list(size = 10)),
          yaxis = list(title = indicator_label(indicator)),
          margin = list(b = 80, t = 10)
        ) |>
        config(displayModeBar = FALSE)
    })

    # ============================================================
    # Country profile: the economies in view, as the desktop Country Profile
    # ============================================================
    observe({
      req(filtered_data())
      countries <- countries_in_view(filtered_data())
      current <- isolate(input$country_select_mobile)
      selected <- if (!is.null(current) && current %in% countries) current else if (length(countries)) countries[1]
      shiny::updateSelectInput(session, "country_select_mobile",
                               choices = stats::setNames(countries, countries), selected = selected)
    })

    country_data <- reactive({
      req(filtered_data(), input$country_select_mobile)
      country_rows(filtered_data(), input$country_select_mobile)
    })

    output$country_kpis_mobile <- renderUI({
      d <- country_data()
      if (nrow(d) == 0) return(tags$p("No data available"))
      facts <- country_facts(d)
      tags$div(
        class = "display-flex flex-wrap",
        style = "gap: 10px;",
        # the figure as the desktop tile writes it in full (kpi_number())
        f7Chip(label = paste("Firms surveyed:", if (is.na(facts$firms)) "N/A" else {
          n <- kpi_number(facts$firms)
          if (is.null(n$full)) n$text else n$full
        }), status = "green"),
        f7Chip(label = paste("Survey year:", facts$year), status = "teal"),
        f7Chip(label = paste("Region:", facts$region), status = "blue"),
        f7Chip(label = paste("Income:", facts$income), status = "orange")
      )
    })

    output$country_radar_mobile <- renderPlotly({
      country_radar_chart(country_data(), for_mobile = TRUE)
    })

    metric_grid <- function(items) {
      items <- Filter(Negate(is.null), items)
      if (length(items) == 0) return(tags$p("No data available", class = "text-color-gray"))
      tags$div(style = "padding: 10px 0;",
               tags$div(style = "display: grid; grid-template-columns: 1fr 1fr; gap: 15px;", items))
    }
    metric_cell <- function(d, col, label, suffix, colour, always = FALSE) {
      v <- country_metric(d, col)
      if (is.na(v) && !always) return(NULL)
      tags$div(
        tags$span(label, style = "font-size: 12px; color: #666;"),
        tags$h4(shown(v, suffix), style = paste0("color: ", colour, "; margin: 5px 0;"))
      )
    }

    output$country_infrastructure_mobile <- renderUI({
      d <- country_data()
      if (nrow(d) == 0) return(tags$p("No data available", class = "text-color-gray"))
      metric_grid(list(
        metric_cell(d, "power_outages_per_month", "Power Outages", "/month", "#dc3545", always = TRUE),
        metric_cell(d, "outage_duration_hrs", "Outage Duration (median)", " hrs", "#F49B7A"),
        metric_cell(d, "firms_with_generator_pct", "Generator Use", "%", "#1B6B5F"),
        metric_cell(d, "water_insufficiency_pct", "Water Issues", "%", "#F49B7A")
      ))
    })

    output$country_finance_mobile <- renderUI({
      d <- country_data()
      if (nrow(d) == 0) return(tags$p("No data available", class = "text-color-gray"))
      metric_grid(list(
        metric_cell(d, "firms_with_credit_line_pct", "Credit Access", "%", "#1B6B5F", always = TRUE),
        metric_cell(d, "firms_with_bank_account_pct", "Bank Account", "%", "#17a2b8"),
        metric_cell(d, "collateral_required_pct", "Collateral Required", "%", "#F49B7A")
      ))
    })

    output$country_governance_mobile <- renderUI({
      d <- country_data()
      if (nrow(d) == 0) return(tags$p("No data available", class = "text-color-gray"))
      metric_grid(list(
        metric_cell(d, "bribery_incidence_pct", "Bribery Incidence", "%", "#dc3545", always = TRUE),
        metric_cell(d, "mgmt_time_regulations_pct", "Mgmt Time on Regs", "%", "#F49B7A"),
        metric_cell(d, "informal_competition_pct", "Informal Competition", "%", "#6C757D")
      ))
    })

    # ============================================================
    # Domains: the desktop domain pages' headline figures (domain_figures())
    # ============================================================
    domain <- reactive({
      req(filtered_data())
      domain_figures(filtered_data())
    })

    domain_card <- function(label, value, colour) {
      f7Card(tags$div(style = "text-align: center;", tags$strong(label),
                      tags$h2(value, style = paste0("color: ", colour, ";"))))
    }

    output$domain_infrastructure_mobile <- renderUI({
      fig <- domain()
      tags$div(
        f7Card(
          tags$div(
            style = "display: flex; justify-content: space-between;",
            tags$div(tags$strong("Avg Outages/Month"), tags$h3(shown(fig$outages), style = "color: #dc3545;")),
            tags$div(tags$strong("Own Generator"), tags$h3(shown(fig$generator, "%"), style = "color: #1B6B5F;"))
          )
        ),
        plotlyOutput(ns("infra_chart_mobile"), height = "200px"),
        create_chart_caption("infra_chart_mobile", description = paste(
          "Each bar is a region's average power outages per month over its countries in view.",
          "Taller bars mean more frequent outages."
        ))
      )
    })

    output$infra_chart_mobile <- renderPlotly({
      req(filtered_data())
      regional <- regional_means(filtered_data(), "power_outages_per_month")
      plot_ly(regional, x = ~region, y = ~power_outages_per_month, type = "bar",
              marker = list(color = "#1B6B5F")) |>
        layout(
          xaxis = list(title = "", tickangle = 45, tickfont = list(size = 9)),
          yaxis = list(title = "Outages/Month"),
          margin = list(b = 80)
        ) |>
        config(displayModeBar = FALSE)
    })

    output$domain_finance_mobile <- renderUI({
      domain_card("Credit Access", shown(domain()$credit_line, "%"), "#1B6B5F")
    })

    output$domain_corruption_mobile <- renderUI({
      domain_card("Bribery Incidence Rate", shown(domain()$bribery, "%"), "#dc3545")
    })

    output$domain_workforce_mobile <- renderUI({
      domain_card("Female Workers (Avg)", shown(domain()$female_workers, "%"), "#F49B7A")
    })

    output$domain_performance_mobile <- renderUI({
      domain_card("Avg Capacity Utilization", shown(domain()$capacity, "%"), "#1B6B5F")
    })

    output$domain_crime_mobile <- renderUI({
      domain_card("Avg Security Costs (% Sales)", shown(domain()$security_costs, "%"), "#dc3545")
    })

    # Informal sector: the surveys the filters keep (Region, Income Group, Survey
    # Year), as on the desktop Informal Sector pages; each survey's cities
    # together, never a country, never mixed with the formal surveys.
    informal <- reactive({
      req(wbes_data())
      tables <- informal_tables(wbes_data())
      list(tables = tables, surveys = informal_surveys_in_view(tables, view_filters()))
    })

    output$domain_informal_mobile <- renderUI({
      inf <- informal()
      if (is.null(inf$tables)) return(tags$p("Informal sector data not loaded."))
      cov <- informal_coverage(inf$surveys, inf$tables$cities)
      tags$div(
        tags$p(
          if (cov$surveys == 0) "No informal surveys in view." else
            sprintf(paste("%d surveys of unregistered businesses (%s interviews) in %d cities of %d",
                          "economies (%d city surveys), %s."),
                    cov$surveys, format(cov$interviews, big.mark = ","), cov$cities, cov$economies,
                    cov$city_surveys, year_span(c(cov$first_year, cov$last_year))),
          class = "text-color-gray"),
        plotlyOutput(ns("informal_chart_mobile"), height = "420px"),
        create_chart_caption("informal_chart_mobile", description = paste(
          "Each bar is one informal survey's cities together: the share of informal businesses with a",
          "bank account for the business, with its 95% interval. The desktop view has the full pages."
        ))
      )
    })

    output$informal_chart_mobile <- renderPlotly({
      inf <- informal()
      req(inf$tables)
      informal_survey_bars(inf$tables, inf$surveys, "bank_account")
    })

    # Active filters display
    output$active_filters_display <- renderUI({
      f <- view_filters()
      chip <- function(name, value, status) {
        if (is.null(value) || length(value) == 0 || all(value %in% c("all", ""))) return(NULL)
        f7Chip(label = paste0(name, ": ", paste(sub("^custom:", "", value), collapse = ", ")),
               status = status, outline = TRUE)
      }
      year <- f$year
      chips <- Filter(Negate(is.null), list(
        chip("Region", f$region, "blue"), chip("Sector", f$sector, "green"),
        chip("Size", f$firm_size, "orange"), chip("Income", f$income, "purple"),
        if (!identical(as.character(year), "latest")) chip("Year", year, "teal")
      ))
      if (length(chips) == 0) {
        tags$p("No filters applied", class = "text-color-gray")
      } else {
        tags$div(
          tags$strong("Active Filters:"),
          tags$div(style = "display: flex; flex-wrap: wrap; gap: 5px; margin-top: 10px;", chips)
        )
      }
    })

    # Reset filters (main.R copies the reset to the sidebar)
    observeEvent(input$reset_filters_mobile, {
      shiny::updateSelectInput(session, "mobile_region_filter", selected = "all")
      shiny::updateSelectInput(session, "mobile_sector_filter", selected = "all")
      shiny::updateSelectInput(session, "mobile_size_filter", selected = "all")
      shiny::updateSelectInput(session, "mobile_income_filter", selected = "all")
      shiny::updateSelectInput(session, "mobile_year_filter", selected = "latest")
    })

    # The Filters tab's selections, for main.R to copy to the sidebar
    reactive({
      list(
        region = input$mobile_region_filter,
        sector = input$mobile_sector_filter,
        firm_size = input$mobile_size_filter,
        income = input$mobile_income_filter,
        year = input$mobile_year_filter
      )
    })
  })
}

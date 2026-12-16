# app/view/mod_overview.R
# Dashboard Overview Module

box::use(
 shiny[moduleServer, NS, reactive, reactiveVal, req, tags, HTML, icon, div, h2, h3, h4, p, span, br, tagList,
       fluidRow, column, selectInput, sliderInput, actionButton, observeEvent, renderUI, uiOutput,
       updateSelectInput, invalidateLater, isolate, observe],
 shinyjs[useShinyjs, show, hide, runjs],
 bslib[card, card_header, card_body, value_box, layout_columns],
 plotly[plotlyOutput, renderPlotly],
 leaflet[leafletOutput, renderLeaflet],
 app/logic/kpi_tiles[kpi_figure],
 app/logic/chart_utils[chart_download_button, create_chart_caption, map_with_caption],
 app/logic/view_figures[DEFAULT_FILTERS, view_data, headline_figures, dataset_figures,
                        density_variables, density_defaults, indicator_values, value_summary],
 app/logic/view_charts[world_map, obstacles_chart, regional_chart, infrastructure_gauge,
                       finance_gauge, density_chart, fit_table]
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
   class = "overview-container",

   # Header Section
   fluidRow(
     column(12,
       tags$div(
         class = "page-header mb-4",
         h2(
           icon("globe"),
           "Global Business Environment Overview",
           class = "text-primary-teal"
         ),
         tags$p(class = "lead text-muted", uiOutput(ns("lead"), inline = TRUE))
       )
     )
   ),

   # KPI Value Boxes
   fluidRow(
     class = "mb-4",
     column(3, uiOutput(ns("kpi_countries"))),
     column(3, uiOutput(ns("kpi_firms"))),
     column(3, uiOutput(ns("kpi_years"))),
     column(3, uiOutput(ns("kpi_indicators"))),
     column(12, uiOutput(ns("kpi_scope")))
   ),


   # Main Content - Map on its own row
   fluidRow(
     class = "mb-4",
     column(12,
       card(
         card_header(icon("map-marked-alt"), "Business Environment Map"),
         card_body(
          selectInput(
            ns("map_indicator"),
            "Select Indicator:",
            choices = c(
              "Power Outages (per month)" = "power_outages_per_month",
              "Access to Credit (%)" = "firms_with_credit_line_pct",
              "Bribery Incidence (%)" = "bribery_incidence_pct",
              "Capacity Utilization (%)" = "capacity_utilization_pct"
            ),
            width = "300px"
          ),
          map_with_caption(
            ns, "world_map", height = "450px", title = "Business Environment by Country",
            description = paste(
              "Each circle is a surveyed country, sized and colored by the indicator chosen above:",
              "bigger, darker red circles mean higher values. Tap or click a circle to see its figure."
            )
          )
        )
      )
    )
  ),

   # Top Constraints and Regional Comparison - side by side
   fluidRow(
     class = "mb-4",
     column(6,
      card(
        card_header(icon("exclamation-triangle"), "Top Business Obstacles"),
        card_body(
          chart_with_download(
            ns, "obstacles_chart", height = "400px", title = "Top Business Constraints",
            description = paste(
              "Each bar is the share of firms that name this issue as a major obstacle, averaged",
              "over the countries in view. Longer bars mean more firms are held back by it."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(icon("chart-bar"), "Regional Comparison - Key Indicators"),
        card_body(
          chart_with_download(
            ns, "regional_comparison", height = "400px", title = "Regional Performance Comparison",
            description = paste(
              "For each region, three bars give its countries' average power outages per month,",
              "share of firms with a credit line (%) and bribery incidence (%). The units differ,",
              "so compare one color across regions rather than the bars with each other."
            )
          )
        )
      )
    )
  ),

   # Bottom Row - Quick Stats
   fluidRow(
     column(6,
       card(
        card_header(
          icon("bolt"),
          "Infrastructure Quality Index",
          class = "card-header-secondary"
        ),
        card_body(
          chart_with_download(
            ns, "infrastructure_gauge", height = "250px", title = "Infrastructure Index",
            description = paste(
              "A 0 to 100 score from the average power outages per month in the countries in view:",
              "each monthly outage takes 10 points off, so higher is better. The coral line marks 75."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(
          icon("university"),
          "Financial Access Index",
          class = "card-header-secondary"
        ),
        card_body(
          chart_with_download(
            ns, "finance_gauge", height = "250px", title = "Finance Access Index",
            description = paste(
              "The average share of firms with a bank loan or credit line in the countries in view,",
              "from 0 to 100%. The green line marks 50%; the bands run from low (red) to high (green)."
            )
          )
        )
      )
    )
  ),

  # Density Plots Section
  fluidRow(
    class = "mb-4 mt-4",
    column(12,
      h3(icon("chart-area"), "Distribution of Key Indicators", class = "text-primary-teal mb-3"),
      p(class = "text-muted", "Density plots showing the distribution of business environment metrics across countries. Use the arrows, dropdown, or auto-scroll to explore different indicators.")
    )
  ),

  fluidRow(
    class = "mb-4",
    # Distribution Plot 1 with navigation
    column(6,
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(icon("chart-area"), " Distribution Plot 1"),
          div(
            class = "d-flex align-items-center gap-2",
            actionButton(ns("auto_scroll_1"), label = NULL, icon = icon("play"),
                        class = "btn-sm btn-outline-primary", title = "Auto-scroll through indicators"),
            actionButton(ns("stop_scroll_1"), label = NULL, icon = icon("stop"),
                        class = "btn-sm btn-outline-secondary", title = "Stop auto-scroll", style = "display: none;")
          )
        ),
        card_body(
          div(
            class = "d-flex align-items-center gap-1 mb-3",
            actionButton(ns("prev_1"), label = NULL, icon = icon("chevron-left"),
                        class = "btn-sm btn-outline-secondary flex-shrink-0",
                        style = "width: 36px; padding: 0.25rem 0.5rem;",
                        title = "Previous indicator"),
            div(style = "flex: 1; min-width: 0;",
              selectInput(
                ns("density_var_1"),
                label = NULL,
                choices = NULL,
                width = "100%"
              )
            ),
            actionButton(ns("next_1"), label = NULL, icon = icon("chevron-right"),
                        class = "btn-sm btn-outline-secondary flex-shrink-0",
                        style = "width: 36px; padding: 0.25rem 0.5rem;",
                        title = "Next indicator")
          ),
          chart_with_download(
            ns, "density_plot_1", height = "320px",
            description = paste(
              "How the chosen indicator is spread across the countries in view: the curve is",
              "highest where most countries sit. The dashed red line marks the mean, the dotted",
              "blue line the median."
            )
          ),
          uiOutput(ns("density_stats_1")),
          tags$div(
            class = "mt-3",
            tags$h6(icon("table"), " Best Fit Distributions", class = "text-primary-teal"),
            uiOutput(ns("dist_fit_table_1"))
          )
        )
      )
    ),
    # Distribution Plot 2 with navigation
    column(6,
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span(icon("chart-area"), " Distribution Plot 2"),
          div(
            class = "d-flex align-items-center gap-2",
            actionButton(ns("auto_scroll_2"), label = NULL, icon = icon("play"),
                        class = "btn-sm btn-outline-primary", title = "Auto-scroll through indicators"),
            actionButton(ns("stop_scroll_2"), label = NULL, icon = icon("stop"),
                        class = "btn-sm btn-outline-secondary", title = "Stop auto-scroll", style = "display: none;")
          )
        ),
        card_body(
          div(
            class = "d-flex align-items-center gap-1 mb-3",
            actionButton(ns("prev_2"), label = NULL, icon = icon("chevron-left"),
                        class = "btn-sm btn-outline-secondary flex-shrink-0",
                        style = "width: 36px; padding: 0.25rem 0.5rem;",
                        title = "Previous indicator"),
            div(style = "flex: 1; min-width: 0;",
              selectInput(
                ns("density_var_2"),
                label = NULL,
                choices = NULL,
                width = "100%"
              )
            ),
            actionButton(ns("next_2"), label = NULL, icon = icon("chevron-right"),
                        class = "btn-sm btn-outline-secondary flex-shrink-0",
                        style = "width: 36px; padding: 0.25rem 0.5rem;",
                        title = "Next indicator")
          ),
          chart_with_download(
            ns, "density_plot_2", height = "320px",
            description = paste(
              "The same view for a second indicator, so two spreads can be compared side by side.",
              "The dashed red line marks the mean, the dotted blue line the median."
            )
          ),
          uiOutput(ns("density_stats_2")),
          tags$div(
            class = "mt-3",
            tags$h6(icon("table"), " Best Fit Distributions", class = "text-primary-teal"),
            uiOutput(ns("dist_fit_table_2"))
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
   ns <- session$ns

   # The filters both views share (the phone's Filters tab sets the same ones).
   filters <- reactive(if (!is.null(global_filters)) global_filters() else DEFAULT_FILTERS)

   # Country values for these filters, from the firms they keep (survey-weighted,
   # latest survey unless the Year filter says otherwise), with map coordinates:
   # the same rows the phone view shows (app/logic/view_figures.R).
   filtered_data <- reactive({
     req(wbes_data())
     view_data(wbes_data(), filters())
   })

   headline <- reactive({
     req(wbes_data())
     headline_figures(wbes_data(), filters(), filtered_data())
   })

   output$lead <- renderUI({
     req(wbes_data())
     d <- dataset_figures(wbes_data())
     paste0("Comprehensive benchmarking of business environments across ", d$economies,
            " economies using World Bank Enterprise Survey data")
   })

   # Headline figures: one definition each, the same in both views
   kpi_tile <- function(value, label, cls = "") {
     tags$div(class = paste("kpi-box", cls), kpi_figure(value), tags$div(class = "kpi-label", label))
   }

   output$kpi_countries <- renderUI({
     h <- headline()
     kpi_tile(h$economies, h$labels$economies)
   })

   output$kpi_firms <- renderUI({
     h <- headline()
     kpi_tile(h$firms, h$labels$firms, "kpi-box-info")
   })

   output$kpi_years <- renderUI({
     h <- headline()
     kpi_tile(h$years_text, h$labels$years, "kpi-box-success")
   })

   output$kpi_indicators <- renderUI({
     h <- headline()
     kpi_tile(h$indicators, h$labels$indicators, "kpi-box-warning")
   })

   # Which surveys are in view and, with the public data, why a figure can
   # differ from the full survey data (view_figures$mode_notes())
   output$kpi_scope <- renderUI({
     h <- headline()
     tagList(lapply(c(h$scope, h$notes), function(line) tags$p(class = "text-muted small mb-0", line)))
   })

   output$world_map <- renderLeaflet({
     req(filtered_data())
     world_map(filtered_data(), input$map_indicator)
   })

   output$obstacles_chart <- renderPlotly({
     req(filtered_data())
     obstacles_chart(filtered_data())
   })

   output$regional_comparison <- renderPlotly({
     req(filtered_data())
     regional_chart(filtered_data())
   })

   output$infrastructure_gauge <- renderPlotly({
     req(filtered_data())
     infrastructure_gauge(filtered_data())
   })

   output$finance_gauge <- renderPlotly({
     req(filtered_data())
     finance_gauge(filtered_data())
   })

   # ============================================================
   # Density Plots with Dynamic Variable Selection
   # ============================================================

   # Every indicator with a figure in view (the same list the phone offers)
   available_density_vars <- reactive({
     req(filtered_data())
     density_variables(filtered_data())
   })

   # Keep each chart's indicator while it is still in view
   observeEvent(available_density_vars(), {
     choices <- available_density_vars()
     if (length(choices) > 0) {
       defaults <- density_defaults(choices)
       keep <- function(current, default) if (!is.null(current) && current %in% choices) current else default
       updateSelectInput(session, "density_var_1", choices = choices,
                         selected = keep(isolate(input$density_var_1), defaults[1]))
       updateSelectInput(session, "density_var_2", choices = choices,
                         selected = keep(isolate(input$density_var_2), defaults[2]))
     }
   })

   # ============================================================
   # Auto-scroll and Navigation Controls for Density Plots
   # ============================================================

   # Reactive values to track auto-scroll state
   auto_scroll_active_1 <- reactiveVal(FALSE)
   auto_scroll_active_2 <- reactiveVal(FALSE)

   # Helper function to get next/previous index
   get_nav_index <- function(current, choices, direction = "next") {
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
   observeEvent(input$prev_1, {
     auto_scroll_active_1(FALSE)
     hide("stop_scroll_1")
     show("auto_scroll_1")
     choices <- available_density_vars()
     if (length(choices) > 0) {
       new_val <- get_nav_index(input$density_var_1, choices, "prev")
       updateSelectInput(session, "density_var_1", selected = new_val)
     }
   })

   observeEvent(input$next_1, {
     auto_scroll_active_1(FALSE)
     hide("stop_scroll_1")
     show("auto_scroll_1")
     choices <- available_density_vars()
     if (length(choices) > 0) {
       new_val <- get_nav_index(input$density_var_1, choices, "next")
       updateSelectInput(session, "density_var_1", selected = new_val)
     }
   })

   observeEvent(input$auto_scroll_1, {
     auto_scroll_active_1(TRUE)
     hide("auto_scroll_1")
     show("stop_scroll_1")
   })

   observeEvent(input$stop_scroll_1, {
     auto_scroll_active_1(FALSE)
     hide("stop_scroll_1")
     show("auto_scroll_1")
   })

   # Manual dropdown change stops auto-scroll for plot 1
   observeEvent(input$density_var_1, {
     # Only stop if it was a manual change (not from auto-scroll)
     # We detect this by checking if auto_scroll is active but the value changed externally
   }, ignoreInit = TRUE)

   # Auto-scroll observer for plot 1
   observe({
     if (auto_scroll_active_1()) {
       invalidateLater(4000)  # 4 seconds interval
       choices <- isolate(available_density_vars())
       if (length(choices) > 0) {
         current <- isolate(input$density_var_1)
         new_val <- get_nav_index(current, choices, "next")
         updateSelectInput(session, "density_var_1", selected = new_val)
       }
     }
   })

   # Plot 2 Navigation
   observeEvent(input$prev_2, {
     auto_scroll_active_2(FALSE)
     hide("stop_scroll_2")
     show("auto_scroll_2")
     choices <- available_density_vars()
     if (length(choices) > 0) {
       new_val <- get_nav_index(input$density_var_2, choices, "prev")
       updateSelectInput(session, "density_var_2", selected = new_val)
     }
   })

   observeEvent(input$next_2, {
     auto_scroll_active_2(FALSE)
     hide("stop_scroll_2")
     show("auto_scroll_2")
     choices <- available_density_vars()
     if (length(choices) > 0) {
       new_val <- get_nav_index(input$density_var_2, choices, "next")
       updateSelectInput(session, "density_var_2", selected = new_val)
     }
   })

   observeEvent(input$auto_scroll_2, {
     auto_scroll_active_2(TRUE)
     hide("auto_scroll_2")
     show("stop_scroll_2")
   })

   observeEvent(input$stop_scroll_2, {
     auto_scroll_active_2(FALSE)
     hide("stop_scroll_2")
     show("auto_scroll_2")
   })

   # Auto-scroll observer for plot 2
   observe({
     if (auto_scroll_active_2()) {
       invalidateLater(4000)  # 4 seconds interval
       choices <- isolate(available_density_vars())
       if (length(choices) > 0) {
         current <- isolate(input$density_var_2)
         new_val <- get_nav_index(current, choices, "next")
         updateSelectInput(session, "density_var_2", selected = new_val)
       }
     }
   })

   # Color palette for the density plots
   density_colors <- c("#1B6B5F", "#9c27b0", "#ff5722", "#2196f3")

   stats_line <- function(col) {
     st <- value_summary(indicator_values(filtered_data(), col))
     if (is.null(st)) return(NULL)
     tags$div(
       class = "small text-muted mt-2",
       tags$span(class = "me-3", tags$strong("N: "), st$n),
       tags$span(class = "me-3", tags$strong("Min: "), st$min),
       tags$span(class = "me-3", tags$strong("Max: "), st$max),
       tags$span(class = "me-3", tags$strong("SD: "), st$sd)
     )
   }

   output$density_plot_1 <- renderPlotly({
     req(filtered_data(), input$density_var_1)
     density_chart(filtered_data(), input$density_var_1, density_colors[1])
   })

   output$density_plot_2 <- renderPlotly({
     req(filtered_data(), input$density_var_2)
     density_chart(filtered_data(), input$density_var_2, density_colors[2])
   })

   output$density_stats_1 <- renderUI({
     req(filtered_data(), input$density_var_1)
     stats_line(input$density_var_1)
   })

   output$density_stats_2 <- renderUI({
     req(filtered_data(), input$density_var_2)
     stats_line(input$density_var_2)
   })

   # Distribution fits (app/logic/view_figures.R distribution_fits())
   output$dist_fit_table_1 <- renderUI({
     req(filtered_data(), input$density_var_1)
     fit_table(filtered_data(), input$density_var_1)
   })

   output$dist_fit_table_2 <- renderUI({
     req(filtered_data(), input$density_var_2)
     fit_table(filtered_data(), input$density_var_2)
   })
 })
}

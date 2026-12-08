# app/view/mod_finance_access.R
# Access to Finance Analysis Module

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h3, h4, p,
        fluidRow, column, selectInput, renderUI, uiOutput, observeEvent],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, add_trace, config],
  leaflet[leafletOutput, renderLeaflet],
  dplyr[filter, arrange, mutate, group_by, summarise, coalesce],
  tidyr[pivot_wider],
  stats[setNames],
  utils[head],
  utils[write.csv],
  app/logic/shared_filters[apply_common_filters],
  app/logic/data_artifacts[is_aggregated, withheld_note],
  app/logic/country_data[country_values, firm_rows, with_coordinates],
  app/logic/firm_aggregates[group_means],
  app/logic/custom_regions[filter_by_region],
  app/logic/wbes_map[create_wbes_map, get_country_coordinates],
  app/logic/chart_utils[chart_download_button, create_chart_caption, map_with_caption],
  app/logic/survey_charts[loan_reasons_chart, loan_decision_chart]
)

# Indicators the page averages per country
FINANCE_INDICATORS <- c(
  "firms_with_bank_account_pct", "firms_with_credit_line_pct", "collateral_required_pct",
  "loan_rejection_rate_pct", "finance_obstacle_pct", "supplier_credit_wc_pct",
  "no_loan_needed_pct", "loan_terms_deterred_pct", "days_to_loan_decision"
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
    class = "finance-container",
    
    fluidRow(
      column(12,
        tags$div(
          class = "page-header mb-4",
          h2(icon("university"), "Access to Finance Analysis", class = "text-primary-teal"),
          p(class = "lead text-muted",
            "Analyze financial inclusion, credit access, and financing constraints across economies")
        )
      )
    ),
    
    # KPI Row
    fluidRow(
      class = "mb-4",
      column(3, uiOutput(ns("kpi_bank_account"))),
      column(3, uiOutput(ns("kpi_credit_line"))),
      column(3, uiOutput(ns("kpi_collateral"))),
      column(3, uiOutput(ns("kpi_rejection")))
    ),

    # Geographic Map
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_header(icon("map-marked-alt"), "Geographic Distribution of Finance Access"),
          card_body(
            fluidRow(
              column(4,
                selectInput(
                  ns("map_indicator"),
                  "Map Indicator",
                  choices = c(
                    "Credit Access" = "firms_with_credit_line_pct",
                    "Bank Account" = "firms_with_bank_account_pct",
                    "Loan Rejection Rate" = "loan_rejection_rate_pct",
                    "Collateral Required" = "collateral_required_pct"
                  ),
                  selected = "firms_with_credit_line_pct"
                )
              )
            ),
            map_with_caption(
              ns, "finance_map", height = "400px", title = "Finance Access Indicators by Country",
              description = paste(
                "Each circle is a country in view, sized and shaded by the Map Indicator: credit",
                "access, bank account, loan rejection or collateral required. Bigger, darker blue",
                "circles mean higher values."
              )
            )
          )
        )
      )
    ),

    # Filters
    # Tab-specific filter: Gender/Ownership (Region, Sector, Size are in sidebar)
    fluidRow(
      class = "mb-4",
      column(12,
        card(
          card_body(
            class = "py-2",
            fluidRow(
              column(3,
                selectInput(ns("gender"), "Ownership",
                  choices = c("All" = "all", "Female-Owned" = "female",
                              "Male-Owned" = "male"))
              )
            )
          )
        )
      )
    ),
    
    # Main Charts
    fluidRow(
      class = "mb-4",
      column(6,
      card(
        card_header(icon("credit-card"), "Financial Products Access by Region"),
        card_body(
          chart_with_download(
            ns, "finance_by_region", height = "400px",
            title = "Financial Products Access by Region",
            description = paste(
              "For each region, two bars give the share of firms with a checking or savings",
              "account and with a bank loan or line of credit, averaged over its countries in view."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(icon("chart-pie"), "Access to Finance as an Obstacle"),
        card_body(
          chart_with_download(
            ns, "finance_obstacle_share", height = "400px",
            title = "Access to Finance as an Obstacle",
            description = paste(
              "The red slice is the average share of firms, over the countries in view, that",
              "call access to finance a major or very severe obstacle. Why firms did not apply",
              "for a loan is shown further down the page."
            )
          )
        )
      )
    )
  ),

    # Credit-line access by country
    fluidRow(
      class = "mb-4",
      column(8,
      card(
        card_header(icon("chart-bar"), "Credit-Line Access by Country"),
        card_body(
          chart_with_download(
            ns, "sme_finance_gap", height = "400px", title = "Credit-Line Access by Country",
            description = paste(
              "Each bar is one of the twelve countries with the highest share of firms holding a",
              "bank loan or line of credit, under the current filters and Ownership choice. Longer",
              "bars mean wider access."
            )
          )
        )
      )
    ),
    column(4,
      card(
        card_header(icon("venus"), "Gender Gap in Finance Access"),
        card_body(
          chart_with_download(
            ns, "gender_gap", height = "400px", title = "Gender Gap in Finance Access",
            description = paste(
              "Paired bars give the share of firms with a credit line among those with a female",
              "owner (coral) and without one (teal), in the twelve countries where that gap is",
              "widest. Leave Ownership on All to see both."
            )
          ),
          uiOutput(ns("withheld_note"))
        )
      )
    )
  ),

    # Collateral Analysis
    fluidRow(
      class = "mb-4",
      column(6,
      card(
        card_header(icon("landmark"), "Collateral Requirements"),
        card_body(
          chart_with_download(
            ns, "collateral_chart", height = "350px", title = "Collateral Requirements by Country",
            description = paste(
              "Ten countries in view where lenders ask for the most collateral, each bar an",
              "average % of the loan's value. Colors move from green for lower requirements to red",
              "for higher ones."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(icon("handshake"), "Supplier Credit for Working Capital"),
        card_body(
          chart_with_download(
            ns, "supplier_credit_by_region", height = "350px",
            title = "Supplier Credit for Working Capital by Region",
            description = paste(
              "Bars give the share of firms that pay for working capital with credit from",
              "suppliers or customers, averaged over each region's countries in view, highest first."
            )
          )
        )
      )
    )
  ),

    # Why firms did not apply, and how long a decision takes (fin20, fin26, fin27)
    fluidRow(
      class = "mb-4",
      column(6,
      card(
        card_header(icon("question-circle"), "Why Firms Did Not Apply for a Loan"),
        card_body(
          chart_with_download(
            ns, "loan_reasons", height = "350px", title = "Why Firms Did Not Apply for a Loan",
            description = paste(
              "Two shares of all firms, averaged over the countries in view: firms that did not",
              "apply because they had enough capital, and firms put off by complex procedures,",
              "unfavourable interest rates or high collateral."
            )
          )
        )
      )
    ),
    column(6,
      card(
        card_header(icon("hourglass-half"), "Days to a Loan Decision"),
        card_body(
          chart_with_download(
            ns, "loan_decision_days", height = "350px", title = "Days to a Loan Decision",
            description = paste(
              "Average days from a loan application to the lender's decision, for the 20 countries",
              "in view with the longest waits. Asked in surveys from 2023 onwards; a country needs",
              "at least 30 applicants who answered."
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

    sidebar <- reactive(if (!is.null(global_filters)) global_filters() else NULL)

    # Firm rows for the sidebar filters (each country's latest survey unless the
    # Year filter says otherwise) and the page's Ownership choice.
    filtered_data <- reactive({
      req(wbes_data())
      data <- firm_rows(wbes_data(), sidebar())
      if (is.null(data) || nrow(data) == 0) return(NULL)

      if (!is.null(input$gender) && input$gender != "all" && !is.na(input$gender)) {
        if (input$gender == "female") {
          data <- data |> filter(!is.na(female_ownership) & female_ownership == TRUE)
        } else if (input$gender == "male") {
          data <- data |> filter(!is.na(female_ownership) & female_ownership == FALSE)
        }
      }

      data
    })

    # One row per country: survey-weighted means over the firms above. Every
    # chart and KPI on the page averages these, so each country counts once.
    country_data <- reactive({
      req(filtered_data())
      group_means(filtered_data(), "country", FINANCE_INDICATORS, carry = "region")
    })

    # Public data: the ownership split (and any sector/size selection) cannot
    # include firms whose groups were too small to publish by that attribute.
    output$withheld_note <- renderUI({
      req(wbes_data())
      if (!is_aggregated(wbes_data())) return(NULL)
      filters <- if (!is.null(global_filters)) global_filters() else list()
      active <- function(x) !is.null(x) && length(x) > 0 && !all(x %in% c("all", "", NA))
      # The ownership split (and the page's ownership selector) always applies;
      # sector and size only through the global filters.
      dims <- c("female_ownership",
                if (active(filters$sector)) "sector",
                if (active(filters$firm_size)) "firm_size")
      scope <- apply_common_filters(
        wbes_data()$processed,
        region_value = filters$region, income_value = filters$income,
        year_value = filters$year, custom_regions = filters$custom_regions,
        filter_by_region_fn = filter_by_region
      )
      note <- withheld_note(scope, dims)
      if (is.null(note)) return(NULL)
      tags$p(class = "text-muted small mb-0", icon("info-circle"), " ", note)
    })

    # Interactive Map: country values for the sidebar filters
    output$finance_map <- renderLeaflet({
      req(wbes_data(), input$map_indicator)
      d <- with_coordinates(country_values(wbes_data(), sidebar()), wbes_data())
      coords <- get_country_coordinates(wbes_data())

      # Get readable label from indicator code
      indicator_label <- switch(input$map_indicator,
        "firms_with_credit_line_pct" = "Credit Access (%)",
        "firms_with_bank_account_pct" = "Bank Account (%)",
        "loan_rejection_rate_pct" = "Loan Rejection Rate (%)",
        "collateral_required_pct" = "Collateral Required (%)",
        gsub("_", " ", tools::toTitleCase(input$map_indicator))
      )

      create_wbes_map(
        data = d,
        coordinates = coords,
        indicator_col = input$map_indicator,
        indicator_label = indicator_label,
        color_palette = "Blues"
      )
    })

    # KPIs: average over the countries in view of each country's weighted share.
    # fin15 bank account, fin14 loan or credit line, fin10 collateral (% of the
    # loan's value), fin21 recent loan application rejected.
    kpi_value <- function(col, digits = 1) {
      d <- country_data()
      if (is.null(d) || !col %in% names(d)) return("N/A")
      val <- mean(d[[col]], na.rm = TRUE)
      if (is.nan(val) || is.na(val)) "N/A" else paste0(round(val, digits), "%")
    }

    output$kpi_bank_account <- renderUI({
      tags$div(class = "kpi-box",
        tags$div(class = "kpi-value", kpi_value("firms_with_bank_account_pct")),
        tags$div(class = "kpi-label", "Bank Account")
      )
    })

    output$kpi_credit_line <- renderUI({
      tags$div(class = "kpi-box kpi-box-coral",
        tags$div(class = "kpi-value", kpi_value("firms_with_credit_line_pct")),
        tags$div(class = "kpi-label", "Credit Access")
      )
    })

    output$kpi_collateral <- renderUI({
      tags$div(class = "kpi-box kpi-box-warning",
        tags$div(class = "kpi-value", kpi_value("collateral_required_pct", 0)),
        tags$div(class = "kpi-label", "Collateral Required")
      )
    })

    output$kpi_rejection <- renderUI({
      tags$div(class = "kpi-box kpi-box-success",
        tags$div(class = "kpi-value", kpi_value("loan_rejection_rate_pct")),
        tags$div(class = "kpi-label", "Rejection Rate")
      )
    })

    empty_chart <- function(text) {
      plot_ly() |>
        layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(
            text = text, xref = "paper", yref = "paper",
            x = 0.5, y = 0.5, showarrow = FALSE
          ),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    }

    # Finance by region: fin15 (checking or savings account) and fin14 (bank
    # loan or line of credit), averaged over each region's countries in view.
    output$finance_by_region <- renderPlotly({
      req(country_data())
      regional <- country_data() |>
        filter(!is.na(region)) |>
        group_by(region) |>
        summarise(
          bank_account = mean(firms_with_bank_account_pct, na.rm = TRUE),
          credit_line = mean(firms_with_credit_line_pct, na.rm = TRUE),
          .groups = "drop"
        )

      if (nrow(regional) == 0) return(empty_chart("No regional data available"))

      plot_ly(regional) |>
        add_trace(x = ~region, y = ~bank_account, name = "Checking or Savings Account",
                  type = "bar", marker = list(color = "#1B6B5F"),
                  hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
        add_trace(x = ~region, y = ~credit_line, name = "Bank Loan or Line of Credit",
                  type = "bar", marker = list(color = "#F49B7A"),
                  hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
        layout(
          barmode = "group",
          xaxis = list(title = "", tickangle = -30),
          yaxis = list(title = "% of Firms", ticksuffix = "%"),
          legend = list(orientation = "h", y = -0.2),
          margin = list(b = 100),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Did not apply: no need (fin20) or put off by terms (fin26)
    output$loan_reasons <- renderPlotly({
      req(country_data())
      loan_reasons_chart(country_data())
    })

    # Days from application to decision (fin27, surveys from 2023)
    output$loan_decision_days <- renderPlotly({
      req(country_data())
      loan_decision_chart(country_data())
    })

    # Access to finance as an obstacle (fin16): how many firms name finance a
    # major or very severe obstacle. The reasons for not applying are in
    # loan_reasons (fin20, fin26).
    output$finance_obstacle_share <- renderPlotly({
      req(country_data())
      share <- mean(country_data()$finance_obstacle_pct, na.rm = TRUE)
      if (is.nan(share) || is.na(share)) {
        return(empty_chart("Access to finance as an obstacle was not collected for these firms"))
      }
      plot_ly(
        labels = c("Major or very severe obstacle", "Not a major obstacle"),
        values = c(share, 100 - share),
        type = "pie",
        hole = 0.4,
        sort = FALSE,
        marker = list(colors = c("#dc3545", "#1B6B5F")),
        textinfo = "label+percent",
        hovertemplate = "%{label}: %{value:.1f}% of firms<extra></extra>"
      ) |>
        layout(showlegend = FALSE, paper_bgcolor = "rgba(0,0,0,0)") |>
        config(displayModeBar = FALSE)
    })

    # Credit-line access: the twelve countries in view with the highest share
    output$sme_finance_gap <- renderPlotly({
      req(country_data())
      data <- country_data() |>
        filter(!is.na(firms_with_credit_line_pct)) |>
        arrange(desc(firms_with_credit_line_pct)) |>
        head(12) |>
        arrange(firms_with_credit_line_pct)  # ascending for horizontal bars

      if (nrow(data) == 0) return(empty_chart("No data available"))
      data$country <- factor(data$country, levels = unique(data$country))

      plot_ly(data) |>
        add_trace(y = ~country, x = ~firms_with_credit_line_pct,
                  name = "Firms with a line of credit", type = "bar", orientation = "h",
                  marker = list(color = "#1B6B5F"),
                  hovertemplate = "%{y}: %{x:.1f}%<extra></extra>") |>
        layout(
          xaxis = list(title = "% of firms with a line of credit", ticksuffix = "%"),
          yaxis = list(title = ""),
          showlegend = FALSE,
          margin = list(l = 100),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Gender gap: each country's weighted credit-line share among firms with and
    # without a woman among the owners (gend1).
    output$gender_gap <- renderPlotly({
      req(filtered_data())
      firm_data <- filtered_data()
      if (!all(c("female_ownership", "firms_with_credit_line_pct") %in% names(firm_data))) {
        return(empty_chart("Gender data not available"))
      }

      gender_data <- group_means(
        firm_data[!is.na(firm_data$female_ownership), , drop = FALSE],
        c("country", "female_ownership"), "firms_with_credit_line_pct"
      ) |>
        filter(!is.na(firms_with_credit_line_pct)) |>
        pivot_wider(
          id_cols = country,
          names_from = female_ownership,
          values_from = firms_with_credit_line_pct,
          names_prefix = "female_"
        )

      if (!all(c("female_FALSE", "female_TRUE") %in% names(gender_data))) {
        return(empty_chart("Gender disaggregated finance data not available"))
      }
      gender_data <- gender_data |>
        mutate(gap = female_FALSE - female_TRUE) |>  # positive: women-owned have less
        filter(!is.na(gap)) |>
        arrange(desc(gap)) |>
        head(12) |>
        arrange(gap)
      if (nrow(gender_data) == 0) {
        return(empty_chart("Gender disaggregated finance data not available"))
      }
      gender_data$country <- factor(gender_data$country, levels = unique(gender_data$country))

      plot_ly(gender_data) |>
        add_trace(y = ~country, x = ~female_TRUE,
                  name = "Female-Owned", type = "bar", orientation = "h",
                  marker = list(color = "#F49B7A")) |>
        add_trace(y = ~country, x = ~female_FALSE,
                  name = "Male-Owned", type = "bar", orientation = "h",
                  marker = list(color = "#1B6B5F")) |>
        layout(
          barmode = "group",
          xaxis = list(title = "% with Credit Access", ticksuffix = "%"),
          yaxis = list(title = ""),
          legend = list(orientation = "h", y = -0.15),
          margin = list(l = 100),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Collateral: value of collateral needed for a loan, % of the loan (fin10)
    output$collateral_chart <- renderPlotly({
      req(country_data())
      data <- country_data() |>
        filter(!is.na(collateral_required_pct)) |>
        arrange(desc(collateral_required_pct)) |>
        head(10) |>
        arrange(collateral_required_pct)

      if (nrow(data) == 0) return(empty_chart("No collateral data available"))
      data$country <- factor(data$country, levels = unique(data$country))

      plot_ly(data,
              y = ~country,
              x = ~collateral_required_pct,
              type = "bar",
              orientation = "h",
              marker = list(
                color = ~collateral_required_pct,
                colorscale = list(c(0, "#2E7D32"), c(0.5, "#F4A460"), c(1, "#dc3545"))
              ),
              hovertemplate = "%{y}: %{x:.0f}% of the loan's value<extra></extra>") |>
        layout(
          xaxis = list(title = "Collateral (% of Loan Value)", ticksuffix = "%"),
          yaxis = list(title = ""),
          margin = list(l = 100),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })

    # Supplier credit (fin22): % of firms using supplier or customer credit to
    # finance working capital, averaged over each region's countries in view.
    # (This chart once showed fin22 as "days to process a loan".)
    output$supplier_credit_by_region <- renderPlotly({
      req(country_data())
      time_data <- country_data() |>
        filter(!is.na(region) & !is.na(supplier_credit_wc_pct)) |>
        group_by(region) |>
        summarise(share = mean(supplier_credit_wc_pct), .groups = "drop") |>
        arrange(desc(share))

      if (nrow(time_data) == 0) return(empty_chart("No supplier credit data available"))
      time_data$region <- factor(time_data$region, levels = time_data$region)

      plot_ly(time_data,
              x = ~region,
              y = ~share,
              type = "bar",
              marker = list(color = "#1B6B5F"),
              hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
        layout(
          xaxis = list(title = "Region", tickangle = -30),
          yaxis = list(title = "% of Firms", ticksuffix = "%"),
          margin = list(b = 100),
          paper_bgcolor = "rgba(0,0,0,0)"
        ) |>
        config(displayModeBar = FALSE)
    })
  })
}

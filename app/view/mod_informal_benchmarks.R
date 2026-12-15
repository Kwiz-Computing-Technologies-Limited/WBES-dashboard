# app/view/mod_informal_benchmarks.R
# Informal sector: one figure across the surveyed cities (or the surveys, each
# its cities together), with 95% confidence intervals and each survey's year.
# Breakdowns: activity, owner's gender and size band. Cities are compared with
# cities; no figure stands for a country, and none is mixed with formal data.

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p,
        fluidRow, column, selectInput, radioButtons, observeEvent, updateSelectInput],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, config],
  stats[setNames],
  app/logic/chart_utils[chart_download_button, create_chart_caption],
  app/logic/survey_charts[empty_chart],
  app/logic/informal_data[INFORMAL_INDICATORS, ALL_CITIES],
  app/logic/informal_places[city_label],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view]
)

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

GROUPS <- list(
  all = c("All businesses"),
  activity = c("Makes goods", "Resells goods", "Provides services"),
  owner_gender = c("Woman owner", "Man owner"),
  size_band = c("1 person", "2 people", "3 to 4 people", "5 or more people")
)

#' @export
ui <- function(id) {
  ns <- NS(id)
  m <- INFORMAL_INDICATORS
  tags$div(
    class = "informal-benchmarks-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("chart-bar"), "Informal Sector: Benchmarks", class = "text-primary-teal"),
      p(class = "text-muted",
        "One figure across the surveyed cities, or across the surveys with each survey's cities",
        "together. Every label carries its survey year; surveys are years apart. Whiskers show",
        "95% confidence intervals; pale bars rest on a small effective sample.")
    ))),
    fluidRow(
      class = "mb-3",
      column(4, selectInput(ns("indicator"), "Figure",
                            choices = setNames(m$indicator, paste0(m$label, " (", m$domain, ")")),
                            selected = "mobile_money")),
      column(2, radioButtons(ns("level"), "Compare", choices = c("Cities" = "city", "Surveys" = "survey"),
                             selected = "city")),
      column(3, selectInput(ns("group_type"), "Businesses",
                            choices = c("All" = "all", "By activity" = "activity",
                                        "By owner's gender" = "owner_gender", "By size" = "size_band"))),
      column(3, selectInput(ns("group"), "Group", choices = c("All businesses" = "All businesses")))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("chart-bar"), "Cities and Surveys Compared"),
        card_body(chart_with_download(
          ns, "bench", height = "900px", title = "Cities and Surveys Compared",
          description = paste(
            "Each bar is a surveyed city (or a survey's cities together) for the figure and group",
            "picked, highest at the top, with its 95% confidence interval; pale bars rest on a small",
            "effective sample. Bars are missing where the survey did not ask."
          )
        ))
      ))
    )
  )
}

#' @export
server <- function(id, wbes_data, global_filters = NULL) {
  moduleServer(id, function(input, output, session) {
    tables <- reactive({
      req(wbes_data())
      informal_tables(wbes_data())
    })
    surveys <- reactive({
      req(tables())
      informal_surveys_in_view(tables(), if (!is.null(global_filters)) global_filters() else NULL)
    })
    observeEvent(input$group_type, {
      g <- GROUPS[[input$group_type]]
      updateSelectInput(session, "group", choices = setNames(g, g), selected = g[1])
    })

    output$bench <- renderPlotly({
      req(tables(), surveys(), input$indicator, input$group_type, input$group)
      e <- tables()$estimates
      s <- surveys()
      e <- e[e$indicator == input$indicator & e$group_type == input$group_type &
               e$group == input$group & e$survey %in% s$survey & !is.na(e$est), , drop = FALSE]
      e <- if (input$level == "city") e[e$city != ALL_CITIES, , drop = FALSE] else e[e$city == ALL_CITIES, , drop = FALSE]
      if (nrow(e) == 0) return(empty_chart("No published figures for this choice"))
      lab <- s$survey_label[match(e$survey, s$survey)]
      e$name <- if (input$level == "city") paste0(city_label(e$city), " (", lab, ")") else lab
      e <- e[order(e$est), ]
      e$name <- factor(e$name, levels = unique(e$name))
      meta <- INFORMAL_INDICATORS[INFORMAL_INDICATORS$indicator == input$indicator, ]
      pct <- meta$stat == "pct"
      plot_ly(e, y = ~name, x = ~est, type = "bar", orientation = "h",
              marker = list(color = ifelse(e$status == "low precision", "#F2C4B6", "#E07A5F")),
              error_x = if (pct) list(type = "data", symmetric = FALSE, array = e$ci_hi - e$est,
                                      arrayminus = e$est - e$ci_lo, color = "#555555",
                                      thickness = 1.2, width = 3),
              customdata = paste0(e$status, "; answered by ", format(e$n, big.mark = ","), " businesses"),
              hovertemplate = paste0("%{y}: %{x:.1f}", if (pct) "%" else "", "<br>%{customdata}<extra></extra>")) |>
        layout(xaxis = list(title = meta$label, ticksuffix = if (pct) "%" else ""),
               yaxis = list(title = "", automargin = TRUE, tickfont = list(size = 10)),
               paper_bgcolor = "rgba(0,0,0,0)") |>
        config(displayModeBar = FALSE)
    })
  })
}

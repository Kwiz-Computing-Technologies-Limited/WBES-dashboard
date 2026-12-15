# app/view/mod_informal_overview.R
# Informal sector: overview of the World Bank's Informal Sector Enterprise Surveys.
#
# Who the surveys cover, where and when, and a few headline figures. Every
# figure is for informal businesses in the surveyed cities, never a country,
# and nothing here is mixed with the formal Enterprise Surveys.

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p, strong, tagList,
        fluidRow, column, selectInput, renderUI, uiOutput],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly],
  leaflet[leafletOutput, renderLeaflet],
  DT[DTOutput, renderDT, datatable, formatRound],
  app/logic/chart_utils[chart_download_button, create_chart_caption, map_with_caption],
  app/logic/informal_data[INFORMAL_INDICATORS],
  app/logic/kpi_tiles[kpi_figure],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, informal_survey_bars,
                            informal_city_map, informal_headline],
  app/logic/view_figures[informal_coverage]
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

HEADLINES <- c("one_person", "home_based", "female_owner", "bank_account", "mobile_money", "has_loan")

#' @export
ui <- function(id) {
  ns <- NS(id)
  pct_choices <- INFORMAL_INDICATORS[INFORMAL_INDICATORS$stat == "pct", ]
  tags$div(
    class = "informal-overview-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("store"), "Informal Sector: Overview", class = "text-primary-teal"),
      p(class = "text-muted",
        "The World Bank's Informal Sector Enterprise Surveys interview unregistered businesses",
        "in named cities. Their figures describe those cities' informal businesses, not a",
        "country, and they are never added to or averaged with the formal Enterprise Surveys",
        "on the other pages. The sidebar's Region, Income Group and Survey Year filters apply",
        "here (Latest Year keeps each economy's most recent survey); Sector and Firm Size",
        "belong to the formal surveys and are greyed out on these pages.")
    ))),
    fluidRow(class = "mb-4", column(12, uiOutput(ns("tiles")))),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("map-marked-alt"), "Where the Surveys Were Done"),
        card_body(map_with_caption(
          ns, "city_map", height = "430px", title = "Surveyed Cities",
          description = paste(
            "Each circle is a surveyed city, sized by the estimated number of informal businesses",
            "there (the sum of the survey weights). Click a circle for the survey, its interviews",
            "and the estimate."
          )
        ))
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("table"), "The Surveys"),
        card_body(
          fillable = FALSE,
          DTOutput(ns("survey_table")),
          tags$p(class = "text-muted small mt-2",
                 "Weight: wweak counts all refusals as informal (the World Bank's choice since",
                 "May 2025); wmedian, the only weight in the two earliest surveys, counts refusals",
                 "without a sign or permit. Estimated businesses: the sum of the weights.")
        )
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("chart-bar"), "One Figure, Survey by Survey"),
        card_body(
          fluidRow(column(6, selectInput(
            ns("indicator"), "Figure",
            choices = stats::setNames(pct_choices$indicator, pct_choices$label),
            selected = "bank_account"
          ))),
          chart_with_download(
            ns, "survey_bars", height = "520px", title = "Survey by Survey",
            description = paste(
              "Each bar is one survey's surveyed cities taken together, with its 95% confidence",
              "interval; pale bars rest on a small effective sample. Surveys are years apart, so",
              "read differences with care."
            )
          )
        )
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

    output$tiles <- renderUI({
      req(surveys())
      s <- surveys()
      tile <- function(value, label, cls = "") {
        column(2, tags$div(class = paste("kpi-box", cls),
                           kpi_figure(value),
                           tags$div(class = "kpi-label", label)))
      }
      # The same coverage figures the phone view gives (app/logic/view_figures.R)
      cov <- informal_coverage(s, tables()$cities)
      head <- lapply(HEADLINES, function(i) informal_headline(tables(), s, i))
      lab <- c(one_person = "One person working", home_based = "Run from home",
               female_owner = "Owner is a woman", bank_account = "Bank account",
               mobile_money = "Mobile money", has_loan = "Has a loan")
      tagList(
        fluidRow(
          tile(cov$surveys, "Surveys in view"),
          tile(cov$economies, "Economies", "kpi-box-coral"),
          tile(cov$city_surveys, "City surveys", "kpi-box-warning"),
          tile(cov$interviews, "Interviews", "kpi-box-success"),
          tile(cov$businesses, "Estimated businesses"),
          tile(cov$median_year, "Median survey year", "kpi-box-coral")
        ),
        tags$p(class = "text-muted small mt-3 mb-1",
               "Typical survey (the median of the surveys in view, each its cities combined):"),
        fluidRow(lapply(seq_along(HEADLINES), function(k) {
          h <- head[[k]]
          tile(if (is.na(h$value)) "n.a." else paste0(round(h$value), "%"),
               paste0(lab[[HEADLINES[k]]], " (", h$surveys, " surveys)"))
        }))
      )
    })

    output$city_map <- renderLeaflet({
      req(tables(), surveys())
      informal_city_map(tables(), surveys())
    })

    output$survey_table <- renderDT({
      req(surveys())
      s <- surveys()
      s <- s[order(s$year, s$economy), c("survey_label", "region", "fieldwork", "cities",
                                         "interviews", "weight", "est_businesses")]
      names(s) <- c("Survey", "Region", "Fieldwork", "Cities", "Interviews", "Weight",
                    "Estimated businesses")
      datatable(s, rownames = FALSE, fillContainer = FALSE,
                options = list(pageLength = 25, dom = "t", autoWidth = FALSE))
    })

    output$survey_bars <- renderPlotly({
      req(tables(), surveys(), input$indicator)
      informal_survey_bars(tables(), surveys(), input$indicator)
    })
  })
}

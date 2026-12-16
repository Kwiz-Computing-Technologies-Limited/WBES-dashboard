# app/view/mod_informal_city.R
# Informal sector: the profile of one surveyed city (or a survey's cities
# together). Five panels: the owner, the business, money, infrastructure, and
# registration. Each share carries its 95% confidence interval; figures resting
# on a small effective sample are pale and say so. Every figure is shown,
# however few businesses answered.

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p, tagList,
        fluidRow, column, selectInput, renderUI, uiOutput, observeEvent, updateSelectInput],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly],
  app/logic/chart_utils[chart_download_button, create_chart_caption],
  app/logic/informal_data[ALL_CITIES, INFORMAL_INDICATORS],
  app/logic/informal_places[city_label],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, survey_choices,
                            city_choices, informal_values, informal_bars]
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

pct_of <- function(domain, drop = character(0)) {
  m <- INFORMAL_INDICATORS
  setdiff(m$indicator[m$domain == domain & m$stat == "pct"], drop)
}

#' @export
ui <- function(id) {
  ns <- NS(id)
  tags$div(
    class = "informal-city-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("city"), "Informal Sector: City Profile", class = "text-primary-teal"),
      p(class = "text-muted",
        "Informal businesses in one surveyed city, or in a survey's cities together. These are",
        "not national figures. Whiskers show 95% confidence intervals; pale bars rest on a small",
        "effective sample, and every figure is shown however few businesses answered.")
    ))),
    fluidRow(
      class = "mb-3",
      column(4, selectInput(ns("survey"), "Survey", choices = c("Loading" = ""))),
      column(4, selectInput(ns("city"), "City", choices = c("All surveyed cities" = ALL_CITIES))),
      column(4, uiOutput(ns("facts")))
    ),
    fluidRow(class = "mb-4", column(12, uiOutput(ns("medians")))),
    fluidRow(
      class = "mb-4",
      column(6, card(card_header(icon("user"), "The Owner"), card_body(chart_with_download(
        ns, "owner", height = "380px", title = "The Owner",
        description = paste(
          "Shares of businesses whose owner is a woman, had no schooling or finished senior",
          "secondary school, started out of necessity or to build a business, used own funds,",
          "and has or once had a wage job with a contract."
        )
      )))),
      column(6, card(card_header(icon("store"), "The Business"), card_body(chart_with_download(
        ns, "business", height = "380px", title = "The Business",
        description = paste(
          "How the businesses work: people working, premises (home, fixed site, stall or",
          "none), what they do, records and budgets kept, and whether they made a profit last",
          "month. Each bar is a share of businesses."
        )
      ))))
    ),
    fluidRow(
      class = "mb-4",
      column(6, card(card_header(icon("wallet"), "Money"), card_body(chart_with_download(
        ns, "money", height = "380px", title = "Money",
        description = paste(
          "Bank accounts, mobile money, loans and loan applications, credit from suppliers and",
          "to customers, and equipment bought. Shares of all businesses; the Finance page breaks",
          "down why businesses did not borrow."
        )
      )))),
      column(6, card(card_header(icon("bolt"), "Infrastructure"), card_body(chart_with_download(
        ns, "infrastructure", height = "380px", title = "Infrastructure",
        description = paste(
          "Need for and use of electricity and water, last month's outages and water shortages",
          "(among businesses on the grid or using water), and mobile phones and computers."
        )
      ))))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(card_header(icon("id-badge"), "Registration"), card_body(chart_with_download(
        ns, "registration", height = "420px", title = "Registration",
        description = paste(
          "Why businesses are not registered and what registering would bring, how their prices",
          "compare with registered businesses', and whether they must give gifts or bribes to",
          "stay in business. Not every survey asked these."
        )
      ))))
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

    observeEvent(surveys(), {
      choices <- survey_choices(surveys())
      keep <- if (!is.null(input$survey) && input$survey %in% choices) input$survey else unname(choices[1])
      updateSelectInput(session, "survey", choices = choices, selected = keep)
    })
    observeEvent(input$survey, {
      updateSelectInput(session, "city", choices = city_choices(tables(), input$survey),
                        selected = ALL_CITIES)
    })

    values <- reactive({
      req(tables(), input$survey, input$city)
      informal_values(tables(), input$survey, input$city)
    })

    output$facts <- renderUI({
      req(tables(), input$survey)
      s <- tables()$surveys[tables()$surveys$survey == input$survey, ]
      if (nrow(s) == 0) return(NULL)
      cty <- tables()$cities
      cty <- if (input$city == ALL_CITIES) cty[cty$survey == input$survey, ] else
        cty[cty$survey == input$survey & cty$city == input$city, ]
      tags$div(class = "small text-muted pt-4",
               sprintf("%s: %s interviews, about %s informal businesses; fieldwork %s; weight %s.",
                       if (input$city == ALL_CITIES) "All surveyed cities" else city_label(input$city),
                       format(sum(cty$interviews), big.mark = ","),
                       format(round(sum(cty$est_businesses), -2), big.mark = ","),
                       s$fieldwork, s$weight))
    })

    output$medians <- renderUI({
      req(values())
      v <- values()
      v <- v[v$stat == "median", ]
      fluidRow(lapply(seq_len(nrow(v)), function(i) {
        val <- if (is.na(v$est[i])) "n.a." else format(round(v$est[i], 1))
        column(2, tags$div(class = "kpi-box", tags$div(class = "kpi-value", val),
                           tags$div(class = "kpi-label", v$label[i])))
      }))
    })

    bars <- function(domain, drop = character(0)) {
      v <- values()
      informal_bars(v[v$indicator %in% pct_of(domain, drop), , drop = FALSE])
    }
    output$owner <- renderPlotly({ req(values()); bars("owner") })
    output$business <- renderPlotly({ req(values()); bars("business") })
    output$money <- renderPlotly({
      req(values())
      bars("money", c(grep("^why_|^mm_|^daytoday_", INFORMAL_INDICATORS$indicator, value = TRUE),
                      "no_loan_needed", "loan_terms_deterred"))
    })
    output$infrastructure <- renderPlotly({ req(values()); bars("infrastructure") })
    output$registration <- renderPlotly({ req(values()); bars("registration") })
  })
}

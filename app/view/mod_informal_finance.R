# app/view/mod_informal_finance.R
# Informal sector: finance and mobile money. Accounts, loans and applications,
# why businesses did not borrow, where day-to-day money comes from, and what
# mobile money is used for. Every figure is for informal businesses in the
# surveyed cities; none is mixed with the formal surveys.

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p,
        fluidRow, column, selectInput, observeEvent, updateSelectInput],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly],
  stats[setNames],
  app/logic/chart_utils[chart_download_button, create_chart_caption],
  app/logic/informal_data[ALL_CITIES, INFORMAL_INDICATORS],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, survey_choices, city_choices,
                            informal_values, informal_bars, informal_survey_bars, loan_reasons_stack]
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

ACROSS <- c("bank_account", "mobile_money", "has_loan", "applied_loan", "no_loan_needed",
            "loan_terms_deterred", "daytoday_banks", "daytoday_microfinance",
            "daytoday_moneylenders", "daytoday_friends", "inputs_on_credit", "sold_on_credit")

#' @export
ui <- function(id) {
  ns <- NS(id)
  m <- INFORMAL_INDICATORS
  tags$div(
    class = "informal-finance-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("wallet"), "Informal Sector: Finance and Mobile Money", class = "text-primary-teal"),
      p(class = "text-muted",
        "How informal businesses in the surveyed cities bank, borrow and pay. Whiskers show 95%",
        "confidence intervals; pale bars rest on a small effective sample.")
    ))),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("chart-bar"), "Across the Surveys"),
        card_body(
          fluidRow(column(6, selectInput(ns("indicator"), "Figure",
                                         choices = setNames(ACROSS, m$label[match(ACROSS, m$indicator)]),
                                         selected = "bank_account"))),
          chart_with_download(
            ns, "across", height = "520px", title = "Finance Across the Surveys",
            description = paste(
              "Each bar is one survey's surveyed cities taken together, with its 95% confidence",
              "interval, for the figure picked above. Shares of all informal businesses."
            )
          )
        )
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("question-circle"), "Why Businesses Did Not Apply for a Loan"),
        card_body(chart_with_download(
          ns, "loan_reasons", height = "520px", title = "Why Businesses Did Not Apply for a Loan",
          description = paste(
            "The main reason given by businesses that did not apply for a loan in the last year,",
            "survey by survey (cities combined); each bar adds to 100%. Only informal businesses",
            "can answer that they expect a refusal because they are not registered."
          )
        ))
      ))
    ),
    fluidRow(
      class = "mb-3",
      column(4, selectInput(ns("survey"), "Survey", choices = c("Loading" = ""))),
      column(4, selectInput(ns("city"), "City", choices = c("All surveyed cities" = ALL_CITIES)))
    ),
    fluidRow(
      class = "mb-4",
      column(6, card(card_header(icon("coins"), "Money for Day-to-Day Operations"), card_body(
        chart_with_download(
          ns, "daytoday", height = "330px", title = "Money for Day-to-Day Operations",
          description = paste(
            "Shares of businesses in the survey and city picked that use banks, microfinance,",
            "moneylenders or friends and relatives to pay for day-to-day operations, buy inputs",
            "on credit, or sell on credit."
          )
        )
      ))),
      column(6, card(card_header(icon("mobile-alt"), "What Mobile Money Is Used For"), card_body(
        chart_with_download(
          ns, "mobile_uses", height = "330px", title = "What Mobile Money Is Used For",
          description = paste(
            "Among businesses in the survey and city picked that use mobile money: the shares",
            "that pay suppliers, save, pay bills, receive customer payments, repay loans or pay",
            "workers with it. Not every survey asked."
          )
        )
      )))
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

    output$across <- renderPlotly({
      req(tables(), surveys(), input$indicator)
      informal_survey_bars(tables(), surveys(), input$indicator)
    })
    output$loan_reasons <- renderPlotly({
      req(tables(), surveys())
      loan_reasons_stack(tables(), surveys())
    })
    output$daytoday <- renderPlotly({
      req(tables(), input$survey, input$city)
      informal_bars(informal_values(tables(), input$survey, input$city,
                                    c("daytoday_banks", "daytoday_microfinance", "daytoday_moneylenders",
                                      "daytoday_friends", "inputs_on_credit", "sold_on_credit")))
    })
    output$mobile_uses <- renderPlotly({
      req(tables(), input$survey, input$city)
      informal_bars(informal_values(tables(), input$survey, input$city,
                                    grep("^mm_", INFORMAL_INDICATORS$indicator, value = TRUE)),
                    empty = "Mobile money uses were not asked in this survey")
    })
  })
}

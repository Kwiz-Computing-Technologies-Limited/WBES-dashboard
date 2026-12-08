# app/view/mod_informal_why.R
# Informal sector: why businesses stay informal. Reasons for not registering,
# what registering would bring, how prices compare with registered businesses,
# and bribes paid to stay in business. Survey by survey, each its surveyed
# cities together; asked in about half the surveys.

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p, fluidRow, column],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly, plot_ly, layout, config],
  app/logic/chart_utils[chart_download_button, create_chart_caption],
  app/logic/survey_charts[empty_chart],
  app/logic/informal_data[INFORMAL_INDICATORS, ALL_CITIES],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, informal_survey_bars]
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

REASONS <- c(why_unreg_cost_time = "Cost and time", why_unreg_taxes = "Taxes",
             why_unreg_inspections = "Inspections and meetings", why_unreg_bribes = "Informal payments",
             why_unreg_no_benefit = "No benefit", why_unreg_no_info = "Does not know how")
BENEFITS <- c(benefit_finance = "Finance", benefit_inputs_services = "Inputs and public services",
              benefit_fewer_bribes = "Fewer bribes", benefit_customers = "Customers")

# Survey by item heatmap of shares (surveys whose cities together have figures)
share_heatmap <- function(tables, surveys, items) {
  e <- tables$estimates
  e <- e[e$indicator %in% names(items) & e$city == ALL_CITIES & e$group_type == "all" &
           e$survey %in% surveys$survey, , drop = FALSE]
  keep <- names(which(tapply(!is.na(e$est), e$survey, any)))
  e <- e[e$survey %in% keep, , drop = FALSE]
  if (nrow(e) == 0) return(empty_chart("Not asked in the surveys in view"))
  lab <- surveys$survey_label[match(keep, surveys$survey)]
  z <- t(vapply(keep, function(s) {
    vapply(names(items), function(i) {
      v <- e$est[e$survey == s & e$indicator == i]
      if (length(v) == 0) NA_real_ else v[1]
    }, numeric(1))
  }, numeric(length(items))))
  z <- matrix(z, nrow = length(keep))
  ord <- order(lab)
  plot_ly(x = unname(items), y = lab[ord], z = z[ord, , drop = FALSE], type = "heatmap",
          colorscale = list(c(0, "#FFF5F0"), c(1, "#C0392B")), zmin = 0, zmax = 100,
          text = matrix(ifelse(is.na(z[ord, , drop = FALSE]), "n.a.",
                               sprintf("%.0f%%", z[ord, , drop = FALSE])), nrow = length(keep)),
          texttemplate = "%{text}", hovertemplate = "%{y}<br>%{x}: %{text}<extra></extra>",
          colorbar = list(title = "% of businesses", ticksuffix = "%")) |>
    layout(xaxis = list(title = "", tickangle = -20), yaxis = list(title = "", automargin = TRUE),
           paper_bgcolor = "rgba(0,0,0,0)") |>
    config(displayModeBar = FALSE)
}

#' @export
ui <- function(id) {
  ns <- NS(id)
  tags$div(
    class = "informal-why-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("question-circle"), "Informal Sector: Why Stay Informal", class = "text-primary-teal"),
      p(class = "text-muted",
        "What informal business owners in the surveyed cities say about registering. Each row is a",
        "survey's cities together; about half the surveys asked these questions. Owners could give",
        "more than one reason, so a row does not add to 100%.")
    ))),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("ban"), "Why Businesses Are Not Registered"),
        card_body(chart_with_download(
          ns, "reasons", height = "460px", title = "Why Businesses Are Not Registered",
          description = paste(
            "Share of informal businesses giving each reason for not registering, survey by survey",
            "(cities together). Darker cells mean more businesses; blank cells were not asked or had",
            "too few answers."
          )
        ))
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("check-circle"), "What Registering Would Bring"),
        card_body(chart_with_download(
          ns, "benefits", height = "460px", title = "What Registering Would Bring",
          description = paste(
            "Share of informal businesses expecting each benefit from registering, survey by survey",
            "(cities together). Darker cells mean more businesses expect that benefit."
          )
        ))
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(6, card(
        card_header(icon("tags"), "Prices Below Registered Businesses'"),
        card_body(chart_with_download(
          ns, "prices", height = "520px", title = "Prices Below Registered Businesses'",
          description = paste(
            "Share of informal businesses saying their prices are lower than those of registered",
            "businesses selling the same, survey by survey (cities together), with 95% intervals."
          )
        ))
      )),
      column(6, card(
        card_header(icon("hand-holding-usd"), "Bribes to Stay in Business"),
        card_body(chart_with_download(
          ns, "bribes", height = "520px", title = "Bribes to Stay in Business",
          description = paste(
            "Share of informal businesses that must give gifts, informal payments or bribes to stay",
            "in business, survey by survey (cities together), with 95% intervals."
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
    output$reasons <- renderPlotly({ req(tables(), surveys()); share_heatmap(tables(), surveys(), REASONS) })
    output$benefits <- renderPlotly({ req(tables(), surveys()); share_heatmap(tables(), surveys(), BENEFITS) })
    output$prices <- renderPlotly({ req(tables(), surveys()); informal_survey_bars(tables(), surveys(), "prices_lower") })
    output$bribes <- renderPlotly({ req(tables(), surveys()); informal_survey_bars(tables(), surveys(), "bribes_to_operate") })
  })
}

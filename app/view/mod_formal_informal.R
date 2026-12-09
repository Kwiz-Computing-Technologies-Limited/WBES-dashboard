# app/view/mod_formal_informal.R
# Formal and informal, side by side, under the rules of the review
# (docs/informal-sector-review.md, section 2.7):
# - matched questions only (app/logic/formal_informal.R);
# - the same city where the formal survey is stratified by it, otherwise the
#   formal national figure, marked so;
# - surveys no more than two years apart;
# - each population labelled; never averaged, summed or ranked together.
# And registered firms' own view of informal competition (infor1, infor2, obst12).

box::use(
  shiny[moduleServer, NS, reactive, req, tags, icon, div, h2, h4, p, strong, tagList,
        fluidRow, column, selectInput, renderUI, uiOutput, observeEvent, updateSelectInput],
  bslib[card, card_header, card_body],
  plotly[plotlyOutput, renderPlotly, plot_ly, add_trace, layout, config],
  stats[setNames],
  app/logic/chart_utils[chart_download_button, create_chart_caption],
  app/logic/survey_charts[empty_chart],
  app/logic/informal_data[ALL_CITIES],
  app/logic/informal_places[city_label],
  app/logic/formal_informal[MATCHED_QUESTIONS, MAX_YEARS_APART],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, survey_choices]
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

INFORMAL_COLOUR <- "#E07A5F"
FORMAL_COLOUR <- "#1B6B5F"
SMALL_COLOUR <- "#7FB3A8"

#' @export
ui <- function(id) {
  ns <- NS(id)
  tags$div(
    class = "formal-informal-container",
    fluidRow(column(12, tags$div(
      class = "page-header mb-3",
      h2(icon("columns"), "Formal and Informal, Side by Side", class = "text-primary-teal"),
      p(class = "text-muted",
        "Registered firms (five or more workers, sampled nationally from business lists) and",
        "unregistered businesses (any size, sampled by city block) are different populations.",
        "They appear here next to each other, never added together, averaged or ranked as one,",
        "and only for questions asked in the same or very similar words, in the same city where",
        "the formal survey allows it, and from surveys at most two years apart.")
    ))),
    fluidRow(
      class = "mb-3",
      column(4, selectInput(ns("survey"), "Informal survey", choices = c("Loading" = ""))),
      column(4, selectInput(ns("place"), "Place", choices = c("All surveyed cities" = ALL_CITIES))),
      column(4, uiOutput(ns("match_note")))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("columns"), "Matched Questions"),
        card_body(
          chart_with_download(
            ns, "pairs", height = "480px", title = "Matched Questions, Two Populations",
            description = paste(
              "For each matched question, informal businesses (coral) beside registered firms (green)",
              "and, where the comparison is national, small registered firms of 5 to 19 workers (pale",
              "green), with 95% intervals. The notes below say how close each question's wording is."
            )
          ),
          uiOutput(ns("wording"))
        )
      ))
    ),
    fluidRow(
      class = "mb-4",
      column(12, card(
        card_header(icon("store-alt"), "How Registered Firms See Informal Competition"),
        card_body(chart_with_download(
          ns, "competition", height = "380px", title = "How Registered Firms See Informal Competition",
          description = paste(
            "From the formal surveys only: the share of registered firms that compete against",
            "informal firms, that call them a major constraint, and that call them the biggest",
            "obstacle, for the economy of the survey picked and its region (each economy once)."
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
    pairs <- reactive({
      req(wbes_data())
      wbes_data()$informal_pairs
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
      p <- pairs()
      cities <- if (is.null(p)) character(0) else unique(p$city[p$survey == input$survey & p$scope == "same city"])
      same_city <- if (length(cities)) setNames(cities, paste0(city_label(cities), " (formal: same city)"))
      updateSelectInput(session, "place", selected = ALL_CITIES,
                        choices = c(setNames(ALL_CITIES, "All surveyed cities (formal: national)"), same_city))
    })

    rows <- reactive({
      req(pairs(), input$survey, input$place)
      p <- pairs()
      p[p$survey == input$survey & p$city == input$place, , drop = FALSE]
    })

    output$match_note <- renderUI({
      req(rows())
      r <- rows()
      if (nrow(r) == 0) return(tags$div(class = "small text-muted pt-4", "No formal survey of this economy."))
      apart <- r$years_apart[1]
      txt <- sprintf("Formal survey: %d (%s). %s", r$formal_year[1],
                     if (apart == 0) "same year" else sprintf("%+d years", apart),
                     if (abs(apart) > MAX_YEARS_APART)
                       sprintf("More than %d years apart: not compared.", MAX_YEARS_APART)
                     else if (r$scope[1] == "same city") sprintf("Formal figures: %s.", r$formal_region[1])
                     else "Formal figures: national.")
      tags$div(class = "small text-muted pt-4", txt)
    })

    output$pairs <- renderPlotly({
      req(rows())
      r <- rows()
      if (nrow(r) == 0) return(empty_chart("No formal survey of this economy to compare with"))
      if (abs(r$years_apart[1]) > MAX_YEARS_APART) {
        return(empty_chart(sprintf("The surveys are %d years apart: too far apart to compare",
                                   abs(r$years_apart[1]))))
      }
      r <- r[r$shown, , drop = FALSE]
      if (nrow(r) == 0) return(empty_chart("Too few answers on one side or the other to compare"))
      r$label <- MATCHED_QUESTIONS$label[match(r$question, MATCHED_QUESTIONS$informal)]
      r$label <- factor(r$label, levels = rev(MATCHED_QUESTIONS$label[MATCHED_QUESTIONS$label %in% r$label]))
      bar <- function(p, x, lo, hi, name, colour) {
        ok <- !is.na(x)
        add_trace(p, y = r$label[ok], x = x[ok], type = "bar", orientation = "h", name = name,
                  marker = list(color = colour),
                  error_x = if (!is.null(lo)) list(type = "data", symmetric = FALSE, array = (hi - x)[ok],
                                                   arrayminus = (x - lo)[ok], color = "#555555",
                                                   thickness = 1.2, width = 3),
                  hovertemplate = paste0(name, ": %{x:.1f}%<extra>%{y}</extra>"))
      }
      p <- plot_ly()
      p <- bar(p, r$informal_est, r$informal_lo, r$informal_hi, "Informal businesses", INFORMAL_COLOUR)
      p <- bar(p, r$formal_est, r$formal_lo, r$formal_hi,
               if (r$scope[1] == "same city") "Registered firms, same city" else "Registered firms, national",
               FORMAL_COLOUR)
      if (r$scope[1] == "national" && any(!is.na(r$formal_small_est))) {
        p <- bar(p, r$formal_small_est, NULL, NULL, "Small registered firms (5 to 19), national", SMALL_COLOUR)
      }
      layout(p, barmode = "group",
             xaxis = list(title = "% of Businesses or Firms", range = c(0, 100), ticksuffix = "%"),
             yaxis = list(title = "", automargin = TRUE),
             legend = list(orientation = "h", y = -0.15),
             paper_bgcolor = "rgba(0,0,0,0)") |>
        config(displayModeBar = FALSE)
    })

    output$wording <- renderUI({
      req(rows())
      shown <- rows()$question[rows()$shown]
      q <- MATCHED_QUESTIONS[MATCHED_QUESTIONS$informal %in% shown, , drop = FALSE]
      if (nrow(q) == 0) return(NULL)
      tags$ul(class = "small text-muted mt-2", lapply(seq_len(nrow(q)), function(i) {
        tags$li(tags$strong(q$label[i]), sprintf(" (%s): %s", q$match[i], q$note[i]))
      }))
    })

    output$competition <- renderPlotly({
      req(wbes_data(), tables(), input$survey)
      latest <- wbes_data()$latest
      s <- tables()$surveys[tables()$surveys$survey == input$survey, ]
      cols <- c(informal_competition_pct = "Compete against informal firms",
                informal_practices_obstacle_pct = "Informal competitors a major constraint",
                informal_biggest_obstacle_pct = "Informal competitors the biggest obstacle")
      if (is.null(latest) || nrow(s) == 0 || !all(names(cols) %in% names(latest))) {
        return(empty_chart("Not in this data"))
      }
      eco <- latest[latest$country_code == s$iso3, , drop = FALSE]
      reg <- latest[!is.na(latest$region) & latest$region == s$region, , drop = FALSE]
      if (nrow(eco) == 0) return(empty_chart("No formal survey of this economy"))
      df <- data.frame(
        measure = factor(rep(unname(cols), 2), levels = rev(unname(cols))),
        who = rep(c(sprintf("%s %s", eco$country[1], eco$year[1]),
                    sprintf("%s average (%d economies)", s$region, nrow(reg))), each = 3),
        value = c(unlist(eco[1, names(cols)]), colMeans(reg[, names(cols)], na.rm = TRUE))
      )
      plot_ly(df, y = ~measure, x = ~value, color = ~who, colors = c(FORMAL_COLOUR, SMALL_COLOUR),
              type = "bar", orientation = "h",
              hovertemplate = "%{y}: %{x:.1f}% of registered firms<extra></extra>") |>
        layout(barmode = "group",
               xaxis = list(title = "% of Registered Firms", range = c(0, 100), ticksuffix = "%"),
               yaxis = list(title = "", automargin = TRUE),
               legend = list(orientation = "h", y = -0.2),
               paper_bgcolor = "rgba(0,0,0,0)") |>
        config(displayModeBar = FALSE)
    })
  })
}

# app/logic/informal_charts.R
# Tables and charts for the informal-sector pages, drawn only from the published
# informal estimates (app/logic/informal_data.R, built by scripts/build_informal.R).
#
# Every figure is for informal businesses in named cities. A survey's "All
# surveyed cities" figure covers those cities together, never the country. Bars
# carry 95% confidence intervals; a figure resting on a small effective sample
# is drawn paler and says "low precision"; one with too few answers is not shown.

box::use(
  plotly[plot_ly, layout, config, add_trace],
  leaflet[leaflet, addTiles, addCircleMarkers, setView, labelOptions],
  stats[setNames, median],
  app/logic/informal_data[INFORMAL_INDICATORS, ALL_CITIES],
  app/logic/informal_places[city_label],
  app/logic/survey_charts[empty_chart],
  app/logic/shared_filters[apply_common_filters],
  app/logic/custom_regions[filter_by_region]
)

INFORMAL_COLOUR <- "#E07A5F"
INFORMAL_PALE <- "#F2C4B6"

#' The informal tables of the app data, or NULL when they are absent
#' @param data The app data list
#' @return list(surveys, cities, estimates) or NULL
#' @export
informal_tables <- function(data) {
  if (is.null(data) || is.null(data$informal_estimates) || is.null(data$informal_surveys)) return(NULL)
  surveys <- as.data.frame(data$informal_surveys)
  # name each survey as the formal pages name its economy ("Congo, Dem. Rep. 2024")
  surveys$survey_label <- paste(surveys$economy, surveys$year)
  list(surveys = surveys, cities = as.data.frame(data$informal_cities),
       estimates = as.data.frame(data$informal_estimates))
}

#' Surveys kept by the sidebar's Region, Income Group and Survey Year filters
#'
#' Region and Income Group keep the surveys of matching economies (a custom
#' region by its country names). Survey Year works as on the formal pages:
#' "latest" keeps each economy's most recent survey (so Lao PDR 2026, not 2019),
#' and chosen years keep the surveys of those years. Sector and Firm Size belong
#' to the formal surveys and are ignored here.
#'
#' @param tables informal_tables()
#' @param filters The sidebar filters (NULL for none)
#' @return The surveys table, filtered
#' @export
informal_surveys_in_view <- function(tables, filters = NULL) {
  if (is.null(tables)) return(NULL)
  s <- tables$surveys
  if (is.null(filters)) return(s)
  s$country <- s$economy
  out <- apply_common_filters(s, region_value = filters$region, income_value = filters$income,
                              custom_regions = filters$custom_regions,
                              filter_by_region_fn = filter_by_region)
  # the year last, and only with surveys left: "latest" is the newest per economy
  if (nrow(out) > 0) out <- apply_common_filters(out, year_value = filters$year)
  as.data.frame(out)
}

#' Choices for a survey picker: label shown, survey id returned
#' @param surveys Surveys table
#' @return Named character vector
#' @export
survey_choices <- function(surveys) {
  if (is.null(surveys) || nrow(surveys) == 0) return(c("No surveys in view" = ""))
  s <- surveys[order(surveys$economy, surveys$year), ]
  setNames(s$survey, s$survey_label)
}

#' Choices for a city picker within a survey
#' @param tables informal_tables()
#' @param survey A survey id
#' @return Named character vector, "All surveyed cities" first
#' @export
city_choices <- function(tables, survey) {
  if (is.null(tables) || is.null(survey) || !nzchar(survey)) return(c("All surveyed cities" = ALL_CITIES))
  cc <- tables$cities[tables$cities$survey == survey, , drop = FALSE]
  cc <- cc[order(cc$city), ]
  c(setNames(ALL_CITIES, ALL_CITIES), setNames(cc$city, city_label(cc$city)))
}

#' Estimates for one survey and place
#'
#' @param tables informal_tables()
#' @param survey A survey id
#' @param city A city, or ALL_CITIES
#' @param indicators Indicators wanted (default all)
#' @param group_type,group A breakdown ("all", "All businesses" for none)
#' @return Estimates joined to the indicator definitions, in the order asked
#' @export
informal_values <- function(tables, survey, city = ALL_CITIES, indicators = NULL,
                            group_type = "all", group = "All businesses") {
  e <- tables$estimates
  e <- e[e$survey == survey & e$city == city & e$group_type == group_type & e$group == group, , drop = FALSE]
  if (!is.null(indicators)) e <- e[e$indicator %in% indicators, , drop = FALSE]
  m <- INFORMAL_INDICATORS
  e <- merge(e, m, by = "indicator", all.x = TRUE)
  ord <- if (is.null(indicators)) match(e$indicator, m$indicator) else match(e$indicator, indicators)
  e[order(ord), , drop = FALSE]
}

# Text for a figure: "45.2%", "45.2% (low precision)" or "not enough answers"
figure_text <- function(est, status, unit = "%") {
  ifelse(status == "suppressed" | is.na(est), "not enough answers",
         paste0(formatC(est, format = "f", digits = 1), unit,
                ifelse(status == "low precision", " (low precision)", "")))
}

#' Horizontal bars of shares with 95% confidence intervals
#'
#' @param v Rows from informal_values() (percentage indicators)
#' @param empty Message when there is nothing to show
#' @return A plotly chart
#' @export
informal_bars <- function(v, empty = "Not asked in this survey") {
  if (is.null(v) || nrow(v) == 0) return(empty_chart(empty))
  v <- v[v$stat == "pct", , drop = FALSE]
  if (nrow(v) == 0) return(empty_chart(empty))
  hidden <- sum(is.na(v$est))
  v <- v[!is.na(v$est), , drop = FALSE]
  if (nrow(v) == 0) return(empty_chart("Too few businesses answered to publish these figures"))
  shown <- rep(TRUE, nrow(v))
  v$label <- factor(v$label, levels = rev(unique(v$label)))
  v$x <- ifelse(shown, v$est, 0)
  colour <- ifelse(v$status == "low precision", INFORMAL_PALE, INFORMAL_COLOUR)
  plot_ly(
    v, y = ~label, x = ~x, type = "bar", orientation = "h",
    marker = list(color = colour),
    error_x = list(type = "data", symmetric = FALSE,
                   array = ifelse(shown, v$ci_hi - v$est, 0),
                   arrayminus = ifelse(shown, v$est - v$ci_lo, 0),
                   color = "#555555", thickness = 1.2, width = 3),
    customdata = paste0(figure_text(v$est, v$status), "<br>95% interval: ",
                        ifelse(shown, sprintf("%.1f to %.1f%%", v$ci_lo, v$ci_hi), "n.a."),
                        "<br>Answered: ", format(v$n, big.mark = ","), " businesses"),
    hovertemplate = "%{y}<br>%{customdata}<extra></extra>"
  ) |>
    layout(
      xaxis = list(title = if (hidden > 0) sprintf("%% of Businesses (%d more figure%s not shown: fewer than 30 answers)",
                                                   hidden, if (hidden == 1) "" else "s")
                         else "% of Businesses",
                   range = c(0, 100), ticksuffix = "%"),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' One indicator across the surveys in view (all surveyed cities of each)
#'
#' @param tables informal_tables()
#' @param surveys Surveys in view
#' @param indicator An indicator
#' @return A plotly chart, surveys ranked, with 95% intervals
#' @export
informal_survey_bars <- function(tables, surveys, indicator) {
  if (is.null(tables) || is.null(surveys) || nrow(surveys) == 0) return(empty_chart("No surveys in view"))
  e <- tables$estimates
  e <- e[e$indicator == indicator & e$city == ALL_CITIES & e$group_type == "all" &
           e$survey %in% surveys$survey & !is.na(e$est), , drop = FALSE]
  if (nrow(e) == 0) return(empty_chart("Not asked in the surveys in view"))
  e$survey_label <- surveys$survey_label[match(e$survey, surveys$survey)]
  e <- e[order(e$est), ]
  e$survey_label <- factor(e$survey_label, levels = e$survey_label)
  pct <- INFORMAL_INDICATORS$stat[INFORMAL_INDICATORS$indicator == indicator] == "pct"
  colour <- ifelse(e$status == "low precision", INFORMAL_PALE, INFORMAL_COLOUR)
  plot_ly(
    e, y = ~survey_label, x = ~est, type = "bar", orientation = "h",
    marker = list(color = colour),
    error_x = if (pct) list(type = "data", symmetric = FALSE, array = e$ci_hi - e$est,
                            arrayminus = e$est - e$ci_lo, color = "#555555", thickness = 1.2, width = 3),
    customdata = paste0(figure_text(e$est, e$status, if (pct) "%" else ""),
                        "<br>Answered: ", format(e$n, big.mark = ","), " businesses"),
    hovertemplate = "%{y}<br>%{customdata}<extra></extra>"
  ) |>
    layout(
      xaxis = list(title = INFORMAL_INDICATORS$label[INFORMAL_INDICATORS$indicator == indicator],
                   ticksuffix = if (pct) "%" else ""),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' Why businesses that did not apply for a loan did not, survey by survey
#'
#' @param tables informal_tables()
#' @param surveys Surveys in view
#' @return A plotly stacked bar chart (shares of non-applicants, adding to 100)
#' @export
loan_reasons_stack <- function(tables, surveys) {
  reasons <- c(why_no_need = "No need", why_complex = "Procedures too complex",
               why_rates = "Interest rates too high", why_guarantee = "No required guarantee",
               why_not_registered = "Not registered", why_other = "Other")
  colours <- c("#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300")
  if (is.null(tables) || is.null(surveys) || nrow(surveys) == 0) return(empty_chart("No surveys in view"))
  e <- tables$estimates
  e <- e[e$indicator %in% names(reasons) & e$city == ALL_CITIES & e$group_type == "all" &
           e$survey %in% surveys$survey, , drop = FALSE]
  complete <- tapply(!is.na(e$est), e$survey, all)
  e <- e[e$survey %in% names(complete)[complete], , drop = FALSE]
  if (nrow(e) == 0) return(empty_chart("Not asked in the surveys in view"))
  e$survey_label <- surveys$survey_label[match(e$survey, surveys$survey)]
  order_by <- e[e$indicator == "why_no_need", ]
  lev <- order_by$survey_label[order(order_by$est)]
  p <- plot_ly()
  for (i in seq_along(reasons)) {
    r <- e[e$indicator == names(reasons)[i], , drop = FALSE]
    p <- add_trace(p, data = r, y = factor(r$survey_label, levels = lev), x = r$est, type = "bar",
                   orientation = "h", name = reasons[[i]], marker = list(color = colours[i]),
                   hovertemplate = paste0(reasons[[i]], ": %{x:.1f}%<extra>%{y}</extra>"))
  }
  layout(p, barmode = "stack",
         xaxis = list(title = "% of Businesses That Did Not Apply", range = c(0, 100), ticksuffix = "%"),
         yaxis = list(title = "", automargin = TRUE),
         legend = list(orientation = "h", y = -0.15),
         paper_bgcolor = "rgba(0,0,0,0)") |>
    config(displayModeBar = FALSE)
}

#' Map of the surveyed cities
#'
#' @param tables informal_tables()
#' @param surveys Surveys in view
#' @return A leaflet map: one circle per survey and city, sized by the estimated
#'   number of informal businesses there
#' @export
informal_city_map <- function(tables, surveys) {
  c <- tables$cities[tables$cities$survey %in% surveys$survey & !is.na(tables$cities$lat), , drop = FALSE]
  m <- leaflet() |> addTiles()
  if (nrow(c) == 0) return(setView(m, lng = 30, lat = 10, zoom = 2))
  c$survey_label <- surveys$survey_label[match(c$survey, surveys$survey)]
  radius <- 4 + 22 * sqrt(c$est_businesses / max(c$est_businesses, na.rm = TRUE))
  popup <- sprintf("<b>%s</b><br>%s<br>%s interviews<br>About %s informal businesses",
                   city_label(c$city), c$survey_label, format(c$interviews, big.mark = ","),
                   format(round(c$est_businesses, -2), big.mark = ","))
  # A plain view on the cities in view (fitting to the markers inside a tab not
  # yet shown left the circles undrawn): the world when the surveys span it,
  # closer when a filter leaves one region.
  v <- informal_map_view(c$lng, c$lat)
  addCircleMarkers(m, lng = c$lng, lat = c$lat, radius = radius, color = INFORMAL_COLOUR,
                   fillColor = INFORMAL_COLOUR, fillOpacity = 0.55, weight = 1, popup = popup,
                   label = city_label(c$city), labelOptions = labelOptions(textsize = "12px")) |>
    setView(lng = v$lng, lat = v$lat, zoom = v$zoom)
}

#' Centre and zoom that show a set of points
#'
#' @param lng,lat Positions of the points
#' @return list(lng, lat, zoom): the midpoint of the points and a zoom from 2
#'   (the world) to 5 (one country), chosen so the points' span fits the map
#' @export
informal_map_view <- function(lng, lat) {
  if (length(lng) == 0) return(list(lng = 50, lat = 8, zoom = 2))
  span <- max(diff(range(lng)), 2 * diff(range(lat)), 1)
  zoom <- min(5, max(2, floor(log2(288 / span))))
  if (zoom == 2) return(list(lng = 50, lat = 8, zoom = 2))
  list(lng = mean(range(lng)), lat = mean(range(lat)), zoom = zoom)
}

#' Headline figures over the surveys in view: the median of the surveys' own
#' figures (each survey's cities combined), and how many surveys asked
#'
#' @param tables informal_tables()
#' @param surveys Surveys in view
#' @param indicator An indicator
#' @return list(value, surveys)
#' @export
informal_headline <- function(tables, surveys, indicator) {
  if (is.null(tables) || is.null(surveys) || nrow(surveys) == 0) return(list(value = NA_real_, surveys = 0L))
  e <- tables$estimates
  v <- e$est[e$indicator == indicator & e$city == ALL_CITIES & e$group_type == "all" &
               e$survey %in% surveys$survey]
  v <- v[!is.na(v)]
  list(value = if (length(v)) median(v) else NA_real_, surveys = length(v))
}

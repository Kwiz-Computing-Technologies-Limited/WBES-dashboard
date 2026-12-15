# app/logic/view_charts.R
# Charts the desktop pages and the phone view both show, drawn from the same
# figures (app/logic/view_figures.R). `for_mobile` changes only sizes, margins
# and title lengths, never the data drawn.

box::use(
  shiny[tags],
  plotly[plot_ly, layout, add_trace, config],
  leaflet[leaflet, addTiles, addCircleMarkers, setView, colorNumeric, addLegend, labelFormat],
  scales[rescale],
  stats[density, median],
  app/logic/wbes_map[indicator_unit],
  app/logic/view_figures[obstacle_shares, regional_means, infrastructure_score, finance_score,
                         indicator_label, indicator_values, distribution_fits,
                         country_radar_values, RADAR_COLUMNS]
)

MAP_LABELS <- c(
  "power_outages_per_month" = "Power Outages/Month",
  "firms_with_credit_line_pct" = "Credit Access %",
  "bribery_incidence_pct" = "Bribery Incidence %",
  "capacity_utilization_pct" = "Capacity Utilization %"
)

empty_plot <- function(text) {
  plot_ly() |>
    layout(
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
      annotations = list(list(text = text, showarrow = FALSE, xref = "paper", yref = "paper",
                              x = 0.5, y = 0.5)),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' The Overview map: one circle per economy in view, sized and coloured by
#' the indicator
#' @param cv view_data() (with lat and lng)
#' @param indicator Column
#' @param for_mobile Smaller circles and a wider first view
#' @return A leaflet map
#' @export
world_map <- function(cv, indicator, for_mobile = FALSE) {
  zoom <- if (for_mobile) 1 else 2
  base <- leaflet() |> addTiles() |> setView(lng = 20, lat = 10, zoom = zoom)
  if (is.null(cv) || is.null(indicator) || !all(c("lat", "lng") %in% names(cv)) ||
      !indicator %in% names(cv)) {
    return(base)
  }
  d <- cv[!is.na(cv$lat) & !is.na(cv$lng) & !is.na(cv[[indicator]]), , drop = FALSE]
  if (nrow(d) == 0) return(base)
  label <- if (indicator %in% names(MAP_LABELS)) MAP_LABELS[[indicator]] else indicator
  unit <- indicator_unit(indicator)
  pal <- colorNumeric(
    palette = c("#FFFFB2", "#FED976", "#FEB24C", "#FD8D3C", "#F03B20", "#BD0026"),
    domain = d[[indicator]], na.color = "#808080"
  )
  d$value <- d[[indicator]]
  d$marker_size <- rescale(d$value, to = if (for_mobile) c(5, 18) else c(6, 22))
  d$popup <- paste0(
    "<strong>", d$country, "</strong><br>", label, ": ", round(d$value, 1), unit$popup,
    if ("region" %in% names(d)) paste0("<br>Region: ", d$region) else ""
  )
  leaflet(d) |>
    addTiles() |>
    setView(lng = 20, lat = 10, zoom = zoom) |>
    addCircleMarkers(
      lng = ~lng, lat = ~lat, radius = ~marker_size,
      color = ~pal(value), fillColor = ~pal(value),
      fillOpacity = 0.7, stroke = TRUE, weight = 1.5, opacity = 0.9,
      popup = ~popup, label = ~country
    ) |>
    addLegend("bottomright", pal = pal, values = ~value, title = label, opacity = 0.8,
              labFormat = labelFormat(suffix = unit$legend))
}

#' Top business obstacles: share of firms naming each a major obstacle
#' @param cv view_data()
#' @param for_mobile Narrower labels
#' @return A plotly bar chart
#' @export
obstacles_chart <- function(cv, for_mobile = FALSE) {
  obstacles <- obstacle_shares(cv)
  if (nrow(obstacles) == 0) return(empty_plot("No obstacle data available"))
  obstacles$obstacle <- factor(obstacles$obstacle, levels = obstacles$obstacle)
  plot_ly(obstacles, y = ~obstacle, x = ~pct, type = "bar", orientation = "h",
          marker = list(color = "#1B6B5F", line = list(color = "#145449", width = 1)),
          hovertemplate = "%{y}: %{x:.1f}%<extra></extra>") |>
    layout(
      xaxis = list(title = "% of Firms", ticksuffix = "%"),
      yaxis = list(title = "", tickfont = list(size = if (for_mobile) 10 else 12)),
      margin = list(l = if (for_mobile) 100 else 150, r = 10, t = 10, b = 40),
      plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' Regional comparison: each region's average outages, credit access and
#' bribery over its economies in view
#' @param cv view_data()
#' @param for_mobile Smaller ticks
#' @return A plotly grouped bar chart
#' @export
regional_chart <- function(cv, for_mobile = FALSE) {
  regional <- regional_means(cv)
  if (nrow(regional) == 0) return(empty_plot("No regional data available"))
  plot_ly(regional) |>
    add_trace(x = ~region, y = ~power_outages_per_month, type = "bar",
              name = "Power Outages/Month", marker = list(color = "#1B6B5F")) |>
    add_trace(x = ~region, y = ~firms_with_credit_line_pct, type = "bar",
              name = "Credit Access (%)", marker = list(color = "#F49B7A")) |>
    add_trace(x = ~region, y = ~bribery_incidence_pct, type = "bar",
              name = "Bribery Incidence (%)", marker = list(color = "#6C757D")) |>
    layout(
      barmode = "group",
      xaxis = list(title = "", tickangle = if (for_mobile) 45 else -45,
                   tickfont = list(size = if (for_mobile) 9 else 12)),
      yaxis = list(title = "Value"),
      legend = list(orientation = "h", y = if (for_mobile) -0.3 else -0.2,
                    font = list(size = if (for_mobile) 9 else 12)),
      margin = list(b = 100, t = 10),
      plot_bgcolor = "rgba(0,0,0,0)", paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

gauge <- function(value, title, bar, steps, threshold, for_mobile) {
  if (is.na(value)) return(empty_plot("No data in view"))
  plot_ly(
    type = "indicator", mode = "gauge+number", value = value,
    title = list(text = title, font = list(size = if (for_mobile) 12 else 14)),
    gauge = list(
      axis = list(range = list(0, 100), tickfont = list(size = if (for_mobile) 8 else 10)),
      bar = list(color = bar),
      steps = steps,
      threshold = list(line = list(color = threshold$color, width = if (for_mobile) 3 else 4),
                       thickness = 0.75, value = threshold$value)
    )
  ) |>
    layout(margin = list(t = if (for_mobile) 40 else 50, b = if (for_mobile) 10 else 30, l = 20, r = 20),
           paper_bgcolor = "rgba(0,0,0,0)") |>
    config(displayModeBar = FALSE)
}

#' The Infrastructure Quality gauge (infrastructure_score())
#' @param cv view_data()
#' @param for_mobile Shorter title
#' @return A plotly gauge
#' @export
infrastructure_gauge <- function(cv, for_mobile = FALSE) {
  gauge(infrastructure_score(cv),
        if (for_mobile) "Infrastructure" else "Infrastructure Quality Index", "#1B6B5F",
        list(list(range = c(0, 40), color = "#ffebee"), list(range = c(40, 70), color = "#fff3e0"),
             list(range = c(70, 100), color = "#e8f5e9")),
        list(color = "#F49B7A", value = 75), for_mobile)
}

#' The Credit Access gauge (finance_score())
#' @param cv view_data()
#' @param for_mobile Shorter title
#' @return A plotly gauge
#' @export
finance_gauge <- function(cv, for_mobile = FALSE) {
  gauge(finance_score(cv), if (for_mobile) "Credit Access" else "Credit Access Index", "#F49B7A",
        list(list(range = c(0, 30), color = "#ffebee"), list(range = c(30, 60), color = "#fff3e0"),
             list(range = c(60, 100), color = "#e8f5e9")),
        list(color = "#1B6B5F", value = 50), for_mobile)
}

#' Distribution of one indicator over the economies in view, with its mean and
#' median
#' @param cv view_data()
#' @param col Column
#' @param color Line colour
#' @param for_mobile No title, smaller fonts
#' @return A plotly chart
#' @export
density_chart <- function(cv, col, color = "#1B6B5F", for_mobile = FALSE) {
  values <- indicator_values(cv, col)
  if (is.null(values)) return(empty_plot("Select an indicator"))
  if (length(values) < 3) return(empty_plot("Insufficient data for density plot"))
  x_label <- indicator_label(col)
  dens <- density(values)
  mean_val <- mean(values)
  median_val <- median(values)
  font <- if (for_mobile) 10 else 11
  plot_ly() |>
    add_trace(x = dens$x, y = dens$y, type = "scatter", mode = "lines", fill = "tozeroy",
              fillcolor = paste0(color, "40"), line = list(color = color, width = 2), name = "Density",
              hovertemplate = paste0(x_label, ": %{x:.1f}<br>Density: %{y:.4f}<extra></extra>")) |>
    add_trace(x = c(mean_val, mean_val), y = c(0, max(dens$y)), type = "scatter", mode = "lines",
              line = list(color = "#dc3545", width = 2, dash = "dash"),
              name = paste0("Mean: ", round(mean_val, 1)), hoverinfo = "name") |>
    add_trace(x = c(median_val, median_val), y = c(0, max(dens$y)), type = "scatter", mode = "lines",
              line = list(color = "#17a2b8", width = 2, dash = "dot"),
              name = paste0("Median: ", round(median_val, 1)), hoverinfo = "name") |>
    layout(
      title = if (for_mobile) NULL else list(text = paste(x_label, "Distribution"), font = list(size = 13)),
      xaxis = list(title = x_label, titlefont = list(size = font)),
      yaxis = list(title = "Density", titlefont = list(size = font)),
      showlegend = TRUE,
      legend = list(orientation = "h", y = if (for_mobile) -0.25 else -0.2, x = 0.5, xanchor = "center",
                    font = list(size = if (for_mobile) 8 else 9)),
      margin = if (for_mobile) list(l = 40, r = 10, t = 10, b = 60) else list(l = 50, r = 20, t = 40, b = 70),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

p_cell <- function(p) {
  if (is.na(p)) tags$span(class = "text-muted", "N/A")
  else if (p < 0.05) tags$span(class = "text-danger", p)
  else tags$span(class = "text-success", p)
}

#' The fitted-distributions table (distribution_fits())
#' @param cv view_data()
#' @param col Column
#' @param top Rows to show (all on the desktop; the phone shows the best two)
#' @return HTML
#' @export
fit_table <- function(cv, col, top = Inf) {
  values <- indicator_values(cv, col)
  if (is.null(values)) return(NULL)
  df <- distribution_fits(values)
  if (is.null(df)) {
    return(tags$p(class = "text-muted small",
                  "Insufficient data for distribution fitting (need at least 10 observations)"))
  }
  if (nrow(df) == 0) return(tags$p(class = "text-muted small", "Could not fit any distributions to this data"))
  any_sig <- isTRUE(attr(df, "any_significant"))
  df <- utils::head(df, top)
  tags$div(
    class = "table-responsive",
    tags$table(
      class = "table table-sm table-striped fit-table",
      style = "font-size: 0.8rem;",
      tags$thead(tags$tr(
        tags$th("#", style = "width: 30px;"), tags$th("Distribution"), tags$th("Parameters"),
        tags$th("AIC", title = "Akaike Information Criterion - lower is better"),
        tags$th("KS", title = "Kolmogorov-Smirnov statistic"),
        tags$th("p-value", title = "KS test p-value - higher suggests better fit")
      )),
      tags$tbody(lapply(seq_len(nrow(df)), function(i) {
        row <- df[i, ]
        tags$tr(
          class = if (i == 1 && any_sig) "table-info" else "",
          tags$td(row$Rank), tags$td(tags$strong(row$Distribution)), tags$td(row$Parameters),
          tags$td(row$AIC), tags$td(if (is.na(row$`KS Stat`)) "N/A" else row$`KS Stat`),
          tags$td(p_cell(row$`p-value`))
        )
      }))
    ),
    tags$p(class = "text-muted small mt-1 mb-0",
           tags$em(paste0(if (is.finite(top)) "The best fits. " else "",
                          "Ranked by significance (p ≥ 0.05) first, then AIC. ",
                          "Green p-values indicate statistically valid fits.")))
  )
}

#' The country radar chart (country_radar_values())
#' @param rows country_rows()
#' @param for_mobile Smaller margins
#' @return A plotly polar chart
#' @export
country_radar_chart <- function(rows, for_mobile = FALSE) {
  if (is.null(rows) || nrow(rows) == 0) return(empty_plot("No data available for this country"))
  values <- country_radar_values(rows)
  if (all(is.na(values))) {
    missing <- paste0(names(RADAR_COLUMNS), ": ", RADAR_COLUMNS, collapse = "<br>")
    return(empty_plot(paste0("Missing data for all indicators:<br>", missing)))
  }
  shown <- values[!is.na(values)]
  missing <- names(values)[is.na(values)]
  note <- if (length(missing) > 0) {
    list(list(text = paste0("<b>Missing data:</b><br>",
                            paste(paste0(missing, ": ", RADAR_COLUMNS[missing]), collapse = "<br>")),
              showarrow = FALSE, font = list(size = 10, color = "#999999"), xref = "paper", yref = "paper",
              x = 0.5, y = -0.05, xanchor = "center", yanchor = "top"))
  }
  m <- if (for_mobile) 30 else 40
  plot_ly(type = "scatterpolar", mode = "lines+markers", r = as.numeric(shown), theta = names(shown), fill = "toself",
          fillcolor = "rgba(27, 107, 95, 0.3)", line = list(color = "#1B6B5F", width = 2)) |>
    layout(
      polar = list(radialaxis = list(visible = TRUE, range = c(0, 100)),
                   domain = list(x = c(0.05, 0.95), y = c(if (length(missing)) 0.1 else 0.05, 0.85))),
      showlegend = FALSE,
      margin = list(t = 60, b = if (length(missing)) 60 else 40, l = m, r = m),
      paper_bgcolor = "rgba(0,0,0,0)",
      annotations = note
    ) |>
    config(displayModeBar = FALSE)
}

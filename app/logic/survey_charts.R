# app/logic/survey_charts.R
# Charts that several pages share, each drawn only from survey variables.
#
# They replace charts that showed fixed or estimated numbers: a power-source
# pie whose grid, mixed and solar slices were set in code, an infrastructure
# heatmap typed into the app, a cost chart of fixed figures scaled by outages,
# and finance bars for "overdraft" and "applied for a loan" that held other
# survey variables (fin9 and fin16).

box::use(
  plotly[plot_ly, layout, config]
)

#' An empty chart carrying a short message
#' @param text The message
#' @return A plotly object
#' @export
empty_chart <- function(text) {
  plot_ly() |>
    layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(
        text = text, xref = "paper", yref = "paper",
        x = 0.5, y = 0.5, showarrow = FALSE,
        font = list(size = 13, color = "#666666")
      ),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

# Mean over the rows in view, NA when none has a value
row_mean <- function(d, col) {
  if (is.null(d) || !col %in% names(d)) return(NA_real_)
  v <- mean(d[[col]], na.rm = TRUE)
  if (is.nan(v)) NA_real_ else v
}

#' Where firms' electricity comes from (in10)
#'
#' The survey asks what share of its electricity a firm draws from its own or
#' a shared generator. The pie splits electricity use into that share and the
#' rest (grid and any other source), averaged over the rows in view.
#'
#' @param d Country rows (one country, or the countries in view)
#' @return A plotly pie
#' @export
electricity_source_pie <- function(d) {
  share <- row_mean(d, "generator_share_pct")
  if (is.na(share)) {
    return(empty_chart("Electricity from generators was not collected for these firms"))
  }
  plot_ly(
    labels = c("Own or shared generator", "Grid and other sources"),
    values = c(share, 100 - share),
    type = "pie",
    sort = FALSE,
    marker = list(colors = c("#dc3545", "#1B6B5F")),
    textinfo = "label+percent",
    hovertemplate = "%{label}: %{value:.1f}% of electricity<extra></extra>"
  ) |>
    layout(showlegend = FALSE, paper_bgcolor = "rgba(0,0,0,0)") |>
    config(displayModeBar = FALSE)
}

#' The measures in the regional infrastructure heatmap, with units
#' @export
INFRA_HEATMAP_MEASURES <- c(
  power_outages_per_month = "Power outages (per month)",
  outage_duration_hrs = "Outage duration (median hours)",
  firms_with_generator_pct = "Generator use (% of firms)",
  water_insufficiency_pct = "Water shortages (% of firms, surveys from 2023)",
  transport_obstacle = "Transport a major obstacle (% of firms)"
)

# Short axis labels for the heatmap columns (the hover text gives the full name)
INFRA_HEATMAP_SHORT <- c(
  power_outages_per_month = "Outages a month",
  outage_duration_hrs = "Outage hours (median)",
  firms_with_generator_pct = "Generator use %",
  water_insufficiency_pct = "Water shortages %",
  transport_obstacle = "Transport obstacle %"
)

#' Region by measure averages of the countries in view
#'
#' @param d Country rows with `region` and the INFRA_HEATMAP_MEASURES columns
#' @return Numeric matrix: one row per region, one column per measure (the
#'   mean over the region's countries that have a value), or NULL
#' @export
infra_region_matrix <- function(d) {
  measures <- intersect(names(INFRA_HEATMAP_MEASURES), names(d))
  if (is.null(d) || nrow(d) == 0 || length(measures) == 0 || !"region" %in% names(d)) {
    return(NULL)
  }
  d <- d[!is.na(d$region), , drop = FALSE]
  if (nrow(d) == 0) return(NULL)
  regions <- sort(unique(d$region))
  m <- vapply(measures, function(col) {
    vapply(regions, function(r) {
      v <- mean(d[[col]][d$region == r], na.rm = TRUE)
      if (is.nan(v)) NA_real_ else v
    }, numeric(1))
  }, numeric(length(regions)))
  m <- matrix(m, nrow = length(regions), dimnames = list(regions, measures))
  m
}

#' Heatmap of infrastructure measures by region
#'
#' Cells shade within each column, from the lowest region (green) to the
#' highest (red), because the measures have different units; the cell text
#' gives the value in its unit.
#'
#' @param d Country rows in view
#' @return A plotly heatmap
#' @export
infra_region_heatmap <- function(d) {
  m <- infra_region_matrix(d)
  if (is.null(m) || all(is.na(m))) {
    return(empty_chart("No infrastructure data for the countries in view"))
  }
  scaled <- apply(m, 2, function(v) {
    rng <- range(v, na.rm = TRUE)
    if (!all(is.finite(rng)) || rng[1] == rng[2]) return(ifelse(is.na(v), NA_real_, 0.5))
    (v - rng[1]) / (rng[2] - rng[1])
  })
  scaled <- matrix(scaled, nrow = nrow(m), dimnames = dimnames(m))
  labels <- unname(INFRA_HEATMAP_SHORT[colnames(m)])
  text <- matrix(ifelse(is.na(m), "no data", formatC(m, format = "f", digits = 1)),
                 nrow = nrow(m))
  full <- matrix(rep(unname(INFRA_HEATMAP_MEASURES[colnames(m)]), each = nrow(m)),
                 nrow = nrow(m))
  plot_ly(
    x = labels,
    y = rownames(m),
    z = scaled,
    text = text,
    customdata = full,
    texttemplate = "%{text}",
    type = "heatmap",
    colorscale = list(c(0, "#2E7D32"), c(0.5, "#F4A460"), c(1, "#dc3545")),
    showscale = FALSE,
    hovertemplate = "%{y}<br>%{customdata}: %{text}<extra></extra>"
  ) |>
    layout(
      xaxis = list(title = "", tickangle = -45, automargin = TRUE),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' The infrastructure problems firms report, as shares of firms
#' @export
INFRA_PROBLEMS <- c(
  electricity_obstacle = "Electricity a major obstacle",
  transport_obstacle = "Transport a major obstacle",
  water_insufficiency_pct = "Had water shortages",
  internet_disruptions_pct = "Had internet disruptions"
)

#' Bars: share of firms reporting each infrastructure problem
#'
#' @param d Country rows in view
#' @return A plotly bar chart, each bar the mean over the countries with a value
#' @export
infra_problems_chart <- function(d) {
  vals <- vapply(names(INFRA_PROBLEMS), function(col) row_mean(d, col), numeric(1))
  keep <- !is.na(vals)
  if (!any(keep)) return(empty_chart("No infrastructure data for the countries in view"))
  df <- data.frame(problem = unname(INFRA_PROBLEMS[keep]), pct = unname(vals[keep]))
  df <- df[order(df$pct), ]
  df$problem <- factor(df$problem, levels = df$problem)
  plot_ly(df, y = ~problem, x = ~pct, type = "bar", orientation = "h",
          marker = list(color = "#F49B7A"),
          hovertemplate = "%{y}: %{x:.1f}% of firms<extra></extra>") |>
    layout(
      xaxis = list(title = "% of Firms", ticksuffix = "%"),
      yaxis = list(title = ""),
      margin = list(l = 160),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' The kinds of finance firms use, as shares of firms
#' @export
FINANCE_USE <- c(
  firms_with_bank_account_pct = "Checking or savings account",
  firms_with_credit_line_pct = "Bank loan or line of credit",
  supplier_credit_wc_pct = "Supplier credit for working capital"
)

#' Bars: share of firms using each kind of finance (fin15, fin14, fin22)
#'
#' @param d Country rows (one country, or the countries in view)
#' @param title Optional chart title
#' @return A plotly bar chart
#' @export
finance_use_chart <- function(d, title = NULL) {
  vals <- vapply(names(FINANCE_USE), function(col) row_mean(d, col), numeric(1))
  keep <- !is.na(vals)
  if (!any(keep)) return(empty_chart("No financial access data available"))
  df <- data.frame(product = factor(unname(FINANCE_USE[keep]), levels = unname(FINANCE_USE[keep])),
                   pct = unname(vals[keep]))
  plot_ly(df, x = ~product, y = ~pct, type = "bar", marker = list(color = "#F49B7A"),
          hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
    layout(
      title = if (!is.null(title)) list(text = title, font = list(size = 14)),
      yaxis = list(title = "% of Firms", range = c(0, 100), ticksuffix = "%"),
      xaxis = list(title = ""),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' The digital connectivity measures, as shares of firms
#' @export
DIGITAL_MEASURES <- c(
  website_pct = "Own website",
  internet_disruptions_pct = "Had internet disruptions"
)

#' Bars: share of firms with their own website (t5) and with internet
#' disruptions (in21). Internet access and email use are not in this data.
#'
#' @param d Country rows (one country, or the countries in view)
#' @return A plotly bar chart
#' @export
digital_chart <- function(d) {
  vals <- vapply(names(DIGITAL_MEASURES), function(col) row_mean(d, col), numeric(1))
  keep <- !is.na(vals)
  if (!any(keep)) return(empty_chart("No digital connectivity data available"))
  df <- data.frame(
    metric = factor(unname(DIGITAL_MEASURES[keep]), levels = unname(DIGITAL_MEASURES[keep])),
    pct = unname(vals[keep])
  )
  plot_ly(df, x = ~metric, y = ~pct, type = "bar", marker = list(color = "#1B6B5F"),
          hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
    layout(
      title = list(text = "Digital Connectivity (%)", font = list(size = 14)),
      yaxis = list(title = "% of Firms", range = c(0, 100), ticksuffix = "%"),
      xaxis = list(title = ""),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

# Countries in view with a value, largest first, at most `top`
top_countries <- function(d, col, top) {
  if (is.null(d) || !all(c("country", col) %in% names(d))) return(NULL)
  d <- d[!is.na(d[[col]]), , drop = FALSE]
  if (nrow(d) == 0) return(NULL)
  d <- d[order(-d[[col]]), , drop = FALSE]
  utils::head(d, top)
}

#' Losses from power outages, by country (in4, in4_c)
#'
#' The Enterprise Surveys publish losses for all firms as a median (in4), which
#' is 0 wherever most firms had no outage, and the average among the firms that
#' had outages (in4_c). Bars give the latter for the countries in view with the
#' highest losses; the hover adds the median for all firms.
#'
#' @param d Country rows in view
#' @param top Most countries to show
#' @return A plotly bar chart
#' @export
outage_losses_chart <- function(d, top = 15) {
  d <- top_countries(d, "outage_losses_affected_pct", top)
  if (is.null(d)) return(empty_chart("Losses from power outages were not collected for these firms"))
  med <- if ("outage_losses_pct" %in% names(d)) d$outage_losses_pct else rep(NA_real_, nrow(d))
  d$country <- factor(d$country, levels = rev(d$country))
  plot_ly(d, y = ~country, x = ~outage_losses_affected_pct, type = "bar", orientation = "h",
          marker = list(color = "#dc3545"),
          customdata = ifelse(is.na(med), "n.a.", sprintf("%.1f%%", med)),
          hovertemplate = paste0("%{y}: %{x:.1f}% of annual sales lost (firms with outages)",
                                 "<br>Median, all firms: %{customdata}<extra></extra>")) |>
    layout(
      xaxis = list(title = "% of annual sales lost (firms with outages)", ticksuffix = "%"),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' Why firms did not apply for a loan (fin20, fin26), as shares of all firms
#' @export
LOAN_REASONS <- c(
  no_loan_needed_pct = "No need: had enough capital",
  loan_terms_deterred_pct = "Put off: procedures, interest rates or collateral"
)

#' Bars: share of firms that did not apply for a loan, by main reason
#'
#' Both are shares of all firms (applicants count as neither), averaged over the
#' countries in view.
#'
#' @param d Country rows in view
#' @return A plotly bar chart
#' @export
loan_reasons_chart <- function(d) {
  vals <- vapply(names(LOAN_REASONS), function(col) row_mean(d, col), numeric(1))
  keep <- !is.na(vals)
  if (!any(keep)) return(empty_chart("Reasons for not applying were not collected for these firms"))
  df <- data.frame(reason = factor(unname(LOAN_REASONS[keep]), levels = unname(LOAN_REASONS[keep])),
                   pct = unname(vals[keep]))
  plot_ly(df, x = ~reason, y = ~pct, type = "bar", marker = list(color = c("#1B6B5F", "#F49B7A")[keep]),
          hovertemplate = "%{x}: %{y:.1f}% of firms<extra></extra>") |>
    layout(
      yaxis = list(title = "% of Firms", range = c(0, 100), ticksuffix = "%"),
      xaxis = list(title = ""),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' Days from a loan application to the decision (fin27), by country
#'
#' Asked in surveys from 2023 onwards, of firms that applied. Countries with
#' fewer than 30 applicants who answered are blank (MIN_RESPONDENTS).
#'
#' @param d Country rows in view
#' @param top Most countries to show
#' @return A plotly bar chart
#' @export
loan_decision_chart <- function(d, top = 20) {
  d <- top_countries(d, "days_to_loan_decision", top)
  if (is.null(d)) {
    return(empty_chart("Days to a loan decision: surveys from 2023, at least 30 applicants"))
  }
  d$country <- factor(d$country, levels = rev(d$country))
  plot_ly(d, y = ~country, x = ~days_to_loan_decision, type = "bar", orientation = "h",
          marker = list(color = "#1B6B5F"),
          hovertemplate = "%{y}: %{x:.1f} days on average<extra></extra>") |>
    layout(
      xaxis = list(title = "Days to a decision (average)"),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

#' Gifts or informal payments firms expect, by type of transaction (corr*)
#' @export
GIFT_TRANSACTIONS <- c(
  gift_tax_officials_pct = "Meetings with tax officials",
  gift_operating_license_pct = "Getting an operating licence",
  gift_electricity_pct = "Getting an electrical connection",
  gift_get_things_done_pct = "To get things done (in general)"
)

#' Bars: share of firms expecting to give a gift, by transaction
#'
#' corr1, corr10 and corr6 are shares of the firms that had that transaction;
#' corr4 is a share of all firms. Each bar averages the countries in view.
#'
#' @param d Country rows in view
#' @return A plotly bar chart
#' @export
gifts_chart <- function(d) {
  vals <- vapply(names(GIFT_TRANSACTIONS), function(col) row_mean(d, col), numeric(1))
  keep <- !is.na(vals)
  if (!any(keep)) return(empty_chart("Gifts by transaction were not collected for these firms"))
  df <- data.frame(what = unname(GIFT_TRANSACTIONS[keep]), pct = unname(vals[keep]))
  df <- df[order(df$pct), ]
  df$what <- factor(df$what, levels = df$what)
  plot_ly(df, y = ~what, x = ~pct, type = "bar", orientation = "h",
          marker = list(color = "#dc3545"),
          hovertemplate = "%{y}: %{x:.1f}% of firms<extra></extra>") |>
    layout(
      xaxis = list(title = "% of Firms Expected to Give a Gift", ticksuffix = "%"),
      yaxis = list(title = "", automargin = TRUE),
      paper_bgcolor = "rgba(0,0,0,0)"
    ) |>
    config(displayModeBar = FALSE)
}

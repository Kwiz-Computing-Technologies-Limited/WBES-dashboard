# app/logic/indicator_methods.R
# How each indicator the dashboard shows is computed, following the World Bank
# Enterprise Surveys' own rules (Indicator Descriptions, 26 October 2026).
#
# - statistic: "mean" or "median". The Enterprise Surveys publish a few
#   indicators as survey-weighted medians (outage duration, outage losses, days
#   to a water or internet connection); every other figure is a weighted mean.
# - population: the firms an indicator covers. "manufacturing" indicators come
#   from questions the older questionnaire asked manufacturers only.
# - since: the first survey year with the question (NA = every Global
#   Methodology survey). Newer questions (marked B-READY by the World Bank) exist
#   only in surveys from 2023 onwards, so they have no trend before then.
# - source: the Indicators Database variable.
#
# MIN_RESPONDENTS: a figure is shown only when at least this many firms (or,
# for the informal surveys, businesses) answered; fewer and it is blank.
# Jean's rule for the public site (8 Dec 2026): at least 30 respondents.

#' The method table
#' @export
INDICATOR_METHODS <- data.frame(
  column = c(
    "power_outages_per_month", "outage_duration_hrs", "outage_duration_affected_hrs",
    "outage_losses_pct", "outage_losses_affected_pct", "firms_with_generator_pct",
    "generator_share_pct", "electricity_obstacle",
    "water_insufficiency_pct", "water_shortages_per_month", "water_shortage_duration_hrs",
    "water_insufficiency_mfg_pct", "water_shortages_per_month_mfg", "water_shortage_duration_mfg_hrs",
    "days_to_water_connection", "transport_obstacle", "transport_perception_index",
    "transport_biggest_obstacle", "internet_disruptions_pct", "days_to_internet_connection",
    "website_pct",
    "firms_with_credit_line_pct", "firms_with_bank_account_pct", "loan_rejection_rate_pct",
    "collateral_required_pct", "finance_obstacle_pct", "working_capital_other_pct",
    "supplier_credit_wc_pct", "no_loan_needed_pct", "loan_terms_deterred_pct",
    "days_to_loan_decision",
    "bribery_incidence_pct", "bribery_depth_pct", "corruption_obstacle_pct",
    "gift_tax_officials_pct", "gift_get_things_done_pct", "gift_electricity_pct",
    "gift_operating_license_pct", "mgmt_time_regulations_pct",
    "informal_competition_pct", "informal_practices_obstacle_pct", "informal_biggest_obstacle_pct",
    "capacity_utilization_pct", "export_share_pct", "export_firms_pct",
    "annual_sales_growth_pct",
    "female_ownership_pct", "female_workers_pct", "workforce_obstacle_pct",
    "crime_obstacle_pct", "security_costs_pct", "crime_losses_pct"
  ),
  source = c(
    "in2", "in3", "in3_c", "in4", "in4_c", "in9", "in10", "in12",
    "in18", "in19", "in20", "in17", "in6", "in7",
    "in5", "in11", "in23", "obst15", "in21", "in22", "t5",
    "fin14", "fin15", "fin21", "fin10", "fin16", "fin9", "fin22", "fin20", "fin26", "fin27",
    "graft3", "graft2", "corr11", "corr1", "corr4", "corr6", "corr10", "reg1",
    "infor1", "infor2", "obst12",
    "t3", "tr5+tr6", "tr10", "perf1",
    "gend1", "gend2", "wk10",
    "crime8", "crime2", "crime3"
  ),
  statistic = c(
    "mean", "median", "mean", "median", "mean", "mean", "mean", "mean",
    "mean", "mean", "mean", "mean", "mean", "mean",
    "median", "mean", "mean", "mean", "mean", "median", "mean",
    "mean", "mean", "mean", "mean", "mean", "mean", "mean", "mean", "mean", "mean",
    "mean", "mean", "mean", "mean", "mean", "mean", "mean", "mean",
    "mean", "mean", "mean",
    "mean", "mean", "mean", "mean",
    "mean", "mean", "mean",
    "mean", "mean", "mean"
  ),
  population = c(
    rep("all firms", 8),
    "all firms", "all firms", "all firms", "manufacturing", "manufacturing", "manufacturing",
    rep("all firms", 7),
    rep("all firms", 10),
    rep("all firms", 8),
    rep("all firms", 3),
    "manufacturing", "all firms", "all firms", "all firms",
    rep("all firms", 3),
    rep("all firms", 3)
  ),
  since = c(
    rep(NA, 8),
    2023, 2023, 2023, NA, NA, NA,
    NA, NA, NA, NA, 2023, 2023, NA,
    NA, NA, NA, NA, NA, NA, NA, NA, NA, 2023,
    rep(NA, 8),
    rep(NA, 3),
    rep(NA, 4),
    rep(NA, 3),
    rep(NA, 3)
  ),
  stringsAsFactors = FALSE
)

#' Columns published as survey-weighted medians
#' @export
MEDIAN_COLUMNS <- INDICATOR_METHODS$column[INDICATOR_METHODS$statistic == "median"]

#' Minimum number of respondents behind any figure the dashboard shows
#' @export
MIN_RESPONDENTS <- 30L

#' The minimum in force: MIN_RESPONDENTS unless the WBES_MIN_RESPONDENTS
#' environment variable or the `wbes.min_respondents` option says otherwise
#' (unit tests on a handful of made-up firms set the option to 1)
#' @return Integer
#' @export
min_respondents <- function() {
  as.integer(getOption("wbes.min_respondents",
                       Sys.getenv("WBES_MIN_RESPONDENTS", as.character(MIN_RESPONDENTS))))
}

#' The statistic for a column ("mean" unless the method table says "median")
#' @param column Column name(s)
#' @return "mean" or "median" for each
#' @export
indicator_statistic <- function(column) {
  out <- INDICATOR_METHODS$statistic[match(column, INDICATOR_METHODS$column)]
  out[is.na(out)] <- "mean"
  out
}

#' A short note for a chart caption on how a column is computed, or "" if it
#' is a plain weighted mean over all firms
#' @param column A column name
#' @return Character scalar
#' @export
method_note <- function(column) {
  i <- match(column, INDICATOR_METHODS$column)
  if (is.na(i)) return("")
  m <- INDICATOR_METHODS[i, ]
  parts <- c(
    if (m$statistic == "median") "survey-weighted median, as the World Bank publishes it",
    if (m$population == "manufacturing") "manufacturing firms only",
    if (!is.na(m$since)) sprintf("surveys from %d onwards", m$since)
  )
  if (length(parts) == 0) "" else paste0("(", paste(parts, collapse = "; "), ")")
}

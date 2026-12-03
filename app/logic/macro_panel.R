# app/logic/macro_panel.R
# Annual World Bank values behind the Cross-Country "Macro Context" tests.

#' World Bank indicator behind each column the Macro Context panels test.
#' @export
MACRO_COLUMNS <- c(
  gdp_per_capita = "NY.GDP.PCAP.CD",
  gdp_growth = "NY.GDP.PCAP.KD.ZG",
  inflation = "FP.CPI.TOTL.ZG",
  electricity_access = "EG.ELC.ACCS.ZS",
  internet_users = "IT.NET.USER.ZS",
  control_corruption = "CC.EST",
  rule_of_law = "RL.EST",
  regulatory_quality = "RQ.EST",
  labor_participation = "SL.TLF.CACT.ZS",
  unemployment = "SL.UEM.TOTL.ZS",
  exports_gdp = "NE.EXP.GNFS.ZS",
  imports_gdp = "NE.IMP.GNFS.ZS",
  fdi_net = "BX.KLT.DINV.CD.WD"
)

#' Country-year World Bank values for the selected countries
#'
#' The Macro Context panels compare countries with an analysis of variance,
#' which needs several observations per country. The prefetched World Bank
#' cache (`wb_macro.rds`) holds one row per country and year, so each country
#' contributes its annual values over a window of recent years. Indicators the
#' cache does not hold come back as NA columns, and the panels skip them.
#'
#' @param countries WBES country names (as in the country selector).
#' @param prefetched The prefetched World Bank data (`APP_DATA$wb_macro`),
#'   with `by_country`: one data frame per country, years in `date`.
#' @param years Length of the window in years.
#' @param end_year Last year of the window; by default the latest year with
#'   any value for the selected countries.
#' @return A data frame with `country`, `year` and one column per name in
#'   `MACRO_COLUMNS`, or NULL when there is nothing to compare.
#' @export
macro_panel_data <- function(countries, prefetched, years = 10L, end_year = NULL) {
  if (length(countries) == 0 || is.null(prefetched$by_country)) return(NULL)
  rows <- lapply(unique(countries), function(country) {
    d <- prefetched$by_country[[country]]
    if (is.null(d) || nrow(d) == 0 || is.null(d$date)) return(NULL)
    out <- data.frame(country = country, year = suppressWarnings(as.integer(d$date)),
                      stringsAsFactors = FALSE)
    for (col in names(MACRO_COLUMNS)) {
      code <- MACRO_COLUMNS[[col]]
      out[[col]] <- if (code %in% names(d)) suppressWarnings(as.numeric(d[[code]])) else NA_real_
    }
    out
  })
  panel <- do.call(rbind, rows[!vapply(rows, is.null, logical(1))])
  if (is.null(panel) || nrow(panel) == 0) return(NULL)
  has_value <- rowSums(!is.na(panel[names(MACRO_COLUMNS)])) > 0 & !is.na(panel$year)
  if (!any(has_value)) return(NULL)
  last <- if (is.null(end_year)) max(panel$year[has_value]) else as.integer(end_year)
  panel <- panel[has_value & panel$year > last - years & panel$year <= last, , drop = FALSE]
  if (nrow(panel) == 0) return(NULL)
  rownames(panel) <- NULL
  panel
}

#' Label for a Macro Context test: the indicator and the years it covers.
#' @param panel Output of `macro_panel_data()`.
#' @param label Indicator label.
#' @export
macro_test_label <- function(panel, label) {
  paste0(label, " (annual values ", min(panel$year), " to ", max(panel$year), ")")
}

# app/logic/firm_aggregates.R
# Country, size and sector figures built from the firms themselves.
#
# The Enterprise Surveys are firm-level samples with a sampling weight per firm
# (`sample_weight`, the survey's `wt`). A country's figure for a survey is the
# weighted mean over the firms that answered; a figure for small firms (or for
# a sector) uses only the firms of that size (or sector). Each country is
# shown at its latest survey unless the Year filter picks other years.
#
# The precomputed tables (latest, country_panel, country_sector, country_size,
# country_region, regional) are built with these functions, and pages that need
# a combination no table holds (a sector and a size, a sector in given years)
# compute it here from the firm rows.

box::use(
  stats[complete.cases]
)

# Columns that describe a country rather than measure it.
COUNTRY_ATTRIBUTES <- c("country_code", "region", "income")
# Columns that are never averaged.
NOT_INDICATORS <- c("year", "sample_weight", "sample_size", "lat", "lng", "pooled",
                    "cell_id", "female_ownership")

#' Indicator columns of a firm table: every numeric column that is not a key
#' (nor a per-indicator weight column, `<col>__w`, of the public cell rows)
#' @param rows Firm rows
#' @return Character vector of column names
#' @export
indicator_columns <- function(rows) {
  numeric <- names(rows)[vapply(rows, is.numeric, logical(1))]
  setdiff(numeric[!grepl("__w$", numeric)], NOT_INDICATORS)
}

#' Rows from each country's latest survey
#' @param rows Firm rows with `country` and `year`
#' @return The rows whose year is their country's most recent survey year
#' @export
latest_survey_rows <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0) return(rows)
  last <- tapply(rows$year, rows$country, max, na.rm = TRUE)
  keep <- !is.na(rows$year) & !is.na(rows$country) & rows$year == last[rows$country]
  rows[keep, , drop = FALSE]
}

#' Sampling weight of each row
#'
#' The survey's weight where the rows carry one. Rows without a usable weight
#' count 0. When no row has a weight every row counts 1. (The public aggregated
#' stand-in rows carry a weight per indicator instead, `<col>__w`; group_means()
#' uses those.)
#'
#' @param rows Firm rows
#' @param weighted FALSE to count every row 1
#' @return Numeric vector of weights
#' @export
firm_weights <- function(rows, weighted = TRUE) {
  if (weighted && "sample_weight" %in% names(rows)) {
    w <- suppressWarnings(as.numeric(rows$sample_weight))
    if (any(!is.na(w) & w > 0)) {
      w[is.na(w) | w < 0] <- 0
      return(w)
    }
  }
  rep(1, nrow(rows))
}

#' Survey-weighted mean of the firms that answered
#' @param x Values
#' @param w Weights, same length
#' @return The weighted mean over non-missing x, or NA when none answered
#' @export
weighted_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

#' Weighted means of indicators by group
#'
#' One row per combination of `by` present in the rows. Each indicator is the
#' weighted mean over the firms in the group that answered it; `sample_size`
#' counts the group's firms. `carry` columns describe the group (a country's
#' region, income group or survey year) and take their first non-missing value.
#'
#' Rows of the public aggregated stand-in (data_artifacts$expand_cells()) carry
#' a weight per indicator, `<col>__w`: each answering row holds its cell's
#' survey weight for that indicator, shared over the cell's respondents, so the
#' result equals the firm-level weighted mean of the firms the cells publish.
#'
#' @param rows Firm rows
#' @param by Grouping columns
#' @param indicators Columns to average (default: every indicator column)
#' @param carry Descriptive columns to keep
#' @param weighted FALSE for plain means
#' @return Data frame: `by`, indicators, `carry`, sample_size
#' @export
group_means <- function(rows, by, indicators = NULL, carry = character(0), weighted = TRUE) {
  if (is.null(indicators)) indicators <- indicator_columns(rows)
  indicators <- intersect(setdiff(indicators, c(by, carry)), names(rows))
  carry <- intersect(setdiff(carry, by), names(rows))
  rows <- rows[complete.cases(rows[by]), , drop = FALSE]
  if (nrow(rows) == 0) {
    out <- rows[0, c(by, indicators, carry), drop = FALSE]
    out$sample_size <- integer(0)
    return(as.data.frame(out))
  }
  key <- interaction(rows[by], drop = TRUE, lex.order = TRUE, sep = "\r")
  w <- firm_weights(rows, weighted)
  first <- match(levels(key), key)
  out <- as.data.frame(rows[first, by, drop = FALSE])
  for (col in indicators) {
    x <- suppressWarnings(as.numeric(rows[[col]]))
    wc <- w
    if (weighted && paste0(col, "__w") %in% names(rows)) {
      wc <- rows[[paste0(col, "__w")]]
      wc[is.na(wc)] <- 0
    }
    ok <- !is.na(x) & wc > 0
    num <- rowsum(ifelse(ok, x * wc, 0), key, reorder = TRUE)[, 1]
    den <- rowsum(ifelse(ok, wc, 0), key, reorder = TRUE)[, 1]
    out[[col]] <- ifelse(den > 0, num / den, NA_real_)
  }
  for (col in carry) {
    v <- rows[[col]]
    has <- !is.na(v)
    pos <- match(levels(key), key[has])
    out[[col]] <- v[has][pos]
  }
  out$sample_size <- as.integer(tabulate(key, nbins = nlevels(key)))
  rownames(out) <- NULL
  out
}

#' The precomputed country tables, built from firm rows
#'
#' - latest: one row per country, its latest survey.
#' - country_panel: one row per country and survey year.
#' - country_sector, country_size, country_region: one row per country and
#'   sector (or size, or region), latest survey, from the firms of that group.
#' - regional: one row per region, the plain mean of its countries' latest
#'   values (each country counts once, as the pages average countries).
#'
#' @param rows Firm rows (processed.parquet)
#' @param indicators Indicator columns (default: every indicator column)
#' @param weighted FALSE for plain means
#' @return Named list of data frames
#' @export
build_country_tables <- function(rows, indicators = NULL, weighted = TRUE) {
  if (is.null(indicators)) indicators <- indicator_columns(rows)
  last <- latest_survey_rows(rows)
  attrs <- COUNTRY_ATTRIBUTES
  latest <- group_means(last, "country", indicators, c(attrs, "year"), weighted)
  tables <- list(
    latest = latest,
    country_panel = group_means(rows, c("country", "year"), indicators, attrs, weighted),
    country_sector = group_means(last, c("country", "sector"), indicators,
                                 c(attrs, "year"), weighted),
    country_size = group_means(last, c("country", "firm_size"), indicators,
                               c(attrs, "year"), weighted),
    country_region = group_means(last, c("country", "region"), indicators,
                                 c("country_code", "income", "year"), weighted)
  )
  tables$regional <- regional_table(latest, indicators)
  tables
}

#' Regions as the plain mean of their countries' values (each country once)
#'
#' @param latest One row per country with `region` and `sample_size`
#' @param indicators Indicator columns to average
#' @return One row per region, with countries_count and sample_size (firms)
#' @export
regional_table <- function(latest, indicators) {
  countries <- latest[!is.na(latest$region), , drop = FALSE]
  regional <- group_means(countries, "region", intersect(indicators, names(countries)),
                          weighted = FALSE)
  regional$countries_count <- regional$sample_size
  firms <- rowsum(countries$sample_size, countries$region)
  regional$sample_size <- as.integer(firms[match(regional$region, rownames(firms)), 1])
  regional
}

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
#
# An indicator the World Bank publishes as a median (outage duration, outage
# losses, days to a water or internet connection) is a survey-weighted median,
# not a mean (app/logic/indicator_methods.R). Every figure is shown however few
# firms answered; it is blank only when none did.

box::use(
  stats[complete.cases],
  app/logic/indicator_methods[indicator_statistic]
)

# Columns that describe a country rather than measure it.
COUNTRY_ATTRIBUTES <- c("country_code", "region", "income")
# Columns that are never averaged.
NOT_INDICATORS <- c("year", "sample_weight", "sample_size", "lat", "lng", "pooled",
                    "cell_id", "n_firms", "female_ownership")

#' Indicator columns of a firm table: every numeric column that is not a key
#' (nor a per-indicator weight or count column, `<col>__w` or `<col>__n`, of
#' the public cell rows)
#' @param rows Firm rows
#' @return Character vector of column names
#' @export
indicator_columns <- function(rows) {
  numeric <- names(rows)[vapply(rows, is.numeric, logical(1))]
  setdiff(numeric[!grepl("__[wn]$", numeric)], NOT_INDICATORS)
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

#' Survey-weighted median, as Stata computes it with analytic weights
#'
#' The Enterprise Surveys compute their medians in Stata. With the values
#' sorted and W_i the running sum of weights, the median is the first value
#' whose W_i reaches half the total weight; when W_i equals half the total
#' exactly, it is the average of that value and the next.
#'
#' @param x Values
#' @param w Weights, same length
#' @return The weighted median over non-missing x, or NA when none answered
#' @export
weighted_median <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- cumsum(w); half <- cw[length(cw)] / 2
  i <- which(cw >= half * (1 - 1e-12))[1]
  if (i < length(x) && abs(cw[i] - half) <= 1e-9 * cw[length(cw)]) (x[i] + x[i + 1]) / 2 else x[i]
}

#' Weighted means of indicators by group
#'
#' One row per combination of `by` present in the rows. Each indicator is the
#' weighted mean over the firms in the group that answered it; `sample_size`
#' counts the group's firms. `carry` columns describe the group (a country's
#' region, income group or survey year) and take their first non-missing value.
#'
#' Rows of the public aggregated stand-in (data_artifacts$aggregated_rows(),
#' marked by `cell_id`) are cells, not firms: each holds a mean over the firms
#' that answered, weighted here by `<col>__w` (the sum of their survey weights;
#' by `<col>__n`, how many answered, for plain means), and `sample_size` adds
#' up their `n_firms`. So the result equals the firm-level one. Firm rows may
#' carry `<col>__w` too: the follow-up weight of the 2023
#' follow-up surveys for the questions they collected (wbes_data.R).
#'
#' Columns the method table marks "median" get the survey-weighted median of
#' the group's firms instead of the mean. Cells hold means, not firms, so on
#' the aggregated stand-in (rows with `cell_id`) those columns are left blank.
#' A figure is blank only when no firm of the group answered.
#'
#' @param rows Firm rows
#' @param by Grouping columns
#' @param indicators Columns to average (default: every indicator column)
#' @param carry Descriptive columns to keep
#' @param weighted FALSE for plain means (and no medians)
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
  stand_in <- "cell_id" %in% names(rows)
  for (col in indicators) {
    x <- suppressWarnings(as.numeric(rows[[col]]))
    wc <- w
    if (stand_in) {
      # a cell's mean counts with its respondents' weight sum (plain means: their number)
      wcol <- paste0(col, if (weighted) "__w" else "__n")
      if (!wcol %in% names(rows)) wcol <- paste0(col, "__n")
      wc <- if (wcol %in% names(rows)) as.numeric(rows[[wcol]]) else rep(1, nrow(rows))
      wc[is.na(wc)] <- 0
    } else if (weighted && paste0(col, "__w") %in% names(rows)) {
      wc <- rows[[paste0(col, "__w")]]
      wc[is.na(wc)] <- 0
    }
    ok <- !is.na(x) & wc > 0
    if (weighted && indicator_statistic(col) == "median") {
      val <- if (stand_in) {
        rep(NA_real_, nlevels(key))
      } else {
        idx <- split(which(ok), key[ok], drop = FALSE)
        vapply(levels(key), function(k) {
          i <- idx[[k]]
          if (length(i) == 0) NA_real_ else weighted_median(x[i], wc[i])
        }, numeric(1), USE.NAMES = FALSE)
      }
    } else {
      num <- rowsum(ifelse(ok, x * wc, 0), key, reorder = TRUE)[, 1]
      den <- rowsum(ifelse(ok, wc, 0), key, reorder = TRUE)[, 1]
      val <- ifelse(den > 0, num / den, NA_real_)
    }
    out[[col]] <- unname(val)
  }
  for (col in carry) {
    v <- rows[[col]]
    has <- !is.na(v)
    pos <- match(levels(key), key[has])
    out[[col]] <- v[has][pos]
  }
  out$sample_size <- if (stand_in && "n_firms" %in% names(rows)) {
    as.integer(rowsum(rows$n_firms, key, reorder = TRUE)[, 1])   # cells: their firms
  } else {
    as.integer(tabulate(key, nbins = nlevels(key)))
  }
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

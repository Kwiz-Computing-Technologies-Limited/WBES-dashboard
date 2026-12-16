# app/logic/country_data.R
# The country values a page shows for the sidebar filters.
#
# Every figure is a survey-weighted mean over the firms the filters keep, per
# country (and per firm size or sector when a page compares those). The firms
# are each country's latest survey, all its surveys pooled ("All Years"), or the
# years picked. A sector or size filter keeps only the firms in that sector or
# of that size, so "small firms" means each country's own small firms, never
# whole countries labelled small.
#
# The common cases come straight from the precomputed tables (latest,
# country_panel, country_size, country_sector). Other combinations are worked
# out from the firm rows and kept, so each is computed once per app process.

box::use(
  app/logic/firm_aggregates[group_means, latest_survey_rows],
  app/logic/shared_filters[apply_common_filters],
  app/logic/custom_regions[filter_by_region]
)

# Results computed from firm rows, shared by every session of this process.
.cache <- new.env(parent = emptyenv())
CACHE_LIMIT <- 200L

is_active <- function(x) !is.null(x) && length(x) > 0 && !all(x %in% c("all", "", NA))

#' Which survey years the Year filter asks for
#'
#' @param year The Year filter value: "latest" (the default), "all", or years
#' @return list(mode = "latest" | "all" | "years", years = numeric)
#' @export
year_choice <- function(year) {
  if (is.null(year) || length(year) == 0 || all(is.na(year)) || "latest" %in% year) {
    return(list(mode = "latest", years = numeric(0)))
  }
  years <- suppressWarnings(as.numeric(year[year != "all"]))
  years <- years[!is.na(years)]
  if (length(years) == 0) return(list(mode = "all", years = numeric(0)))
  list(mode = "years", years = years)
}

#' The precomputed table that holds exactly the firms the filters keep
#'
#' Each economy's latest survey with no sector or size filter is the latest
#' table; with a size (or sector) breakdown, country_size (or country_sector);
#' chosen survey years with no sector or size filter, country_panel. Anything
#' else (All Years, a sector or size filter, custom sector groups, several
#' breakdowns) is worked out from the firm rows.
#'
#' @param filters The sidebar filters (NULL for none)
#' @param group NULL, "firm_size" or "sector" (as country_values())
#' @return The table's name, or NULL when the figures come from firm rows
#' @export
view_table <- function(filters = NULL, group = NULL) {
  f <- if (is.null(filters)) list() else filters
  yc <- year_choice(f$year)
  sector_on <- is_active(f$sector)
  size_on <- is_active(f$firm_size)
  group_key <- if (is.null(group)) "country" else if (length(group) == 1) group else "several"
  if (yc$mode == "latest") {
    return(switch(group_key,
      country = if (!sector_on && !size_on) "latest",
      firm_size = if (!sector_on) "country_size",
      sector = if (!size_on && !(sector_on && grepl("^custom:", f$sector[1]))) "country_sector",
      NULL
    ))
  }
  if (yc$mode == "years" && is.null(group) && !sector_on && !size_on) return("country_panel")
  NULL
}

#' Country values for the sidebar filters
#'
#' @param data The app data list (latest, country_panel, country_size,
#'   country_sector, processed, firm_data_mode)
#' @param filters The sidebar filters: region, sector, firm_size, income, year,
#'   custom_regions, custom_sectors (NULL for none)
#' @param group NULL for one row per country, or "firm_size" / "sector" for one
#'   row per country and group, each from that group's own firms
#' @return Data frame with country, country_code, region, income, the group
#'   column, year (the survey year, or each year picked), sample_size and every
#'   indicator
#' @export
country_values <- function(data, filters = NULL, group = NULL) {
  if (is.null(data)) return(NULL)
  f <- if (is.null(filters)) list() else filters
  yc <- year_choice(f$year)
  sector_on <- is_active(f$sector)
  size_on <- is_active(f$firm_size)

  by_place <- function(d) {
    if (is.null(d)) return(d)
    apply_common_filters(
      d, region_value = f$region, income_value = f$income,
      custom_regions = f$custom_regions, filter_by_region_fn = filter_by_region
    )
  }
  by_group <- function(d) {
    if (is.null(d)) return(d)
    apply_common_filters(
      d, sector_value = if (sector_on) f$sector else "all",
      firm_size_value = if (size_on) f$firm_size else "all",
      custom_sectors = f$custom_sectors
    )
  }

  # Precomputed tables, where one holds exactly the firms asked for.
  # Several grouping columns (a size and a sector) always come from the firms
  group_key <- if (is.null(group)) "country" else if (length(group) == 1) group else "several"
  tbl_name <- view_table(f, group)
  if (!is.null(tbl_name) && !is.null(data[[tbl_name]])) {
    if (tbl_name == "country_panel") {
      return(by_place(data$country_panel[data$country_panel$year %in% yc$years, , drop = FALSE]))
    }
    return(by_place(by_group(data[[tbl_name]])))
  }

  rows <- data$processed
  if (is.null(rows)) {
    # No firm rows (an artifact set without them): the nearest table, filtered.
    fallback <- switch(group_key, country = data$latest,
                       firm_size = data$country_size, sector = data$country_sector)
    return(by_place(by_group(fallback)))
  }

  key <- paste(deparse(list(f$region, f$income, f$custom_regions, f$sector, f$firm_size,
                            f$custom_sectors, yc, group, nrow(rows), data$firm_data_mode)),
               collapse = "")
  if (!is.null(.cache[[key]])) return(.cache[[key]])

  rows <- firm_rows(data, f)
  by <- c("country", if (yc$mode == "years") "year", group)
  carry <- c("country_code", "region", "income", if (yc$mode == "latest") "year")
  out <- group_means(rows, by, carry = carry)

  if (length(ls(.cache)) >= CACHE_LIMIT) rm(list = ls(.cache), envir = .cache)
  assign(key, out, envir = .cache)
  out
}

#' The firm rows the sidebar filters keep
#'
#' Each country's latest survey (or the years the Year filter picks, or all of
#' them), in the regions, income groups, sectors and sizes chosen.
#'
#' @param data The app data list
#' @param filters The sidebar filters (NULL for none)
#' @return Firm rows, or NULL when the data has none
#' @export
firm_rows <- function(data, filters = NULL) {
  rows <- data$processed
  if (is.null(rows)) return(NULL)
  f <- if (is.null(filters)) list() else filters
  yc <- year_choice(f$year)
  rows <- switch(yc$mode,
    latest = latest_survey_rows(rows),
    years = rows[!is.na(rows$year) & rows$year %in% yc$years, , drop = FALSE],
    all = rows
  )
  apply_common_filters(
    rows, region_value = f$region, income_value = f$income,
    sector_value = f$sector, firm_size_value = f$firm_size,
    custom_regions = f$custom_regions, custom_sectors = f$custom_sectors,
    filter_by_region_fn = filter_by_region
  )
}

#' Add map coordinates (lat, lng) to country rows
#' @param d Country rows
#' @param data The app data list
#' @return d with lat and lng where known
#' @export
with_coordinates <- function(d, data) {
  coords <- data$country_coordinates
  if (is.null(d) || nrow(d) == 0 || is.null(coords) || "lat" %in% names(d)) return(d)
  if (!all(c("lat", "lng") %in% names(coords))) return(d)
  merge(d, coords[, c("country", "lat", "lng")], by = "country", all.x = TRUE)
}

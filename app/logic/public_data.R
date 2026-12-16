# app/logic/public_data.R
# The public (aggregated) data set: the firm table collapsed into cells.
#
# A public host (shinyapps.io) must not carry the World Bank's firm-level file,
# so the public copy reads cells instead: every firm in exactly one cell, by
# economy, survey year, region, income group, sector, size and ownership. Each
# cell holds, for every indicator, `<col>` (the survey-weighted mean over the
# firms that answered), `<col>__n` (how many answered) and `<col>__w` (the sum
# of their survey weights), so any coarser mean taken from the cells equals the
# firm-level weighted mean over the same firms. No cell is pooled, dropped or
# blanked, however few firms it holds (Jean, 15 Dec 2026: show everything), so
# the public copy's means, counts and economies are the full survey data's.
#
# Every published table is rebuilt from the cells (public_table()), so the
# tables and the figures the app works out from the cells always agree. The
# rules are the firm-level figures' own (app/logic/firm_aggregates.R): a figure
# is blank only when no firm answered, and an indicator the World Bank
# publishes as a median is not in the cells, as a median cannot be rebuilt from
# means. The published tables keep the firm-level medians of their templates
# (build_public_set()); a figure the app works out from the cells shows the
# median as not available.

box::use(
  dplyr[group_by, summarise, across, all_of, inner_join],
  stats[complete.cases],
  app/logic/firm_aggregates[firm_weights, regional_table, indicator_columns],
  app/logic/indicator_methods[MEDIAN_COLUMNS]
)

# Columns that identify a cell
#' @export
CELL_KEYS <- c("country", "country_code", "year", "region", "income",
               "sector", "firm_size", "female_ownership")

# One string per row identifying its cell, NA keys included
cell_key <- function(rows, keys) {
  do.call(paste, c(lapply(rows[keys], function(v) ifelse(is.na(v), "\u0001", as.character(v))),
                   sep = "\r"))
}

#' Collapse firm rows into cells of survey-weighted means
#'
#' @param firms Firm rows with the CELL_KEYS columns and `sample_weight`
#' @param indicators Indicator columns
#' @return One row per cell: the keys, `n_firms`, and for each
#'   indicator `<col>` (weighted mean over the firms that answered), `<col>__n`
#'   (how many answered) and `<col>__w` (the sum of their weights)
#' @export
collapse_cells <- function(firms, indicators) {
  keys <- CELL_KEYS
  key <- cell_key(firms, keys)
  groups <- unique(key)
  g <- factor(key, levels = groups)
  out <- as.data.frame(firms[match(groups, key), keys, drop = FALSE])
  out$n_firms <- as.integer(tabulate(g, nbins = length(groups)))
  w_all <- firm_weights(firms)
  for (col in indicators) {
    x <- suppressWarnings(as.numeric(firms[[col]]))
    # A question from the 2023 follow-up surveys carries its own weight (`<col>__w`)
    w <- w_all
    if (paste0(col, "__w") %in% names(firms)) {
      w <- suppressWarnings(as.numeric(firms[[paste0(col, "__w")]]))
      w[is.na(w)] <- 0
    }
    ok <- !is.na(x) & w > 0
    num <- rowsum(ifelse(ok, x * w, 0), g, reorder = TRUE)[, 1]
    den <- rowsum(ifelse(ok, w, 0), g, reorder = TRUE)[, 1]
    n <- rowsum(as.integer(ok), g, reorder = TRUE)[, 1]
    out[[col]] <- ifelse(den > 0, num / den, NA_real_)
    out[[paste0(col, "__n")]] <- as.integer(n)
    out[[paste0(col, "__w")]] <- as.numeric(den)
  }
  rownames(out) <- NULL
  out
}

#' Indicator columns of a cell table (those with a `<col>__n` count)
#' @param cells Cell table
#' @return Character vector of indicator column names
#' @export
cell_indicators <- function(cells) {
  sub("__n$", "", grep("__n$", names(cells), value = TRUE))
}

#' Aggregate cells to a grouping, as the firm-level tables would be
#'
#' Means are weighted by the respondents' survey weights (`<col>__w`; by
#' respondent counts for cells without them), so they equal the firm-level
#' weighted mean over the same firms. As at firm level, a figure is blank only
#' when no firm over its cells answered. Rows whose key is missing (NA) are left
#' out, exactly as the firm-level grouping leaves out firms with that value
#' missing.
#'
#' @param cells Cell table
#' @param keys Grouping columns
#' @return One row per key combination: keys, sample_size and indicator means
#' @export
aggregate_cells <- function(cells, keys) {
  inds <- cell_indicators(cells)
  cells <- cells[complete.cases(cells[keys]), , drop = FALSE]
  sums <- cells
  for (col in inds) {
    n <- cells[[paste0(col, "__n")]]
    n[is.na(n)] <- 0L
    w <- if (paste0(col, "__w") %in% names(cells)) cells[[paste0(col, "__w")]] else n
    w[is.na(w) | n == 0] <- 0
    sums[[paste0(col, "__w")]] <- w
    sums[[paste0(col, "__n")]] <- n
    sums[[col]] <- ifelse(w > 0, cells[[col]] * w, 0)
  }
  out <- sums |>
    group_by(across(all_of(keys))) |>
    summarise(
      sample_size = sum(n_firms),
      across(all_of(c(inds, paste0(inds, "__w"), paste0(inds, "__n"))), sum),
      .groups = "drop"
    )
  for (col in inds) {
    w <- out[[paste0(col, "__w")]]
    n <- out[[paste0(col, "__n")]]
    out[[col]] <- ifelse(w > 0, out[[col]] / w, NA_real_)
  }
  out[, c(keys, "sample_size", inds)]
}

#' Rebuild a published table from the cells
#'
#' Keeps the template's rows (for the key combinations the cells cover) and its
#' descriptive columns (names, coordinates, income group...), and replaces
#' every indicator the cells carry, plus sample_size, with values aggregated
#' from the cells. Indicators the cells do not carry (the medians) are kept as
#' they are.
#'
#' @param template The table as built from all firms
#' @param cells Cell table
#' @param keys The template's grouping columns
#' @return The public version of the table
#' @export
public_table <- function(template, cells, keys) {
  agg <- aggregate_cells(cells, keys)
  replaced <- intersect(c("sample_size", cell_indicators(cells)), names(template))
  kept <- template[, setdiff(names(template), replaced), drop = FALSE]
  out <- inner_join(kept, agg[, c(keys, replaced)], by = keys)
  out[, names(template)]
}

#' The cells of each country's latest survey
#' @param cells Cell table
#' @return The cells whose year is their country's most recent survey year
#' @export
latest_cells <- function(cells) {
  last <- tapply(cells$year, cells$country, max, na.rm = TRUE)
  cells[!is.na(cells$year) & cells$year == last[cells$country], , drop = FALSE]
}

# The published tables, the cells each is built from, and its grouping (see
# firm_aggregates$build_country_tables(), which builds them from firms).
PUBLIC_TABLES <- list(
  latest = list(keys = c("country", "country_code"), latest = TRUE),
  country_panel = list(keys = c("country", "year"), latest = FALSE),
  country_sector = list(keys = c("country", "country_code", "sector"), latest = TRUE),
  country_size = list(keys = c("country", "country_code", "firm_size"), latest = TRUE),
  country_region = list(keys = c("country", "country_code", "region"), latest = TRUE)
)

#' Every table published with the cells, rebuilt from the cells alone
#'
#' Each country at its latest survey (the panel keeps every year), survey-
#' weighted, as the firm-level tables are; regions are the plain mean of their
#' countries, as there.
#'
#' @param cells Cell table
#' @param templates The firm-level tables (data/processed), by name
#' @return Named list of public tables
#' @export
build_public_tables <- function(cells, templates) {
  out <- list()
  for (name in names(PUBLIC_TABLES)) {
    spec <- PUBLIC_TABLES[[name]]
    source <- if (spec$latest) latest_cells(cells) else cells
    out[[name]] <- public_table(templates[[name]], source, spec$keys)
  }
  # every indicator of the latest table: the cells' means and the kept medians
  out$regional <- regional_table(out$latest, indicator_columns(out$latest))
  out
}

#' The public data set, built from the firm table
#'
#' Every firm goes into its cell (collapse_cells()), however few firms the cell
#' holds, and every published table is rebuilt from the cells
#' (build_public_tables()).
#'
#' The cells carry only the indicators published as means. A median (outage
#' duration, outage losses, days to a water or internet connection) cannot be
#' rebuilt from cell means, so it is not in the cells: the published tables
#' keep their templates' firm-level medians (each economy's latest survey, each
#' survey year, sector, size and region; the same figures the repository's
#' data/processed tables publish), and a figure the app works out from the
#' cells shows the median as not available.
#'
#' @param firms Firm rows (processed.parquet)
#' @param templates The firm-level tables (data/processed), by name
#' @return list(cells, tables, firms (firm rows read), in_cells (firms the
#'   cells hold))
#' @export
build_public_set <- function(firms, templates) {
  indicators <- setdiff(indicator_columns(firms), MEDIAN_COLUMNS)
  cells <- collapse_cells(firms, indicators)
  list(
    cells = cells,
    tables = build_public_tables(cells, templates),
    firms = nrow(firms),
    in_cells = sum(cells$n_firms)
  )
}

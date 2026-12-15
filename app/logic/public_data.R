# app/logic/public_data.R
# Disclosure control for the public (aggregated) data set.
#
# Two ways a published cell set can still reveal individual firms:
#
# 1. Item-level: a cell has at least MIN_CELL firms, but a given question may
#    have been answered by fewer. Its mean over 1-4 respondents is their own
#    answers. suppress_small_items() blanks those values.
#
# 2. Differencing: a table published beside the cells, computed from ALL firms
#    (e.g. a country-sector mean over firms whose sector was withheld from the
#    cells), minus the cells it covers isolates the withheld firms. Every public
#    table is therefore rebuilt from the published cells alone
#    (public_table()), so subtracting cells from it recovers nothing new.
#
# Cells come from scripts/build_public_cells.R: `<col>` is the survey-weighted
# mean over the firms that answered, `<col>__n` how many did and `<col>__w` the
# sum of their survey weights, so any coarser mean taken from the cells equals
# the firm-level weighted mean over the firms they publish.
#
# The same rules as the firm-level figures apply (app/logic/indicator_methods.R):
# - a figure needs at least MIN_RESPONDENTS (30) firms that answered, counted
#   over the cells it is built from;
# - an indicator the World Bank publishes as a median is not in the cells, as a
#   median cannot be rebuilt from means. The published tables keep the firm-level
#   medians of their templates (build_public_set()); a figure the app works out
#   from the cells shows it as not available.

box::use(
  dplyr[group_by, summarise, across, all_of, inner_join],
  stats[complete.cases, ave],
  app/logic/firm_aggregates[firm_weights, regional_table, indicator_columns],
  app/logic/indicator_methods[MEDIAN_COLUMNS, min_respondents]
)

#' Smallest group of firms the public data publishes (scripts/build_public_cells.R)
#' @export
MIN_CELL <- 5L

# Columns that identify a cell (as well as `pooled`, the disclosure stage)
#' @export
CELL_KEYS <- c("country", "country_code", "year", "region", "income",
               "sector", "firm_size", "female_ownership")

# Attributes withheld, stage by stage, from cells smaller than MIN_CELL
WITHHOLD_STAGES <- list(
  character(0),                                  # full detail
  "sector",                                      # sector withheld
  c("sector", "firm_size"),                      # + size withheld
  c("sector", "firm_size", "female_ownership")   # + ownership withheld
)

# One string per row identifying its cell, NA keys included
cell_key <- function(rows, keys) {
  do.call(paste, c(lapply(rows[keys], function(v) ifelse(is.na(v), "\u0001", as.character(v))),
                   sep = "\r"))
}

#' Pool small cells in stages, withholding the finest attribute first
#'
#' Firms in a cell of fewer than `min_cell` firms have their sector blanked
#' and are pooled again; if still too few, their size too; then their
#' ownership. Firms still in too small a cell are dropped.
#'
#' @param firms Firm rows with the CELL_KEYS columns
#' @param min_cell Smallest cell that may be published
#' @return list(kept = firm rows with `pooled` (0 to 3, the stage), dropped)
#' @export
pool_firms <- function(firms, min_cell) {
  kept <- list()
  rest <- firms
  for (i in seq_along(WITHHOLD_STAGES)) {
    for (col in WITHHOLD_STAGES[[i]]) rest[[col]] <- rest[[col]][rep(NA_integer_, nrow(rest))]
    key <- cell_key(rest, CELL_KEYS)
    size <- as.integer(table(key)[key])
    ok <- size >= min_cell
    stage <- rest[ok, , drop = FALSE]
    stage$pooled <- rep(i - 1L, nrow(stage))
    kept[[i]] <- stage
    rest <- rest[!ok, , drop = FALSE]
  }
  list(kept = do.call(rbind, kept), dropped = rest)
}

#' Collapse firm rows into cells of survey-weighted means
#'
#' @param firms Firm rows with the CELL_KEYS columns, `pooled` and
#'   `sample_weight`
#' @param indicators Indicator columns
#' @return One row per cell: the keys, `pooled`, `n_firms`, and for each
#'   indicator `<col>` (weighted mean over the firms that answered), `<col>__n`
#'   (how many answered) and `<col>__w` (the sum of their weights)
#' @export
collapse_cells <- function(firms, indicators) {
  keys <- c(CELL_KEYS, "pooled")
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

#' Blank indicator values answered by fewer than `min_cell` firms in a cell
#'
#' @param cells Cell table
#' @param min_cell Smallest number of respondents a published mean may rest on
#' @return The cell table with those means set to NA and their counts to 0
#' @export
suppress_small_items <- function(cells, min_cell) {
  for (col in cell_indicators(cells)) {
    n <- cells[[paste0(col, "__n")]]
    small <- !is.na(n) & n > 0 & n < min_cell
    cells[[col]][small] <- NA_real_
    cells[[paste0(col, "__n")]][small] <- 0L
    if (paste0(col, "__w") %in% names(cells)) cells[[paste0(col, "__w")]][small] <- 0
  }
  cells
}

#' Aggregate cells to a grouping, as the firm-level tables would be
#'
#' Means are weighted by the respondents' survey weights (`<col>__w`; by
#' respondent counts for cells without them), so they equal the firm-level
#' weighted mean over the firms the cells publish. As at firm level, a figure
#' answered by fewer than `min_n` firms over its cells is left blank. Rows whose
#' key is withheld (NA) are left out, exactly as the firm-level filters leave out
#' firms with that value missing.
#'
#' @param cells Cell table (after suppress_small_items())
#' @param keys Grouping columns
#' @param min_n Fewest respondents a figure may rest on (min_respondents(), 30)
#' @return One row per key combination: keys, sample_size and indicator means
#' @export
aggregate_cells <- function(cells, keys, min_n = min_respondents()) {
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
    out[[col]] <- ifelse(w > 0 & n >= min_n, out[[col]] / w, NA_real_)
  }
  out[, c(keys, "sample_size", inds)]
}

#' Rebuild a published table from the cells
#'
#' Keeps the template's rows (for the key combinations the cells cover) and its
#' descriptive columns (names, coordinates, income group...), and replaces
#' every indicator the cells carry, plus sample_size, with values aggregated
#' from the cells. Indicators the cells do not carry are kept as they are:
#' with no cell-level values of them there is nothing to subtract.
#'
#' @param template The table as built from all firms
#' @param cells Cell table (after suppress_small_items())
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
#' @param cells Cell table (after suppress_small_items())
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
#' Firms are pooled into cells of at least `min_cell` (pool_firms()), collapsed
#' into survey-weighted means (collapse_cells()), and answers given by fewer
#' than `min_cell` firms of a cell are blanked (suppress_small_items()). Every
#' published table is then rebuilt from the cells (build_public_tables()).
#'
#' The cells carry only the indicators published as means. A median (outage
#' duration, outage losses, days to a water or internet connection) cannot be
#' rebuilt from cell means, so it is not in the cells: the published tables
#' keep their templates' firm-level medians (each economy, survey year, sector,
#' size and region, from at least MIN_RESPONDENTS firms that answered; the same
#' figures the repository's data/processed tables already publish), and a
#' figure the app works out from the cells shows the median as not available.
#'
#' @param firms Firm rows (processed.parquet)
#' @param templates The firm-level tables (data/processed), by name
#' @param min_cell Smallest cell that may be published
#' @return list(cells, tables, stages (firms kept at each pooling stage),
#'   dropped (firms left out), firms, blanked (indicator values blanked))
#' @export
build_public_set <- function(firms, templates, min_cell) {
  indicators <- setdiff(indicator_columns(firms), MEDIAN_COLUMNS)
  pooled <- pool_firms(firms, min_cell)
  cells <- collapse_cells(pooled$kept, indicators)
  answered <- function(x) sum(as.matrix(x[grep("__n$", names(x))]) > 0)
  before <- answered(cells)
  cells <- suppress_small_items(cells, min_cell)
  list(
    cells = cells,
    tables = build_public_tables(cells, templates),
    stages = tabulate(pooled$kept$pooled + 1L, nbins = length(WITHHOLD_STAGES)),
    dropped = nrow(pooled$dropped),
    firms = nrow(firms),
    blanked = before - answered(cells)
  )
}

#' The answers the public data publishes, as firm rows
#'
#' The firms pool_firms() keeps (with the attributes it withholds blanked), each
#' answer kept only where at least `min_cell` firms of its cell gave one, as
#' suppress_small_items() does, and the medians blank (they are not in the
#' cells). Every mean the aggregated mode shows is the firm-level weighted mean
#' over these rows; the tests and scripts/view_figures_report.R check that.
#'
#' @param firms Firm rows
#' @param min_cell Smallest cell that may be published
#' @return Firm rows
#' @export
published_answers <- function(firms, min_cell) {
  kept <- pool_firms(firms, min_cell)$kept
  key <- cell_key(kept, c(CELL_KEYS, "pooled"))
  w_all <- firm_weights(kept)
  for (col in indicator_columns(kept)) {
    if (col %in% MEDIAN_COLUMNS) {
      kept[[col]] <- NA_real_
      next
    }
    x <- suppressWarnings(as.numeric(kept[[col]]))
    w <- w_all
    if (paste0(col, "__w") %in% names(kept)) {
      w <- suppressWarnings(as.numeric(kept[[paste0(col, "__w")]]))
      w[is.na(w)] <- 0
    }
    ok <- !is.na(x) & w > 0
    n <- ave(as.integer(ok), key, FUN = sum)
    kept[[col]][ok & n < min_cell] <- NA
  }
  kept
}

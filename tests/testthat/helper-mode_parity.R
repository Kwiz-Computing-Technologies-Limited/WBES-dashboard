# tests/testthat/helper-mode_parity.R
# Checks each data mode's figures against their definition, worked out here
# from the firm rows, independently of the app's tables and cells:
# - firm data: the survey-weighted mean over the firms the filters keep (the
#   survey-weighted median for the indicators the World Bank publishes as
#   medians), however few firms answered; blank only when none did;
# - public (aggregated) data: the same means and counts, as nothing is left
#   out, pooled or blanked (Jean, 15 Dec 2026); each median equal to the firm
#   data's where a published table holds the firms in view, and N/A elsewhere,
#   with the note saying why;
# - nothing suppressed: in both modes, every figure some firm answered is shown.
# Used by test-mode_parity.R (made-up firms) and test-mode_parity_live.R (the
# full data, on Modal).

options(box.path = here::here())

box::use(
  testthat[expect_equal, expect_true, expect_false, expect_setequal, expect_identical],
  app/logic/firm_aggregates[weighted_median, firm_weights, indicator_columns, build_country_tables],
  app/logic/indicator_methods[MEDIAN_COLUMNS],
  app/logic/country_data[firm_rows, view_table, year_choice],
  app/logic/public_data[build_public_set],
  app/logic/data_artifacts[aggregated_rows],
  app/logic/view_figures[view_data, headline_figures, mode_notes, MEDIAN_NOTE]
)

# A figure by its definition: survey-weighted, over the firms that answered
by_definition <- function(x, w, median) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) return(NA_real_)
  if (median) weighted_median(x[ok], w[ok]) else sum(x[ok] * w[ok]) / sum(w[ok])
}

# Each economy's (or economy and year's) figures over the firm rows the filters
# keep, and how many firms answered each
expected_figures <- function(rows, f, cols) {
  sel <- firm_rows(list(processed = rows), f)
  years <- year_choice(f$year)$mode == "years"
  key <- if (years) paste(sel$country, sel$year, sep = " ") else sel$country
  keys <- sort(unique(key))
  groups <- split(seq_along(key), factor(key, levels = keys))
  w_all <- firm_weights(sel)
  out <- data.frame(key = keys, stringsAsFactors = FALSE)
  answered <- out
  for (col in cols) {
    x <- suppressWarnings(as.numeric(sel[[col]]))
    w <- w_all
    if (paste0(col, "__w") %in% names(sel)) {
      w <- suppressWarnings(as.numeric(sel[[paste0(col, "__w")]]))
      w[is.na(w)] <- 0
    }
    med <- col %in% MEDIAN_COLUMNS
    out[[col]] <- vapply(groups, function(i) by_definition(x[i], w[i], med), numeric(1),
                         USE.NAMES = FALSE)
    answered[[col]] <- vapply(groups, function(i) sum(!is.na(x[i]) & w[i] > 0), numeric(1),
                              USE.NAMES = FALSE)
  }
  list(values = out, answered = answered, firms = nrow(sel), economies = length(unique(sel$country)))
}

# The data in both modes, from firm rows: the firm data as the data build
# makes it, and the public data as scripts/build_public_cells.R publishes it and
# the app loads it (data_artifacts$load_precomputed())
mode_pair <- function(base, rows) {
  firm <- base
  tables <- build_country_tables(rows)
  firm[names(tables)] <- tables
  firm$processed <- rows
  firm$firm_data_mode <- "firm"
  pub <- build_public_set(rows, tables)
  aggregated <- firm
  aggregated[names(pub$tables)] <- pub$tables
  aggregated$processed <- aggregated_rows(pub$cells, pub$tables$latest)
  aggregated$firm_data_mode <- "aggregated"
  list(firm = firm, aggregated = aggregated)
}

# Every indicator of each economy in view, the headline counts and the notes,
# in both modes, against their definition, and that no figure a firm answered
# is blank. Returns how many figures it compared.
expect_mode_definitions <- function(firm, aggregated, f, case) {
  rows <- firm$processed
  cols <- intersect(indicator_columns(firm$latest), indicator_columns(rows))
  ef <- expected_figures(rows, f, cols)
  ea <- ef
  from_table <- !is.null(view_table(f))
  # the one difference: a median the cells cannot give is N/A, with a note
  if (!from_table) {
    for (col in intersect(MEDIAN_COLUMNS, cols)) ea$values[[col]] <- rep(NA_real_, nrow(ea$values))
  }
  years <- year_choice(f$year)$mode == "years"
  compared <- 0
  for (mode in c("firm", "aggregated")) {
    d <- if (mode == "firm") firm else aggregated
    e <- if (mode == "firm") ef else ea
    info <- function(what) paste(case, mode, what)
    cv <- view_data(d, f)
    key <- if (years) paste(cv$country, cv$year, sep = " ") else cv$country
    # every economy with a firm in view is shown
    expect_setequal(key, e$values$key)
    m <- match(e$values$key, key)
    for (col in cols) {
      got <- as.numeric(cv[[col]][m])
      expect_equal(got, e$values[[col]], tolerance = 1e-9, info = info(col))
      # nothing suppressed: a figure some firm answered is never blank
      shown <- mode == "firm" || !(col %in% MEDIAN_COLUMNS) || from_table
      if (shown) {
        expect_false(any(is.na(got) & ef$answered[[col]] > 0), info = info(paste(col, "suppressed")))
      }
      compared <- compared + nrow(e$values)
    }
    h <- headline_figures(d, f, cv)
    expect_equal(h$firms, e$firms, info = info("firms surveyed"))
    expect_equal(h$economies, e$economies, info = info("economies"))
    notes <- mode_notes(d, f)
    expect_identical(h$notes, notes, info = info("notes"))
    if (mode == "firm") {
      expect_identical(notes, character(0), info = info("no notes"))
    } else {
      # the only note: medians, where no published table holds them
      expect_identical(notes, if (from_table) character(0) else MEDIAN_NOTE, info = info("notes"))
    }
  }
  invisible(compared)
}

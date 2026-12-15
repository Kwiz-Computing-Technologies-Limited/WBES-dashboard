#!/usr/bin/env Rscript
# scripts/view_figures_report.R
# =============================================================================
# The figures the views show on the data the app really loads, in both data
# modes, compared figure by figure:
#   - firm mode: data/processed/processed.parquet (private; on Modal only)
#   - aggregated mode (WBES_DATA_MODE=aggregated): data/public/, written by
#     scripts/build_public_cells.R
# For each filter set it prints the headline figures, the domain figures, the
# obstacle shares and the average over the economies in view of every
# indicator, in each mode, beside the value its definition gives, worked out
# here from the firm rows:
#   - firm mode: survey-weighted means (medians where the World Bank publishes
#     medians) from at least 30 firms that answered;
#   - aggregated mode: the same means over the answers the public data publishes
#     (firms in groups of fewer than 5 left out, answers given by fewer than 5
#     firms of a group blanked), and each median equal to the firm data's where
#     a published table holds the firms in view, N/A elsewhere.
# ("economies" is how many economies in view have the figure, firm/aggregated.)
# Each gap between the modes is then "suppression" (the public data's rules
# explain it), "median N/A" (not in the public data for those filters), or
# "DIFFERENT" (another statistic: a fault). It also says whether the app shows
# the note that explains the gap. Then it runs the live parity tests.
# Prints counts and averages over many firms only, never a firm.
#
# Usage (from project root, on Modal: modal run deploy/modal/wbes_build.py --step figures)
#   Rscript scripts/view_figures_report.R
# =============================================================================
options(box.path = getwd())
box::use(
  app/logic/data_artifacts[load_precomputed],
  vf = app/logic/view_figures,
  app/logic/view_figures[DEFAULT_FILTERS, headline_figures, dataset_figures, view_data],
  app/logic/country_data[firm_rows, year_choice],
  app/logic/firm_aggregates[weighted_median, firm_weights, indicator_columns],
  app/logic/indicator_methods[MEDIAN_COLUMNS, min_respondents],
  app/logic/public_data[pool_firms, CELL_KEYS]
)

MIN_CELL <- 5L
f <- function(...) utils::modifyList(DEFAULT_FILTERS, list(...))
SETS <- list(
  defaults = f(), region_AFR = f(region = "AFR"), income_Low = f(income = "Low"),
  year_2019 = f(year = "2019"), sector_Manufacturing = f(sector = "Manufacturing"),
  all_years = f(year = "all"), region_SAR_small = f(region = "SAR", firm_size = "small(<20)")
)
NAMED <- c(
  outages = "power_outages_per_month", outage_duration = "outage_duration_hrs",
  generator = "firms_with_generator_pct", credit_line = "firms_with_credit_line_pct",
  bank_account = "firms_with_bank_account_pct", bribery = "bribery_incidence_pct",
  female_workers = "female_workers_pct", capacity = "capacity_utilization_pct",
  security_costs = "security_costs_pct",
  obstacle_finance = "IC.FRM.FINA.ZS", obstacle_electricity = "IC.FRM.ELEC.ZS",
  obstacle_corruption = "IC.FRM.CORR.ZS", obstacle_infrastructure = "IC.FRM.INFRA.ZS",
  obstacle_crime = "IC.FRM.CRIM.ZS", obstacle_workforce = "IC.FRM.WKFC.ZS"
)
has <- function(name) name %in% ls(vf)

# A precomputed table holds the firms in view (country_data's view_table())
from_table <- function(f) {
  mode <- year_choice(f$year)$mode
  plain <- all(f$sector %in% "all") && all(f$firm_size %in% "all")
  plain && mode %in% c("latest", "years")
}

# The answers the public data publishes, as firm rows (written out here, apart
# from the app's own code, as an independent check)
published <- function(firms) {
  kept <- pool_firms(firms, MIN_CELL)$kept
  key <- do.call(paste, c(lapply(kept[c(CELL_KEYS, "pooled")], function(v) {
    ifelse(is.na(v), "\001", as.character(v))
  }), sep = "\r"))
  w_all <- firm_weights(kept)
  for (col in indicator_columns(kept)) {
    if (col %in% MEDIAN_COLUMNS) { kept[[col]] <- NA_real_; next }
    x <- suppressWarnings(as.numeric(kept[[col]]))
    w <- w_all
    if (paste0(col, "__w") %in% names(kept)) {
      w <- suppressWarnings(as.numeric(kept[[paste0(col, "__w")]])); w[is.na(w)] <- 0
    }
    ok <- !is.na(x) & w > 0
    n <- stats::ave(as.integer(ok), key, FUN = sum)
    kept[[col]][ok & n < MIN_CELL] <- NA
  }
  kept
}

# Each economy's figures by definition over firm rows, then their average over
# the economies in view, with the headline counts
by_definition <- function(rows, f, cols) {
  sel <- firm_rows(list(processed = rows), f)
  key <- if (year_choice(f$year)$mode == "years") paste(sel$country, sel$year) else sel$country
  keys <- sort(unique(key))
  groups <- split(seq_along(key), factor(key, levels = keys))
  w_all <- firm_weights(sel)
  vals <- list()
  for (col in cols) {
    x <- suppressWarnings(as.numeric(sel[[col]]))
    w <- w_all
    if (paste0(col, "__w") %in% names(sel)) {
      w <- suppressWarnings(as.numeric(sel[[paste0(col, "__w")]])); w[is.na(w)] <- 0
    }
    med <- col %in% MEDIAN_COLUMNS
    vals[[col]] <- vapply(groups, function(i) {
      ok <- !is.na(x[i]) & w[i] > 0
      if (sum(ok) < min_respondents()) return(NA_real_)
      if (med) weighted_median(x[i][ok], w[i][ok]) else sum(x[i][ok] * w[i][ok]) / sum(w[i][ok])
    }, numeric(1), USE.NAMES = FALSE)
  }
  list(vals = vals, firms = nrow(sel), economies = length(unique(sel$country)))
}

avg <- function(v) { v <- v[!is.na(v)]; if (length(v)) mean(v) else NA_real_ }
n_with <- function(cv, col) if (is.null(cv) || !col %in% names(cv)) 0L else sum(!is.na(cv[[col]]))
same <- function(a, b, tol = 1e-6) (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && abs(a - b) <= tol * max(1, abs(b)))
show <- function(x) if (is.na(x)) "N/A" else format(round(x, 2), big.mark = ",", nsmall = 0)

load_mode <- function(mode) {
  if (mode == "aggregated") Sys.setenv(WBES_DATA_MODE = "aggregated") else Sys.unsetenv("WBES_DATA_MODE")
  d <- suppressMessages(load_precomputed("data"))
  Sys.unsetenv("WBES_DATA_MODE")
  d
}

firm <- load_mode("firm")
agg <- load_mode("aggregated")
stopifnot(identical(firm$firm_data_mode, "firm"), identical(agg$firm_data_mode, "aggregated"))
pub <- published(firm$processed)
cat(sprintf("firm rows %s; published firm rows %s; aggregated stand-in rows %s\n",
            format(nrow(firm$processed), big.mark = ","), format(nrow(pub), big.mark = ","),
            format(nrow(agg$processed), big.mark = ",")))
for (m in list(firm, agg)) {
  ds <- dataset_figures(m)
  cat(sprintf("data set (%s): %d economies, %d surveys, %s firms, %s-%s, %d indicators\n", m$firm_data_mode,
              ds$economies, ds$surveys, format(ds$firms, big.mark = ","), ds$first_year, ds$last_year,
              ds$indicators))
}

cols <- intersect(indicator_columns(firm$latest), indicator_columns(firm$processed))
tally <- list()
for (k in names(SETS)) {
  fs <- SETS[[k]]
  cv_f <- view_data(firm, fs)
  cv_a <- view_data(agg, fs)
  ef <- by_definition(firm$processed, fs, cols)
  ea <- by_definition(pub, fs, cols)
  tbl <- from_table(fs)
  notes <- if (has("mode_notes")) vf$mode_notes(agg, fs) else character(0)
  noted <- function(kind) {
    if (kind == "median") any(grepl("medians", notes)) else
      if (kind == "suppression") any(grepl("fewer than", notes)) else TRUE
  }
  hf <- headline_figures(firm, fs, cv_f)
  ha <- headline_figures(agg, fs, cv_a)
  ind_count <- function(vals) sum(vapply(names(vals), function(c) !grepl("^IC[.]FRM[.]", c) && any(!is.na(vals[[c]])), logical(1)))
  ea_ind <- ea$vals
  for (c in intersect(MEDIAN_COLUMNS, cols)) {
    ea_ind[[c]] <- if (tbl) ef$vals[[c]] else rep(NA_real_, length(ea_ind[[c]]))
  }
  rows <- list(
    list("economies", hf$economies, ha$economies, ef$economies, ea$economies, FALSE),
    list("firms surveyed", hf$firms, ha$firms, ef$firms, ea$firms, FALSE),
    # fewer indicators with the public data: medians N/A there when not from a table
    list("indicators with data", hf$indicators, ha$indicators, ind_count(ef$vals), ind_count(ea_ind),
         !tbl && ind_count(ea_ind) < ind_count(ef$vals))
  )
  for (nm in names(NAMED)) {
    c <- NAMED[[nm]]
    if (!c %in% cols) next
    med <- c %in% MEDIAN_COLUMNS
    exp_a <- if (med) { if (tbl) avg(ef$vals[[c]]) else NA_real_ } else avg(ea$vals[[c]])
    rows[[length(rows) + 1]] <- list(nm, avg(cv_f[[c]]), avg(cv_a[[c]]), avg(ef$vals[[c]]), exp_a, med,
                                     n_with(cv_f, c), n_with(cv_a, c))
  }
  # every other indicator's average over the economies in view, tallied
  others <- setdiff(cols, NAMED)
  for (c in others) {
    med <- c %in% MEDIAN_COLUMNS
    exp_a <- if (med) { if (tbl) avg(ef$vals[[c]]) else NA_real_ } else avg(ea$vals[[c]])
    rows[[length(rows) + 1]] <- list(paste0("~", c), avg(cv_f[[c]]), avg(cv_a[[c]]), avg(ef$vals[[c]]), exp_a, med,
                                     n_with(cv_f, c), n_with(cv_a, c))
  }
  cat(sprintf("\n== %s (%s; published table: %s) ==\n", k, hf$years_text, if (tbl) "yes" else "no, from the firm rows"))
  for (n in notes) cat("   note:", n, "\n")
  cat(sprintf("%-24s %12s %12s %9s %8s %8s  %s\n", "figure", "firm", "aggregated", "economies", "firm=def",
              "agg=def", "verdict"))
  for (r in rows) {
    fv <- r[[2]]; av <- r[[3]]; fd <- r[[4]]; ad <- r[[5]]; med <- r[[6]]
    f_ok <- same(fv, fd); a_ok <- same(av, ad)
    verdict <- if (same(av, fv)) "same" else if (!a_ok) "DIFFERENT" else
      if (med && (is.na(av) || r[[1]] == "indicators with data")) "median N/A" else "suppression"
    kind <- if (verdict == "median N/A") "median" else if (verdict == "suppression") "suppression" else "none"
    if (verdict %in% c("median N/A", "suppression")) verdict <- paste0(verdict, if (noted(kind)) ", noted" else ", NO NOTE")
    if (!f_ok) verdict <- paste(verdict, "| FIRM NOT BY DEFINITION")
    tally[[length(tally) + 1]] <- data.frame(set = k, figure = r[[1]], verdict = verdict)
    if (!startsWith(r[[1]], "~") || !grepl("^same", verdict)) {
      econ <- if (length(r) >= 8) sprintf("%d/%d", r[[7]], r[[8]]) else ""
      cat(sprintf("%-24s %12s %12s %9s %8s %8s  %s\n", substr(r[[1]], 1, 24), show(fv), show(av), econ,
                  if (f_ok) "yes" else "NO", if (a_ok) "yes" else "NO", verdict))
    }
  }
}
tally <- do.call(rbind, tally)
cat("\n== summary: figures by verdict (every indicator's average and the headline figures, all filter sets) ==\n")
print(table(tally$verdict))
bad <- sum(grepl("DIFFERENT|NO NOTE|NOT BY DEFINITION", tally$verdict))
cat(sprintf("figures with a fault: %d of %d\n", bad, nrow(tally)))

# The parity tests on this data (both modes)
run <- function(file) {
  if (!file.exists(file)) return(0)
  res <- as.data.frame(testthat::test_file(file, reporter = "summary", stop_on_failure = FALSE))
  cat(sprintf("%s: %d expectations passed, %d failed, %d errors, %d skipped\n", basename(file),
              sum(res$passed), sum(res$failed), sum(res$error), sum(res$skipped)))
  sum(res$failed) + sum(res$error) + sum(res$skipped)
}
failed <- run("tests/testthat/test-view_parity_live.R") + run("tests/testthat/test-mode_parity_live.R")
if (bad + failed > 0) quit(status = 1)

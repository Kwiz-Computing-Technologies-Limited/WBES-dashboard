#!/usr/bin/env Rscript
# scripts/view_figures_report.R
# =============================================================================
# The figures each view shows on the data the app really loads, in both data
# modes, and the desktop/phone parity check on that data:
#   - firm mode: data/processed/processed.parquet (private; on Modal only)
#   - aggregated mode (WBES_DATA_MODE=aggregated): data/public/, written by
#     scripts/build_public_cells.R
# Prints counts and averages over many firms only, never a firm.
#
# Usage (from project root, on Modal: modal run deploy/modal/wbes_build.py --step figures)
#   Rscript scripts/view_figures_report.R
# =============================================================================
options(box.path = getwd())
box::use(
  app/logic/data_artifacts[load_precomputed],
  app/logic/view_figures[DEFAULT_FILTERS, headline_figures, dataset_figures, domain_figures,
                         view_data, obstacle_shares, infrastructure_score, finance_score]
)

f <- function(...) utils::modifyList(DEFAULT_FILTERS, list(...))
SETS <- list(
  defaults = f(), region_AFR = f(region = "AFR"), income_Low = f(income = "Low"),
  year_2019 = f(year = "2019"), sector_Manufacturing = f(sector = "Manufacturing"),
  all_years = f(year = "all")
)

report <- function(mode) {
  if (mode == "aggregated") Sys.setenv(WBES_DATA_MODE = "aggregated") else Sys.unsetenv("WBES_DATA_MODE")
  d <- suppressMessages(load_precomputed("data"))
  cat(sprintf("\n== %s mode (firm_data_mode = %s, %s firm rows) ==\n", mode, d$firm_data_mode,
              format(if (is.null(d$processed)) 0 else nrow(d$processed), big.mark = ",")))
  ds <- dataset_figures(d)
  cat(sprintf("data set: %d economies, %d surveys, %s firms, %s-%s, %d indicators\n",
              ds$economies, ds$surveys, format(ds$firms, big.mark = ","), ds$first_year, ds$last_year,
              ds$indicators))
  cat(sprintf("%-21s %9s %9s %16s %10s\n", "filters", "economies", "firms", "survey years", "indicators"))
  for (k in names(SETS)) {
    h <- headline_figures(d, SETS[[k]])
    cat(sprintf("%-21s %9d %9s %16s %10d\n", k, h$economies, format(h$firms, big.mark = ","),
                paste0(h$years_text, " (", h$n_years, ")"), h$indicators))
  }
  cv <- view_data(d, SETS$defaults)
  dom <- domain_figures(cv)
  cat("defaults, domain figures:", paste(names(dom), unlist(dom), sep = " = ", collapse = "; "), "\n")
  ob <- obstacle_shares(cv)
  cat("defaults, obstacles:", paste(ob$obstacle, round(ob$pct, 1), sep = " = ", collapse = "; "), "\n")
  cat(sprintf("defaults, gauges: infrastructure %s, credit access %s\n", infrastructure_score(cv), finance_score(cv)))

  # The parity check on this data (tests/testthat/test-view_parity_live.R)
  res <- as.data.frame(testthat::test_file("tests/testthat/test-view_parity_live.R",
                                           reporter = "summary", stop_on_failure = FALSE))
  cat(sprintf("parity (%s mode): %d expectations passed, %d failed, %d errors, %d skipped\n",
              mode, sum(res$passed), sum(res$failed), sum(res$error), sum(res$skipped)))
  sum(res$failed) + sum(res$error) + sum(res$skipped)
}

bad <- report("firm") + report("aggregated")
if (bad > 0) quit(status = 1)

# tests/testthat/test-view_parity_live.R
# The desktop and phone views on the data the app really loads: the private
# firm table (where the suite runs next to it, on Modal) or, with
# WBES_DATA_MODE=aggregated, the public aggregated cells. Skipped where neither
# is present (a laptop has only the aggregate tables, which
# test-view_parity.R covers). Prints the headline figures each filter set shows.

options(box.path = here::here())

box::use(
  testthat[test_that, skip_if, expect_true],
  app/logic/data_artifacts[load_precomputed],
  app/logic/view_figures[headline_figures, view_data]
)

live_data <- function() {
  d <- suppressMessages(load_precomputed(here::here("data")))
  skip_if(is.null(d) || identical(d$firm_data_mode, "none"), "no firm rows or aggregated cells here")
  d
}

LIVE_SETS <- list(
  defaults = filters(),
  region = filters(region = "AFR"),
  income = filters(income = "Low"),
  year = filters(year = "2019"),
  sector = filters(sector = "Manufacturing"),
  all_years = filters(year = "all"),
  region_size = filters(region = "SAR", firm_size = "small(<20)")
)

test_that("both views show the same figures on the data the app loads", {
  data <- live_data()
  for (case in names(LIVE_SETS)) {
    f <- LIVE_SETS[[case]]
    h <- headline_figures(data, f)
    message(sprintf("[%s] %-11s economies %d | firms %s | survey years %s (%d) | indicators %d",
                    data$firm_data_mode, case, h$economies, format(h$firms, big.mark = ","),
                    h$years_text, h$n_years, h$indicators))
    in_view <- view_data(data, f)$country
    expect_true(length(in_view) > 0, info = paste(case, "has economies in view"))
    country <- if ("Kenya" %in% in_view) "Kenya" else in_view[1]
    expect_same_view(data, f, country, paste(data$firm_data_mode, case))
  }
})

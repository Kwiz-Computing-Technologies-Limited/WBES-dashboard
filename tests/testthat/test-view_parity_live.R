# tests/testthat/test-view_parity_live.R
# The desktop and phone views on the data the app really loads, in each data
# mode present: the private firm table and the public aggregated cells (on
# Modal, where the suite runs next to the firm table and the tests step builds
# the public set from it). Skipped where neither is present (a laptop has only
# the aggregate tables, which test-view_parity.R covers). Prints the headline
# figures each filter set shows.

options(box.path = here::here())

box::use(
  testthat[test_that, skip_if, expect_true],
  app/logic/view_figures[headline_figures, view_data]
)

test_that("both views show the same figures on the data the app loads, in each mode", {
  modes <- live_modes()
  skip_if(length(modes) == 0, "no firm rows or aggregated cells here")
  for (data in modes) {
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
  }
})

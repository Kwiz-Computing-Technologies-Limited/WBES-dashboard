# tests/testthat/test-mode_parity.R
# The firm data and the public (aggregated) data give every figure by the same
# definition, and where the public data cannot give the same number the app
# says why (helper-mode_parity.R). Made-up firms (helper-view_parity.R), with:
# - outage duration and days to an internet connection, which the World Bank
#   publishes as medians, skewed so that their mean is not their median;
# - an indicator only about 17 firms a survey answer (Manufacturing, Large),
#   under the 30-respondent minimum in each survey but over it in All Years;
# - an economy of 3 firms, too few for the public data to publish.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_true, expect_false, expect_gt, expect_equal, expect_match],
  app/logic/indicator_methods[MEDIAN_COLUMNS],
  app/logic/public_data[MIN_CELL],
  app/logic/country_data[firm_rows],
  app/logic/view_figures[view_data, domain_figures, mode_notes, medians_available, MEDIAN_NOTE]
)

made_up_modes <- function() {
  d <- synthetic_data()
  rows <- d$processed
  set.seed(4)
  rows$days_to_internet_connection <- round(stats::rexp(nrow(rows), 1 / 6))
  few <- rows$sector == "Manufacturing" & rows$firm_size == "Large"
  rows$loan_rejection_rate_pct <- ifelse(few, ifelse(stats::runif(nrow(rows)) < 0.3, 100, 0), NA)
  # (3 more rows also keep country_values()'s cache apart from synthetic_data()'s)
  tiny <- rows[rows$country == "Avalon" & rows$year == 2019, ][1:3, ]
  tiny$country <- "Zubrowka"
  tiny$country_code <- "ZUB"
  rows <- rbind(rows, tiny)
  d$countries <- c(d$countries, "Zubrowka")
  mode_pair(d, rows)
}

MODE_SETS <- c(FILTER_SETS, list(
  size = filters(firm_size = "Small"),
  region_size = filters(region = "EAP", firm_size = "Large"),
  years = filters(year = c("2015", "2023"))
))

test_that("each mode's figures follow their definition, for every filter set", {
  m <- made_up_modes()
  compared <- 0
  for (case in names(MODE_SETS)) {
    compared <- compared + expect_mode_definitions(m$firm, m$aggregated, MODE_SETS[[case]], case)
  }
  expect_gt(compared, 1000)
})

test_that("a median is never replaced by a mean: the firm data's median, or N/A with a note", {
  m <- made_up_modes()
  f <- filters()
  firm <- view_data(m$firm, f)
  agg <- view_data(m$aggregated, f)
  i <- match(firm$country, agg$country)
  # the made-up outage durations are skewed: their mean is well above their median
  rows <- m$firm$processed
  expect_gt(mean(rows$outage_duration_hrs), stats::median(rows$outage_duration_hrs) + 0.3)
  expect_equal(agg$outage_duration_hrs[i], firm$outage_duration_hrs)
  expect_equal(domain_figures(agg)$outage_duration, domain_figures(firm)$outage_duration)
  expect_true(medians_available(m$aggregated, f))
  # with a sector filter the view is worked out from the cells: no median there
  s <- filters(sector = "Manufacturing")
  expect_false(medians_available(m$aggregated, s))
  expect_true(medians_available(m$firm, s))
  for (col in intersect(MEDIAN_COLUMNS, names(m$aggregated$processed))) {
    expect_true(all(is.na(view_data(m$aggregated, s)[[col]])), info = col)
    expect_false(all(is.na(view_data(m$firm, s)[[col]])), info = col)
  }
  expect_true(MEDIAN_NOTE %in% mode_notes(m$aggregated, s))
})

test_that("the public tables keep the 30-respondent minimum", {
  m <- made_up_modes()
  for (mode in c("firm", "aggregated")) {
    d <- m[[mode]]
    # about 17 answers a survey: blank for each economy's latest survey ...
    expect_true(all(is.na(view_data(d, filters())$loan_rejection_rate_pct)), info = mode)
    expect_true(all(is.na(d$country_panel$loan_rejection_rate_pct)), info = mode)
    expect_true(all(is.na(d$country_sector$loan_rejection_rate_pct)), info = mode)
  }
  # ... and shown where two surveys pooled reach 30 (All Years)
  pooled <- view_data(m$firm, filters(year = "all"))
  expect_gt(sum(!is.na(pooled$loan_rejection_rate_pct)), 0)
})

test_that("the public data's notes say what it leaves out, in both views alike", {
  m <- made_up_modes()
  s <- filters(sector = "Manufacturing")
  notes <- mode_notes(m$aggregated, s)
  expect_match(notes[1], paste0("fewer than ", MIN_CELL))
  # firms whose sector the public data withholds: counted in the sector note
  rows <- firm_rows(m$aggregated, filters())
  withheld <- sum(rows$pooled >= 1)
  expect_gt(withheld, 0)
  expect_match(notes[2], paste0("^Public data: ", format(withheld, big.mark = ","), " of "))
  expect_match(notes[2], "too small to publish by sector")
  expect_equal(notes[3], MEDIAN_NOTE)
  expect_equal(mode_notes(m$firm, s), character(0))
  for (case in c("defaults", "sector", "all_years")) {
    v <- expect_same_view(m$aggregated, FILTER_SETS[[case]], "Borduria", paste("aggregated", case))
    expect_true(grepl("Public data:", v$desktop$scope, fixed = TRUE), info = case)
  }
})

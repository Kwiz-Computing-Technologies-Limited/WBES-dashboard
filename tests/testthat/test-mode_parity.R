# tests/testthat/test-mode_parity.R
# The firm data and the public (aggregated) data give every figure by the same
# definition, nothing suppressed in either, and where the public data cannot
# give a median the app says why (helper-mode_parity.R). Made-up firms
# (helper-view_parity.R), with:
# - outage duration and days to an internet connection, which the World Bank
#   publishes as medians, skewed so that their mean is not their median;
# - an indicator only about 17 firms a survey answer (Manufacturing, Large),
#   which the old 30-respondent minimum blanked;
# - an economy of 3 firms, which the old public data left out.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_true, expect_false, expect_gt, expect_equal, expect_match],
  app/logic/indicator_methods[MEDIAN_COLUMNS],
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

test_that("nothing is suppressed: few answers, a 3-firm economy and one-firm groups are shown", {
  m <- made_up_modes()
  for (mode in c("firm", "aggregated")) {
    d <- m[[mode]]
    # about 17 answers a survey: shown for each economy's latest survey and in the tables
    v <- view_data(d, filters())
    expect_gt(sum(!is.na(v$loan_rejection_rate_pct)), 0)
    expect_gt(sum(!is.na(d$country_panel$loan_rejection_rate_pct)), 0)
    expect_gt(sum(!is.na(d$country_sector$loan_rejection_rate_pct)), 0)
    # the 3-firm economy is in view, in the tables and in the counts
    expect_true("Zubrowka" %in% v$country, info = mode)
    expect_true("Zubrowka" %in% d$latest$country, info = mode)
    expect_equal(d$latest$sample_size[d$latest$country == "Zubrowka"], 3L, info = mode)
  }
  # the public data holds every firm, each group however small
  rows <- firm_rows(m$aggregated, filters(year = "all"))
  expect_equal(sum(rows$n_firms), nrow(m$firm$processed))
  expect_true(any(rows$n_firms == 1))
  expect_false("pooled" %in% names(rows))
  expect_equal(sum(view_data(m$aggregated, filters())$sample_size),
               sum(view_data(m$firm, filters())$sample_size))
})

test_that("the public data's only note is on medians, in both views alike", {
  m <- made_up_modes()
  s <- filters(sector = "Manufacturing")
  expect_equal(mode_notes(m$aggregated, s), MEDIAN_NOTE)
  expect_match(MEDIAN_NOTE, "group averages")
  expect_false(grepl("fewer than|left out|withh|too small", MEDIAN_NOTE))
  expect_equal(mode_notes(m$aggregated, filters()), character(0))
  expect_equal(mode_notes(m$firm, s), character(0))
  for (case in c("defaults", "sector", "all_years")) {
    v <- expect_same_view(m$aggregated, FILTER_SETS[[case]], "Borduria", paste("aggregated", case))
    expect_equal(grepl("Public data:", v$desktop$scope, fixed = TRUE), case != "defaults", info = case)
  }
})

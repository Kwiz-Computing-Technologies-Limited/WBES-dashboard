# tests/testthat/test-survey_charts.R
# Charts once showed numbers written into the code: a regional heatmap typed in
# as a matrix, infrastructure costs from fixed figures, power-source pies whose
# mixed and solar slices were set to 10 and 5, a "Bank Loan (est.)" bar at 0.7
# times credit lines and a "Sales Lost" box at 0.8% per outage. Every figure now
# comes from survey variables and follows the data in view.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_null, expect_s3_class],
  app/logic/survey_charts[infra_region_matrix, infra_region_heatmap, electricity_source_pie,
                          infra_problems_chart, finance_use_chart, INFRA_HEATMAP_MEASURES]
)

countries <- function() {
  data.frame(
    country = c("A", "B", "C"),
    region = c("AFR", "AFR", "SAR"),
    power_outages_per_month = c(4, 8, 12),
    avg_outage_duration_hrs = c(1, 3, 2),
    firms_with_generator_pct = c(40, 60, 70),
    water_insufficiency_pct = c(10, NA, 30),
    transport_obstacle = c(20, 30, 25),
    generator_share_pct = c(10, 20, 30),
    electricity_obstacle = c(30, 40, 50),
    internet_disruptions_pct = c(NA, NA, NA),
    firms_with_bank_account_pct = c(80, 90, 70),
    firms_with_credit_line_pct = c(20, 40, 30),
    supplier_credit_wc_pct = c(50, 60, 40)
  )
}

plot_values <- function(p) {
  trace <- plotly::plotly_build(p)$x$data[[1]]
  lapply(trace, function(v) {
    if (is.factor(v)) as.character(v) else if (is.atomic(v)) as.vector(unclass(v)) else v
  })
}

test_that("the regional heatmap averages the countries in view, region by region", {
  m <- infra_region_matrix(countries())
  expect_equal(rownames(m), c("AFR", "SAR"))
  expect_equal(colnames(m), names(INFRA_HEATMAP_MEASURES))
  expect_equal(m["AFR", "power_outages_per_month"], 6)
  expect_equal(m["AFR", "water_insufficiency_pct"], 10)    # B has no answer
  expect_equal(m["SAR", "firms_with_generator_pct"], 70)
  # it follows the data: other countries, other numbers
  d <- countries()
  d$power_outages_per_month <- d$power_outages_per_month * 2
  expect_equal(infra_region_matrix(d)["AFR", "power_outages_per_month"], 12)
  expect_null(infra_region_matrix(d[0, ]))
  expect_s3_class(infra_region_heatmap(countries()), "plotly")
})

test_that("the electricity pie splits the generator share (in10) from the rest", {
  v <- plot_values(electricity_source_pie(countries()))
  expect_equal(v$values, c(20, 80))
  expect_equal(v$labels, c("Own or shared generator", "Grid and other sources"))
  none <- electricity_source_pie(countries()[, c("country", "region")])
  expect_true(grepl("not collected", jsonlite::toJSON(none$x$layoutAttrs, auto_unbox = TRUE)))
})

test_that("infrastructure problems and finance bars are survey shares only", {
  v <- plot_values(infra_problems_chart(countries()))
  expect_equal(sort(v$x), c(20, 25, 40))
  expect_false("Had internet disruptions" %in% as.character(v$y))   # not asked: no bar
  expect_equal(length(v$x), 3)
  f <- plot_values(finance_use_chart(countries()))
  expect_equal(f$y, c(80, 30, 50))
  expect_equal(as.character(f$x), c("Checking or savings account", "Bank loan or line of credit",
                                    "Supplier credit for working capital"))
})

test_that("no page builds a chart from numbers written into the code", {
  views <- list.files(here::here("app/view"), pattern = "[.]R$", full.names = TRUE)
  src <- paste(unlist(lapply(views, readLines)), collapse = "\n")
  expect_false(grepl("c(8.5, 5.2, 45", src, fixed = TRUE))          # the typed-in heatmap
  expect_false(grepl("c(2.8, 4.2, 1.5, 1.2, 0.8)", src, fixed = TRUE))  # fixed cost figures
  expect_false(grepl("mixed <- 10", src, fixed = TRUE))
  expect_false(grepl("Solar/Renewable", src, fixed = TRUE))
  expect_false(grepl("* 0.7", src, fixed = TRUE))                    # "Bank Loan (est.)"
  expect_false(grepl("avg_outages * 0.8", src, fixed = TRUE))       # "Sales Lost"
  expect_false(grepl("Bank Loan (est.)", src, fixed = TRUE))
  expect_false(grepl("Security Risk Index", src, fixed = TRUE))       # 0.7 x crime + 3 x costs
  # variables the data does not hold are not charted
  for (col in c("no_need_for_loan", "loan_interest_high", "bribe_for_permit",
                "days_to_get_loan", "loan_application_pct", "overdraft_facility_pct")) {
    expect_false(grepl(col, src, fixed = TRUE), info = col)
  }
})

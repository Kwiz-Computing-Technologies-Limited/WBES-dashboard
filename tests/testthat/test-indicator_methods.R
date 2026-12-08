# tests/testthat/test-indicator_methods.R
# The rules that follow the World Bank's own method (Indicator Descriptions,
# 26 Oct 2026) and Jean's 30-respondent rule for the public site (8 Dec 2026):
# - medians where the World Bank publishes medians, computed as Stata does;
# - at least 30 respondents behind every figure;
# - the water questions of older surveys (manufacturers only) never merged with
#   the newer all-firm ones;
# - follow-up questions weighted with their follow-up weights;
# - the gaps once marked "not in this data" filled from the same database.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal, expect_match],
  app/logic/indicator_methods[INDICATOR_METHODS, MEDIAN_COLUMNS, MIN_RESPONDENTS, min_respondents,
                              indicator_statistic, method_note],
  app/logic/firm_aggregates[group_means, weighted_median],
  app/logic/wbes_data[add_followup_weights, FOLLOWUP_WEIGHT]
)

test_that("the medians are the four the World Bank publishes as medians", {
  expect_setequal(MEDIAN_COLUMNS, c("outage_duration_hrs", "outage_losses_pct",
                                    "days_to_water_connection", "days_to_internet_connection"))
  expect_equal(indicator_statistic(c("outage_duration_hrs", "power_outages_per_month", "unknown")),
               c("median", "mean", "mean"))
  expect_match(method_note("outage_losses_pct"), "median")
  expect_match(method_note("water_insufficiency_mfg_pct"), "manufacturing")
  expect_match(method_note("days_to_loan_decision"), "2023")
  expect_equal(method_note("firms_with_bank_account_pct"), "")
})

test_that("the weighted median follows Stata's rule for analytic weights", {
  expect_equal(weighted_median(c(1, 2, 3), c(1, 1, 1)), 2)
  expect_equal(weighted_median(c(1, 2, 3, 4), c(1, 1, 1, 1)), 2.5)   # half the weight exactly: average
  expect_equal(weighted_median(c(9, 1, 5), c(1, 3, 1)), 1)           # sorted first, then weighted
  expect_equal(weighted_median(c(1, 2, NA), c(1, 5, 9)), 2)          # non-answers ignored
  expect_true(is.na(weighted_median(c(NA, NA), c(1, 1))))
})

firms <- function(n_a = 40, n_b = 29) {
  set.seed(42)
  n <- n_a + n_b
  data.frame(
    country = c(rep("A", n_a), rep("B", n_b)),
    sample_weight = runif(n, 1, 3),
    outage_duration_hrs = c(rep(0, n_a - 10), rep(5, 10), rep(1, n_b)),
    power_outages_per_month = c(rep(2, n_a), rep(4, n_b)),
    stringsAsFactors = FALSE
  )
}

test_that("a median column gets the weighted median, the rest the weighted mean", {
  withr::local_options(wbes.min_respondents = 1L)
  d <- firms()
  g <- group_means(d, "country")
  a <- d[d$country == "A", ]
  expect_equal(g$outage_duration_hrs[g$country == "A"],
               weighted_median(a$outage_duration_hrs, a$sample_weight))
  expect_equal(g$outage_duration_hrs[g$country == "A"], 0)   # most firms had no outage
  expect_equal(g$power_outages_per_month[g$country == "A"], 2)
  # plain (unweighted) group means, as for regional averages of countries, stay means
  u <- group_means(d, "country", weighted = FALSE)
  expect_equal(u$outage_duration_hrs[u$country == "A"], mean(a$outage_duration_hrs))
})

test_that("cells of the public stand-in hold means, so medians from them are blank", {
  withr::local_options(wbes.min_respondents = 1L)
  d <- firms()
  d$cell_id <- seq_len(nrow(d))
  g <- group_means(d, "country")
  expect_true(all(is.na(g$outage_duration_hrs)))
  expect_false(any(is.na(g$power_outages_per_month)))
})

test_that("a figure needs at least 30 respondents", {
  withr::local_options(wbes.min_respondents = NULL)
  withr::local_envvar(WBES_MIN_RESPONDENTS = NA)
  expect_equal(MIN_RESPONDENTS, 30L)
  expect_equal(min_respondents(), 30L)
  g <- group_means(firms(n_a = 30, n_b = 29), "country")
  expect_false(is.na(g$power_outages_per_month[g$country == "A"]))   # 30 answered
  expect_true(is.na(g$power_outages_per_month[g$country == "B"]))    # 29 answered
  # counted per question: 30 firms, but only 29 answered this one
  d <- firms(n_a = 30, n_b = 0)
  d$power_outages_per_month[1] <- NA
  expect_true(is.na(group_means(d, "country")$power_outages_per_month))
  # countries averaged into a region are not firms; one country is enough
  expect_false(is.na(group_means(data.frame(region = "R", x = 3), "region", "x",
                                 weighted = FALSE, min_n = 1)$x))
})

test_that("the water questions of older and newer surveys stay apart", {
  src <- paste(readLines(here::here("app/logic/wbes_data.R")), collapse = "\n")
  expect_false(grepl('get0\\("in17"[^\n]*get0\\("in18"', src))
  expect_false(grepl('get0\\("in6"[^\n]*get0\\("in19"', src))
  expect_false(grepl('get0\\("in7"[^\n]*get0\\("in20"', src))
  expect_false(grepl("water_obstacle", src, fixed = TRUE))
  m <- INDICATOR_METHODS
  expect_equal(m$source[m$column == "water_insufficiency_pct"], "in18")
  expect_equal(m$source[m$column == "water_insufficiency_mfg_pct"], "in17")
  expect_equal(m$population[m$column == "water_insufficiency_mfg_pct"], "manufacturing")
})

test_that("every indicator in the method table is built by the ETL", {
  src <- paste(readLines(here::here("app/logic/wbes_data.R")), collapse = "\n")
  for (col in setdiff(INDICATOR_METHODS$column, "export_share_pct")) {
    expect_true(grepl(paste0(col, " = coalesce_num(get0(\""), src, fixed = TRUE), info = col)
  }
  # the gaps the dashboard once marked "not in this data"
  for (v in c("in4", "in4_c", "fin20", "fin26", "fin27", "graft2", "corr1", "corr4", "corr6", "corr10")) {
    expect_true(v %in% INDICATOR_METHODS$source || grepl(paste0('get0("', v, '"'), src, fixed = TRUE),
                info = v)
  }
})

test_that("follow-up questions are weighted with their follow-up weight", {
  withr::local_options(wbes.min_respondents = 1L)
  d <- data.frame(
    country = "Bangladesh", country_code = c("BGD", "BGD", "BGD", "KEN"), year = c(2022, 2022, 2022, 2025),
    sample_weight = c(1, 1, 1, 1),
    wt_5a_followups = c(3, 1, NA, 5),          # firm 3 was not in the follow-up
    days_to_loan_decision = c(10, 40, NA, 7),
    stringsAsFactors = FALSE
  )
  w <- add_followup_weights(d)
  expect_equal(w$days_to_loan_decision__w, c(3, 1, 1, 1))   # KEN is not a follow-up survey
  g <- group_means(w[1:3, ], "country", "days_to_loan_decision")
  expect_equal(g$days_to_loan_decision, (10 * 3 + 40 * 1) / 4)
  expect_true(all(names(FOLLOWUP_WEIGHT) %in% INDICATOR_METHODS$column))
})

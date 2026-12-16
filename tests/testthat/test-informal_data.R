# tests/testthat/test-informal_data.R
# The informal-sector tables (Phase 2, defaults Jean approved on 8 Dec 2026):
# survey-weighted estimates with design-based standard errors, every one
# published however few businesses answered (Jean, 15 Dec 2026; a small
# effective sample is marked low precision), for cities and for a survey's
# cities together, never for countries, and kept apart from the formal tables.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal, skip_if_not],
  app/logic/informal_data[design_estimate, informal_status, informal_frame, informal_design,
                          informal_estimates, INFORMAL_INDICATORS, ALL_CITIES, size_band,
                          survey_label, survey_year],
  app/logic/informal_places[INFORMAL_CITY_COORDS, city_label]
)

test_that("with one stratum and each business its own cluster, the error is the textbook one", {
  y <- c(0, 100, 100, 0, 100, 0, 0, 100, 100, 100)
  r <- design_estimate(y, rep(1, 10), rep("h", 10), as.character(1:10))
  expect_equal(r$est, 60)
  expect_equal(r$se, stats::sd(y) / sqrt(10))
  expect_equal(r$n, 10L)
  expect_equal(r$n_eff, 10)
})

test_that("clusters count, not businesses: identical answers within a block add no information", {
  y <- c(100, 100, 100, 0, 0, 0)
  psu <- c("a", "a", "a", "b", "b", "b")
  r_clustered <- design_estimate(y, rep(1, 6), rep("h", 6), psu)
  r_iid <- design_estimate(y, rep(1, 6), rep("h", 6), as.character(1:6))
  expect_true(r_clustered$se > r_iid$se)
  expect_equal(r_clustered$est, 50)
})

test_that("weights and non-answers are handled", {
  r <- design_estimate(c(100, 0, NA), c(3, 1, 5), rep("h", 3), c("a", "b", "c"))
  expect_equal(r$est, 75)
  expect_equal(r$n, 2L)
  expect_equal(r$n_eff, 16 / 10)
})

test_that("every figure is published, however few answered; under 50 it is flagged", {
  expect_equal(informal_status(c(1, 29, 30, 100, 100, 100), c(1, 29, 30, 29, 49, 50)),
               c("low precision", "low precision", "low precision", "low precision",
                 "low precision", "ok"))
})

raw <- function(n = 40) {
  set.seed(7)
  data.frame(
    country = rep(c("Testland2024", "Testland2024"), each = n / 2),
    cityx = rep(c("Alpha", "Beta"), each = n / 2),
    country_abr = "TST",
    strata = rep(1:2, n / 2), id_square = rep(1:10, length.out = n), id_cluster = rep(1:5, length.out = n),
    wweak = runif(n, 1, 4), wmedian = NA,
    b2a = rep(c(1, 2, -9, 1), length.out = n),
    c31 = rep(c(1, 2), length.out = n), c31a = rep(c(1, 1, 2, NA), length.out = n),
    k17 = rep(c(1, 2, 2, 2), length.out = n), k18 = rep(c(NA, 1, 3, 5), length.out = n),
    sc2 = rep(c(1, 2, 3, 7), length.out = n), a41a = rep(1:3, length.out = n),
    stringsAsFactors = FALSE
  )
}

test_that("answers are recoded: 1 yes, 2 no, negative codes and skipped questions missing", {
  f <- informal_frame(raw())
  expect_setequal(names(f), INFORMAL_INDICATORS$indicator)
  expect_equal(f$female_owner[1:4], c(100, 0, NA, 100))
  # grid connection is asked of businesses that need electricity
  expect_true(all(is.na(f$grid_connected[raw()$c31 == 2])))
  # did not apply: no need, among all who answered k17 (applicants count 0), as fin20
  expect_equal(f$no_loan_needed[1:4], c(0, 100, 0, 0))
  expect_equal(f$loan_terms_deterred[1:4], c(0, 0, 100, 0))
  expect_equal(f$why_not_registered[1:4], c(NA, 0, 0, 100))
  expect_equal(as.character(size_band(c(1, 2, 4, 9))),
               c("1 person", "2 people", "3 to 4 people", "5 or more people"))
})

test_that("estimates come for each city and for all surveyed cities, small groups included", {
  r <- raw(80)
  e <- informal_estimates(informal_frame(r), informal_design(r),
                          list(size_band = as.character(size_band(informal_frame(r)$workers))))
  expect_setequal(unique(e$city), c("Alpha", "Beta", ALL_CITIES))
  # nothing suppressed: every figure with an answer has its estimate
  expect_false(any(e$status == "suppressed"))
  expect_true(all(!is.na(e$est[e$n > 0])))
  expect_true(any(e$n < 30))   # each size band within a city has 10 businesses, and is shown
  expect_equal(survey_label("Testland2024"), "Testland 2024")
  expect_equal(survey_year("Lao PDR2019"), 2019L)
})

# --- the committed tables ----------------------------------------------------

path <- function(f) here::here("data/processed", paste0(f, ".parquet"))

test_that("the committed informal tables are aggregates only, and suppress nothing", {
  skip_if_not(file.exists(path("informal_estimates")), "informal tables not built")
  e <- arrow::read_parquet(path("informal_estimates"))
  s <- arrow::read_parquet(path("informal_surveys"))
  cty <- arrow::read_parquet(path("informal_cities"))
  for (tbl in list(e, s, cty)) {
    expect_false(any(c("idstd", "id_square", "id_cluster", "wweak", "wmedian", "a12", "a2") %in% names(tbl)))
  }
  # every figure with an answer is published, however few answered
  expect_true(all(!is.na(e$est[e$n > 0])))
  expect_true(all(e$status %in% c("ok", "low precision")))
  expect_true(all(e$indicator %in% INFORMAL_INDICATORS$indicator))
  expect_true(all(s$survey %in% e$survey[e$city == ALL_CITIES]))
  expect_false(any(is.na(cty$lat)))
  expect_equal(sum(cty$interviews), sum(s$interviews))
  expect_true(all(s$weight %in% c("wweak", "wmedian")))
  # the two early surveys carry only the median weight
  expect_equal(sort(s$survey[s$weight == "wmedian"]), c("Mozambique2018", "Zimbabwe2017"))
  # figures are for cities or a survey's cities, never a country
  expect_false(any(grepl("national|country", e$city, ignore.case = TRUE)))
})

test_that("every surveyed city has a map position and a readable name", {
  skip_if_not(file.exists(path("informal_cities")), "informal tables not built")
  cty <- arrow::read_parquet(path("informal_cities"))
  expect_true(all(cty$city %in% INFORMAL_CITY_COORDS$city))
  expect_equal(city_label("Dhaka MA"), "Dhaka (metropolitan area)")
})

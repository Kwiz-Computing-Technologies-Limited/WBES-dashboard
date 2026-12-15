# tests/testthat/test-formal_informal.R
# Formal and informal side by side, under the rules of the review
# (docs/informal-sector-review.md, section 2.7): matched questions only; the
# same city where the formal survey allows it, else national and marked so;
# surveys at most two years apart; never combined into one figure.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal, skip_if_not],
  app/logic/formal_informal[MATCHED_QUESTIONS, MAX_YEARS_APART, CITY_TO_FORMAL_REGION,
                            formal_matched_values, build_pairs],
  app/logic/informal_data[INFORMAL_INDICATORS, design_estimate, informal_status, ALL_CITIES]
)

test_that("only matched questions are compared, each with a note on its wording", {
  expect_true(all(MATCHED_QUESTIONS$informal %in% INFORMAL_INDICATORS$indicator))
  expect_true(all(MATCHED_QUESTIONS$match %in% c("comparable", "close")))
  expect_true(all(nchar(MATCHED_QUESTIONS$note) > 20))
  expect_equal(MAX_YEARS_APART, 2L)
  expect_true(all(CITY_TO_FORMAL_REGION$city %in% c(
    "Kabul", "Dhaka MA", "Chittagong MA", "Cox's Bazar", "Phnom Penh", "Bangui", "Berberati", "Kinshasa",
    "Baghdad", "Basrah", "Najaf", "Sulaymaniyah", "Jakarta DKI (Java)", "Vientiane", "Maputo", "Nampula",
    "Lima", "Trujillo", "Dar es Salaam", "Kitwe", "Lusaka", "Ndola", "Harare")))
})

test_that("sales on credit compares with firms that sold anything on credit", {
  f <- formal_matched_values(data.frame(fin18 = c(0, 15, NA), fin15 = c(100, 0, 100)))
  expect_equal(f$fin18_any, c(0, 100, NA))
})

formal_firms <- function(n, year, region = "Lima") {
  data.frame(wbcode = "PER", year = year, wt = 1, strata = rep(1:2, length.out = n), a2x = region,
             size = rep(c(1, 2), length.out = n), idstd = seq_len(n),
             fin15 = rep(c(100, 0, 100, 100), length.out = n), gend1 = 0, fin20 = 0, fin26 = 0,
             fin22 = 0, perf4 = 0, fin18 = 0, stringsAsFactors = FALSE)
}
inf <- function(survey = "Peru2022") {
  data.frame(survey = survey, city = c(ALL_CITIES, "Lima"), group_type = "all", group = "All businesses",
             indicator = "bank_account", est = c(15, 16), se = 1, ci_lo = c(13, 14), ci_hi = c(17, 18),
             n = 500L, n_eff = 200, status = "ok", stringsAsFactors = FALSE)
}

test_that("national and same-city comparisons, with the formal survey closest in time", {
  f <- formal_matched_values(rbind(formal_firms(60, 2023), formal_firms(60, 2010)))
  s <- data.frame(survey = "Peru2022", iso3 = "PER", year = 2022L)
  p <- build_pairs(inf(), s, f, design_estimate, informal_status)
  p <- p[p$question == "bank_account", ]
  expect_setequal(p$scope, c("national", "same city"))
  expect_equal(unique(p$formal_year), 2023L)
  expect_true(all(p$shown))
  expect_equal(p$formal_est[p$scope == "national"], 75)
  expect_true(is.na(p$formal_small_est[p$scope == "same city"]))   # small firms only nationally
})

test_that("surveys more than two years apart are not shown; thin formal figures are", {
  far <- formal_matched_values(formal_firms(60, 2026))
  s <- data.frame(survey = "Peru2022", iso3 = "PER", year = 2022L)
  p <- build_pairs(inf(), s, far, design_estimate, informal_status)
  expect_false(any(p$shown))
  # no minimum count: a formal figure from 20 firms is shown (Jean, 15 Dec 2026)
  thin <- formal_matched_values(formal_firms(20, 2023))
  p2 <- build_pairs(inf(), s, thin, design_estimate, informal_status)
  national <- p2$scope == "national" & p2$question == "bank_account"
  expect_equal(p2$formal_est[national], 75)
  expect_true(all(p2$shown[national]))
})

test_that("the committed comparison table keeps the two populations apart", {
  path <- here::here("data/processed/informal_pairs.parquet")
  skip_if_not(file.exists(path), "comparison table not built")
  p <- arrow::read_parquet(path)
  expect_true(all(p$question %in% MATCHED_QUESTIONS$informal))
  expect_true(all(abs(p$years_apart[p$shown]) <= MAX_YEARS_APART))
  # nothing withheld for a small count: a shown pair rests on at least one answer each
  expect_true(all(p$formal_n[p$shown] >= 1))
  expect_true(all(p$informal_n[p$shown] >= 1))
  # no column adds, averages or ranks the two together
  expect_false(any(grepl("total|combined|pooled|average|rank", names(p))))
  expect_true(all(p$scope %in% c("national", "same city")))
})

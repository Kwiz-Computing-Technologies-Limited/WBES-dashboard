# tests/testthat/test-macro_panel.R
# The Cross-Country "Macro Context" tests need several observations per
# country: macro_panel_data() gives each country its annual World Bank values.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_null, expect_equal, expect_true, expect_setequal],
  app/logic/macro_panel[macro_panel_data, macro_test_label, MACRO_COLUMNS]
)

country_frame <- function(years, gdp, growth = NA_real_) {
  data.frame(iso3c = "XXX", date = as.character(years), NY.GDP.PCAP.CD = gdp,
             NY.GDP.PCAP.KD.ZG = growth, stringsAsFactors = FALSE)
}
cache <- list(by_country = list(
  Kenya = country_frame(2006:2025, c(seq(700, 2200, length.out = 19), NA), 1:20),
  Uganda = country_frame(2010:2024, seq(500, 1000, length.out = 15))
))

test_that("one row per country and year over the latest ten years with data", {
  d <- macro_panel_data(c("Kenya", "Uganda"), cache)
  expect_setequal(unique(d$country), c("Kenya", "Uganda"))
  expect_equal(range(d$year), c(2016L, 2025L))
  expect_equal(sum(d$country == "Kenya"), 10)
  expect_equal(sum(d$country == "Uganda"), 9)   # its series ends in 2024
  expect_true(all(c("country", "year", names(MACRO_COLUMNS)) %in% names(d)))
})

test_that("indicators the cache lacks are NA columns, so the panels skip them", {
  d <- macro_panel_data("Kenya", cache)
  expect_true(all(is.na(d$control_corruption)))
  expect_true(all(is.na(d$inflation)))
})

test_that("a chosen survey year ends the window", {
  d <- macro_panel_data(c("Kenya", "Uganda"), cache, end_year = 2015)
  expect_equal(range(d$year), c(2006L, 2015L))
  expect_equal(sum(d$country == "Uganda"), 6)    # 2010 to 2015
})

test_that("unknown countries and a missing cache give NULL, not an error", {
  expect_null(macro_panel_data("Atlantis", cache))
  expect_null(macro_panel_data(character(0), cache))
  expect_null(macro_panel_data("Kenya", NULL))
})

test_that("the test label names the years it covers", {
  d <- macro_panel_data(c("Kenya", "Uganda"), cache)
  expect_equal(macro_test_label(d, "GDP per Capita"),
               "GDP per Capita (annual values 2016 to 2025)")
})

test_that("the shipped cache supports the test for real countries", {
  path <- here::here("data/processed/wb_macro.rds")
  testthat::skip_if_not(file.exists(path), "wb_macro.rds not present")
  d <- macro_panel_data(c("Kenya", "Uganda", "Tanzania"), readRDS(path))
  expect_true(all(table(d$country[!is.na(d$gdp_growth)]) >= 5))
})

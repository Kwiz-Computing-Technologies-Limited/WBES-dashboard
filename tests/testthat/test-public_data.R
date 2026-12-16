# tests/testthat/test-public_data.R
# The public data set: every firm in a cell and every answer kept, however few
# firms a cell holds (Jean, 15 Dec 2026: nothing suppressed), and every table
# rebuilt from the cells gives the firm-level figure.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal],
  app/logic/public_data[collapse_cells, aggregate_cells, public_table, build_public_set, CELL_KEYS],
  app/logic/firm_aggregates[group_means],
  app/logic/shared_filters[parse_country_list]
)

# Kenya 2018: a Retail cell (6 firms), a Food cell (5 firms) and a Garments
# cell holding one firm; exports answered by 2, 5 and 1 firms.
cells <- function() {
  data.frame(
    country = "Kenya", country_code = "KEN", year = 2018,
    sector = c("Retail", "Food", "Garments"),
    n_firms = c(6L, 5L, 1L),
    credit = c(50, 20, 100), credit__n = c(6L, 5L, 1L),
    exports = c(10, 30, 0), exports__n = c(2L, 5L, 1L),
    stringsAsFactors = FALSE
  )
}

test_that("nothing is suppressed: a one-firm cell and a two-respondent answer count", {
  agg <- aggregate_cells(cells(), c("country", "year"))
  expect_equal(agg$sample_size, 12L)
  expect_equal(agg$credit, (50 * 6 + 20 * 5 + 100 * 1) / 12)
  expect_equal(agg$exports, (10 * 2 + 30 * 5 + 0 * 1) / 8)
  # by sector, the one-firm Garments cell is a row of its own, with its answers
  by_sector <- aggregate_cells(cells(), c("country", "sector"))
  expect_setequal(by_sector$sector, c("Retail", "Food", "Garments"))
  expect_equal(by_sector$credit[by_sector$sector == "Garments"], 100)
  expect_equal(by_sector$exports[by_sector$sector == "Retail"], 10)   # 2 respondents, shown
})

test_that("cells with survey weight sums give survey-weighted aggregates", {
  w <- cells()
  w$credit__w <- c(60, 10, 30)          # sums of the respondents' survey weights
  w$exports__w <- c(5, 20, 40)
  agg <- aggregate_cells(w, c("country", "year"))
  expect_equal(agg$credit, (50 * 60 + 20 * 10 + 100 * 30) / 100)
  expect_equal(agg$exports, (10 * 5 + 30 * 20 + 0 * 40) / 65)
})

test_that("an aggregate is blank only when no firm over its cells answered", {
  none <- cells()
  none$exports__n <- 0L
  none$exports <- NA_real_
  agg <- aggregate_cells(none, c("country", "year"))
  expect_true(is.na(agg$exports))
  expect_false(is.na(agg$credit))
})

test_that("a missing key is left out of that breakdown, as in the app's filters", {
  c3 <- cells()
  c3$sector[3] <- NA
  agg <- aggregate_cells(c3, c("country", "sector"))
  expect_equal(sort(agg$sector), c("Food", "Retail"))
})

test_that("every firm goes into a cell, and the cells give the firm-level figures", {
  set.seed(3)
  firms <- data.frame(
    country = rep(c("Kenya", "Togo"), c(9, 3)), country_code = rep(c("KEN", "TGO"), c(9, 3)),
    year = 2020, region = "AFR", income = "LMC",
    sector = c(rep(c("Retail", "Food", "Garments"), 3), "Retail", "Food", NA),
    firm_size = rep(c("Small", "Large"), 6), female_ownership = rep(c(TRUE, FALSE, NA), 4),
    sample_weight = runif(12, 1, 5),
    credit = c(100, 0, 100, NA, 0, 100, 100, 100, 0, 0, NA, 100),
    stringsAsFactors = FALSE
  )
  cells <- collapse_cells(firms, "credit")
  expect_equal(sum(cells$n_firms), nrow(firms))           # none dropped
  expect_true(any(cells$n_firms == 1))                     # one-firm cells kept
  expect_false("pooled" %in% names(cells))                  # nothing pooled
  expect_equal(sum(cells$credit__n), sum(!is.na(firms$credit)))   # no answer blanked
  for (by in list("country", c("country", "sector"), c("country", "firm_size"))) {
    agg <- aggregate_cells(cells, by)
    ref <- group_means(firms, by, "credit")
    m <- merge(agg, ref, by = by)
    expect_equal(nrow(m), nrow(ref))
    expect_equal(m$credit.x, m$credit.y)
    expect_equal(m$sample_size.x, m$sample_size.y)
  }
})

test_that("a public table keeps every row of the firm-level table", {
  # The table as built from all firms, with the one-firm Garments row
  template <- data.frame(
    country = "Kenya", country_code = "KEN",
    sector = c("Retail", "Food", "Garments"),
    region = "AFR",
    sample_size = c(6L, 5L, 1L),
    credit = c(50, 20, 100), exports = c(10, 30, 0),
    stringsAsFactors = FALSE
  )
  pub <- public_table(template, cells(), c("country", "country_code", "sector"))
  expect_setequal(pub$sector, c("Retail", "Food", "Garments"))
  m <- merge(pub, template, by = c("country", "country_code", "sector"))
  expect_equal(m$sample_size.x, m$sample_size.y)
  expect_equal(m$credit.x, m$credit.y)
  expect_equal(m$exports.x, m$exports.y)
  # Descriptive columns and the column order are kept.
  expect_equal(names(pub), names(template))
  expect_equal(unique(pub$region), "AFR")
})

countries <- c("Kenya", "Uganda", "Korea, Rep.", "Congo, Dem. Rep.", "Congo, Rep.")

test_that("country lists parse with pipes, commas, spaces and commas in names", {
  expect_equal(parse_country_list("Kenya,Uganda", countries), c("Kenya", "Uganda"))
  expect_equal(parse_country_list("Kenya, Uganda", countries), c("Kenya", "Uganda"))
  expect_equal(parse_country_list("Kenya|Korea, Rep.", countries), c("Kenya", "Korea, Rep."))
  expect_equal(parse_country_list("Congo, Dem. Rep.,Kenya", countries),
               c("Congo, Dem. Rep.", "Kenya"))
  expect_equal(parse_country_list("Congo, Rep.,Congo, Dem. Rep.", countries),
               c("Congo, Rep.", "Congo, Dem. Rep."))
  expect_equal(parse_country_list("Atlantis,Kenya,Kenya", countries), "Kenya")
  expect_equal(parse_country_list(NULL, countries), character(0))
  expect_equal(parse_country_list("", countries), character(0))
})

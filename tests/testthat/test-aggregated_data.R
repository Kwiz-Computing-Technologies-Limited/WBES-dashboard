# tests/testthat/test-aggregated_data.R
# The public aggregated mode (WBES_DATA_MODE=aggregated): the cells are the
# app's stand-in for the firm table, one row each, marked by `cell_id`, and
# group means over them equal the firm-level ones. Synthetic cells only, so it
# runs without data.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_null],
  app/logic/data_artifacts[aggregated_rows, is_aggregated, finish_etl_data],
  app/logic/firm_aggregates[group_means, indicator_columns]
)

# Four cells for Kenya, as build_public_cells.R writes them: one firm's cell
# included, and firms with no sector or size recorded in cells of their own.
sample_cells <- function() {
  data.frame(
    country = "Kenya", year = 2018,
    sector = c("Retail", "Food", NA, NA),
    firm_size = c("Small", "Small", "Medium", NA),
    female_ownership = c(TRUE, FALSE, FALSE, NA),
    n_firms = c(6L, 10L, 5L, 1L),
    credit = c(40, 70, 20, 90),
    credit__n = c(5L, 10L, 4L, 1L),
    credit__w = c(10, 30, 8, 2),
    outage_duration_hrs = c(1, 2, 3, 4),
    stringsAsFactors = FALSE
  )
}

test_that("the stand-in is one row per cell, marked, with medians blank", {
  rows <- aggregated_rows(sample_cells())
  expect_equal(nrow(rows), 4L)
  expect_equal(rows$cell_id, 1:4)
  expect_true(all(is.na(rows$outage_duration_hrs)))   # a median: not from means
  # counts and weight sums are not indicators
  expect_equal(sort(indicator_columns(rows)), c("credit", "outage_duration_hrs"))
})

test_that("group means over cells equal the firm-level weighted means and counts", {
  rows <- aggregated_rows(sample_cells())
  g <- group_means(rows, "country")
  expect_equal(g$credit, (40 * 10 + 70 * 30 + 20 * 8 + 90 * 2) / 50)
  expect_equal(g$sample_size, 22L)                    # the firms, not the cells
  # plain (unweighted) means count each answering firm once
  u <- group_means(rows, "country", "credit", weighted = FALSE)
  expect_equal(u$credit, (40 * 5 + 70 * 10 + 20 * 4 + 90 * 1) / 20)
  # a breakdown leaves out the cells whose key is missing, as firm filters do
  by_sector <- group_means(rows, "sector")
  expect_equal(by_sector$sample_size[by_sector$sector == "Food"], 10L)
  expect_true(all(is.na(group_means(rows, "country")$outage_duration_hrs)))
})

test_that("only an explicit aggregated mode counts as aggregated", {
  expect_true(is_aggregated(list(firm_data_mode = "aggregated")))
  expect_false(is_aggregated(list(firm_data_mode = "firm")))
  # The full-ETL fallback historically had no mode at all.
  expect_false(is_aggregated(list(processed = data.frame(x = 1))))
})

test_that("the full-ETL fallback is marked as firm-level data", {
  etl <- finish_etl_data(list(processed = data.frame(x = 1:3), raw = 1, wb_macro = 2))
  expect_equal(etl$firm_data_mode, "firm")
  expect_null(etl$raw)
  expect_null(etl$wb_macro)
  expect_equal(finish_etl_data(list(processed = NULL))$firm_data_mode, "none")
})

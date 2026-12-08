# tests/testthat/test-public_weighted.R
# The public aggregated mode (WBES_DATA_MODE=aggregated) shows the same
# survey-weighted, latest-survey figures as the firm-level mode: its cells carry
# weighted means and weight sums, the expanded stand-in rows carry a weight per
# indicator, and the published tables are built like the firm-level ones. Where
# disclosure control publishes every answering firm, a country's figure for a
# survey year is the firm-level figure to rounding; elsewhere it leaves out only
# the withheld answers.

options(box.path = here::here())

# Made-up countries with a handful of firms: the 30-respondent minimum
# (app/logic/indicator_methods.R) is lowered to 1 for this file.
withr::local_options(wbes.min_respondents = 1L)

box::use(
  testthat[test_that, expect_equal, expect_true, expect_lt, expect_gt, skip_if_not],
  app/logic/public_data[pool_firms, collapse_cells, suppress_small_items, aggregate_cells,
                        build_public_tables],
  app/logic/firm_aggregates[build_country_tables, group_means, latest_survey_rows],
  app/logic/data_artifacts[expand_cells, fix_legacy_columns]
)

# Two countries; A surveyed in 2015 and 2020, B in 2019. Unequal weights, so a
# plain mean would differ from the weighted one.
firms <- function() {
  set.seed(7)
  n <- 60
  data.frame(
    country = rep(c("A", "A", "B"), each = 20),
    country_code = rep(c("AAA", "AAA", "BBB"), each = 20),
    year = rep(c(2015, 2020, 2019), each = 20),
    region = rep(c("AFR", "AFR", "SAR"), each = 20),
    income = "Low",
    sector = rep(c("Food", "Retail"), length.out = n),
    firm_size = rep(c("small(<20)", "small(<20)", "large(100 and over)", "large(100 and over)"),
                    length.out = n),
    female_ownership = rep(c(TRUE, FALSE, FALSE), length.out = n),
    sample_weight = round(runif(n, 1, 50), 2),
    outages = c(round(runif(n - 4, 0, 20), 1), NA, NA, NA, NA),
    credit = sample(c(0, 100), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}

build_cells <- function(f, min_cell) {
  suppress_small_items(collapse_cells(pool_firms(f, min_cell)$kept, c("outages", "credit")),
                       min_cell)
}

test_that("cells hold weighted means, respondent counts and weight sums", {
  f <- firms()
  cells <- build_cells(f, 1)
  a20 <- f[f$country == "A" & f$year == 2020 & f$sector == "Food" &
             f$firm_size == "small(<20)" & f$female_ownership, ]
  cell <- cells[cells$country == "A" & cells$year == 2020 & cells$sector == "Food" &
                  cells$firm_size == "small(<20)" & cells$female_ownership, ]
  ok <- !is.na(a20$outages)
  expect_equal(cell$outages, sum(a20$outages[ok] * a20$sample_weight[ok]) /
                 sum(a20$sample_weight[ok]))
  expect_equal(cell$outages__n, sum(ok))
  expect_equal(cell$outages__w, sum(a20$sample_weight[ok]))
})

test_that("with every firm published, the aggregated mode reproduces the firm-level tables", {
  f <- firms()
  cells <- build_cells(f, 1)
  expected <- build_country_tables(f, c("outages", "credit"))
  public <- build_public_tables(cells, expected)
  for (tbl in c("latest", "country_panel", "country_size", "country_sector")) {
    keys <- intersect(c("country", "year", "firm_size", "sector"), names(expected[[tbl]]))
    if (tbl != "country_panel") keys <- setdiff(keys, "year")
    m <- merge(expected[[tbl]], public[[tbl]], by = keys)
    expect_equal(nrow(m), nrow(expected[[tbl]]), info = tbl)
    expect_lt(max(abs(m$outages.x - m$outages.y), na.rm = TRUE), 1e-9)
    expect_lt(max(abs(m$credit.x - m$credit.y), na.rm = TRUE), 1e-9)
  }
  # the expanded stand-in rows give the same weighted means, at any grouping
  rows <- expand_cells(cells)
  for (by in list("country", c("country", "year"), c("country", "sector"), "firm_size")) {
    firm_level <- group_means(latest_survey_rows(f), by, c("outages", "credit"))
    from_cells <- group_means(latest_survey_rows(rows), by, c("outages", "credit"))
    m <- merge(firm_level, from_cells, by = by)
    expect_equal(nrow(m), nrow(firm_level))
    expect_lt(max(abs(m$outages.x - m$outages.y)), 1e-9)
    expect_lt(max(abs(m$credit.x - m$credit.y)), 1e-9)
  }
  # and the cells' own aggregation agrees
  agg <- aggregate_cells(cells, c("country", "year"))
  m <- merge(expected$country_panel, agg, by = c("country", "year"))
  expect_lt(max(abs(m$outages.x - m$outages.y)), 1e-9)
})

test_that("weights matter: the published figure is not the plain mean", {
  f <- firms()
  public <- build_public_tables(build_cells(f, 1), build_country_tables(f, "outages"))
  b <- f[f$country == "B" & !is.na(f$outages), ]
  expect_equal(public$latest$outages[public$latest$country == "B"],
               sum(b$outages * b$sample_weight) / sum(b$sample_weight))
  expect_gt(abs(public$latest$outages[public$latest$country == "B"] - mean(b$outages)), 1e-6)
})

processed_path <- here::here("data/processed/processed.parquet")

test_that("on the survey data, aggregated and firm-level country figures match per year", {
  skip_if_not(file.exists(processed_path), "processed.parquet (git-ignored) not present")
  all_firms <- fix_legacy_columns(arrow::read_parquet(processed_path))
  some <- c("Kenya", "Uganda", "Colombia", "Bangladesh", "Albania", "Egypt, Arab Rep.")
  f <- all_firms[all_firms$country %in% some, , drop = FALSE]
  cols <- c("power_outages_per_month", "firms_with_credit_line_pct", "bribery_incidence_pct",
            "capacity_utilization_pct", "finance_obstacle_pct")
  cells <- suppress_small_items(
    collapse_cells(pool_firms(f, 5)$kept, cols), 5
  )
  rows <- expand_cells(cells)
  firm_level <- group_means(f, c("country", "year"), cols)
  from_cells <- group_means(rows, c("country", "year"), cols)
  compared <- 0
  for (col in cols) {
    # firms that answered, by country and year, at firm level and in the cells
    n_firm <- tapply(!is.na(f[[col]]), paste(f$country, f$year), sum)
    n_cell <- tapply(!is.na(rows[[col]]), paste(rows$country, rows$year), sum)
    m <- merge(firm_level[, c("country", "year", col)], from_cells[, c("country", "year", col)],
               by = c("country", "year"))
    key <- paste(m$country, m$year)
    complete <- n_firm[key] == n_cell[key] & n_firm[key] > 0
    expect_lt(max(abs(m[[paste0(col, ".x")]] - m[[paste0(col, ".y")]])[complete]), 1e-6)
    compared <- compared + sum(complete)
    # where answers were withheld, the figure still rests on the published firms
    expect_true(all(n_cell[key] <= n_firm[key]))
  }
  expect_gt(compared, 10)
})

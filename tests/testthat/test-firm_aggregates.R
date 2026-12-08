# tests/testthat/test-firm_aggregates.R
# Country, size and sector figures come from the firms themselves: survey-
# weighted means, each country at its latest survey, and a size or sector group
# made of the firms of that size or sector (never whole countries labelled with
# their first firm's size or sector, as the tables once were).

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal, skip_if_not,
           expect_lt],
  app/logic/firm_aggregates[weighted_mean, latest_survey_rows, group_means,
                            build_country_tables, firm_weights],
  app/logic/country_data[country_values, year_choice, firm_rows],
  app/logic/data_artifacts[fix_legacy_columns]
)

# The made-up countries below have a handful of firms each, so this file lowers
# the 30-respondent minimum (app/logic/indicator_methods.R) to 1; the test of
# the committed tables puts it back, and test-indicator_methods.R tests the rule.
withr::local_options(wbes.min_respondents = 1L)

# Two countries. A surveyed in 2010 and 2020, B in 2019. In A's 2020 survey the
# first firm is large, but most of its firms are small.
firms <- function() {
  data.frame(
    country = c(rep("A", 6), rep("B", 3)),
    country_code = c(rep("AAA", 6), rep("BBB", 3)),
    region = c(rep("AFR", 6), rep("SAR", 3)),
    income = c("Low", "Low", rep("Lower-Middle", 4), rep("Low", 3)),
    year = c(2010, 2010, 2020, 2020, 2020, 2020, 2019, 2019, 2019),
    firm_size = c("small(<20)", "large(100 and over)", "large(100 and over)",
                  "small(<20)", "small(<20)", "small(<20)",
                  "small(<20)", "medium(20-99)", "medium(20-99)"),
    sector = c("Food", "Food", "Retail", "Food", "Food", "Retail",
               "Retail", "Retail", "Food"),
    sample_weight = c(1, 1, 1, 2, 3, 4, 1, 1, 2),
    outages = c(100, 100, 10, 20, NA, 40, 5, 7, 9),
    stringsAsFactors = FALSE
  )
}

test_that("the weighted mean uses only firms that answered", {
  expect_equal(weighted_mean(c(10, 20, NA), c(1, 3, 100)), (10 + 60) / 4)
  expect_true(is.na(weighted_mean(c(NA, NA), c(1, 1))))
  expect_equal(firm_weights(data.frame(x = 1:2)), c(1, 1))   # no weights: plain mean
})

test_that("each country is taken at its latest survey", {
  last <- latest_survey_rows(firms())
  expect_equal(sort(unique(last$year[last$country == "A"])), 2020)
  expect_equal(sort(unique(last$year[last$country == "B"])), 2019)
  expect_equal(nrow(last), 7)
})

test_that("group means are survey-weighted and count the group's firms", {
  g <- group_means(latest_survey_rows(firms()), "country", "outages",
                   carry = c("region", "year"))
  a <- g[g$country == "A", ]
  expect_equal(a$outages, (10 * 1 + 20 * 2 + 40 * 4) / (1 + 2 + 4))
  expect_equal(a$sample_size, 4)
  expect_equal(a$year, 2020)
  expect_equal(a$region, "AFR")
  unweighted <- group_means(latest_survey_rows(firms()), "country", "outages", weighted = FALSE)
  expect_equal(unweighted$outages[unweighted$country == "A"], mean(c(10, 20, 40)))
})

test_that("a size group holds the firms of that size, not countries labelled by one firm", {
  t <- build_country_tables(firms(), "outages")
  a <- t$country_size[t$country_size$country == "A", ]
  expect_setequal(a$firm_size, c("large(100 and over)", "small(<20)"))
  expect_equal(a$outages[a$firm_size == "large(100 and over)"], 10)
  expect_equal(a$outages[a$firm_size == "small(<20)"], (20 * 2 + 40 * 4) / (2 + 4))
  expect_equal(a$sample_size[a$firm_size == "small(<20)"], 3)
  # Country tables carry no single size or sector for a whole country
  for (tbl in c("latest", "country_panel", "country_region")) {
    expect_false(any(c("firm_size", "sector") %in% names(t[[tbl]])), info = tbl)
  }
  expect_equal(t$latest$outages[t$latest$country == "A"], (10 + 40 + 160) / 7)
  expect_equal(nrow(t$country_panel), 3)   # A 2010, A 2020, B 2019
  # Regions average their countries, each country once
  expect_equal(t$regional$outages[t$regional$region == "AFR"], (10 + 40 + 160) / 7)
  expect_equal(t$regional$countries_count[t$regional$region == "AFR"], 1)
})

app_data <- function() {
  rows <- firms()
  c(build_country_tables(rows, "outages"), list(processed = rows, firm_data_mode = "firm"))
}

test_that("a size filter keeps each country's firms of that size", {
  d <- country_values(app_data(), list(firm_size = "small(<20)"))
  expect_equal(d$outages[d$country == "A"], (20 * 2 + 40 * 4) / 6)   # 2020 small firms
  expect_equal(d$outages[d$country == "B"], 5)
  # a large-only filter keeps A (its one large firm), not "countries filed as large"
  large <- country_values(app_data(), list(firm_size = "large(100 and over)"))
  expect_equal(large$country, "A")
  expect_equal(large$outages, 10)
})

test_that("a sector filter and a size grouping combine at firm level", {
  d <- country_values(app_data(), list(sector = "Food"), group = "firm_size")
  a <- d[d$country == "A", ]
  expect_equal(a$firm_size, "small(<20)")
  expect_equal(a$outages, 20)   # the 2020 small food firm that answered
  b <- d[d$country == "B", ]
  expect_equal(b$firm_size, "medium(20-99)")
})

test_that("the Year filter picks the latest survey, all surveys or given years", {
  expect_equal(year_choice(NULL)$mode, "latest")
  expect_equal(year_choice("latest")$mode, "latest")
  expect_equal(year_choice("all")$mode, "all")
  expect_equal(year_choice(c("2010", "2019"))$years, c(2010, 2019))
  pooled <- country_values(app_data(), list(year = "all"))
  expect_equal(pooled$outages[pooled$country == "A"], (100 + 100 + 10 + 40 + 160) / 9)
  picked <- country_values(app_data(), list(year = "2010"))
  expect_equal(picked$country, "A")
  expect_equal(picked$outages, 100)
  expect_equal(nrow(firm_rows(app_data(), list(year = "latest"))), 7)
})

test_that("old builds' misnamed finance columns are renamed to what they measure", {
  old <- data.frame(loan_application_pct = 30, overdraft_facility_pct = 4,
                    days_to_get_loan = 55, IC.FRM.FINA.ZS = 36)
  new <- fix_legacy_columns(old)
  expect_equal(new$finance_obstacle_pct, 30)        # fin16, finance a major constraint
  expect_equal(new$IC.FRM.FINA.ZS, 30)              # was fin14, credit lines
  expect_equal(new$working_capital_other_pct, 4)    # fin9
  expect_equal(new$supplier_credit_wc_pct, 55)      # fin22, a share of firms, not days
  expect_false(any(c("loan_application_pct", "days_to_get_loan") %in% names(new)))
  expect_equal(fix_legacy_columns(new), new)
})

test_that("the ETL builds its tables with these functions, not first-firm labels", {
  src <- paste(readLines(here::here("app/logic/wbes_data.R")), collapse = "\n")
  expect_false(grepl("first_non_na", src, fixed = TRUE))
  expect_true(grepl("build_country_tables(processed", src, fixed = TRUE))
})

processed_path <- here::here("data/processed/processed.parquet")

test_that("the committed country tables are the weighted latest-survey figures of the firms", {
  skip_if_not(file.exists(processed_path), "processed.parquet (git-ignored) not present")
  withr::local_options(wbes.min_respondents = 30L)
  rows <- fix_legacy_columns(arrow::read_parquet(processed_path))
  # a mean, a median (outage duration) and a follow-up-weighted question (fin27)
  cols <- intersect(c("power_outages_per_month", "firms_with_credit_line_pct", "finance_obstacle_pct",
                      "outage_duration_hrs", "days_to_loan_decision"), names(rows))
  expected <- build_country_tables(rows, cols)
  for (tbl in c("latest", "country_size", "country_sector", "country_panel")) {
    committed <- fix_legacy_columns(
      arrow::read_parquet(here::here("data/processed", paste0(tbl, ".parquet")))
    )
    keys <- intersect(c("country", "year", "firm_size", "sector"), names(expected[[tbl]]))
    if (tbl %in% c("latest", "country_size", "country_sector")) keys <- setdiff(keys, "year")
    m <- merge(expected[[tbl]], committed, by = keys, suffixes = c(".x", ""))
    expect_equal(nrow(m), nrow(expected[[tbl]]), info = tbl)
    for (col in intersect(cols, names(committed))) {
      expect_equal(is.na(m[[paste0(col, ".x")]]), is.na(m[[col]]), info = paste(tbl, col))
      if (any(!is.na(m[[col]]))) {
        expect_lt(max(abs(m[[paste0(col, ".x")]] - m[[col]]), na.rm = TRUE), 1e-9)
      }
    }
    expect_equal(m$sample_size.x, m$sample_size, info = tbl)
  }
  latest <- arrow::read_parquet(here::here("data/processed/latest.parquet"))
  expect_false(any(c("firm_size", "sector") %in% names(latest)))
  last_year <- tapply(rows$year, rows$country, max)
  expect_equal(as.numeric(latest$year), as.numeric(last_year[latest$country]))
})

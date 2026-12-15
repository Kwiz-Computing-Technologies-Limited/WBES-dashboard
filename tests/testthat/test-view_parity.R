# tests/testthat/test-view_parity.R
# Changing view must never change a number. The desktop pages and the phone
# view run side by side on the same data and filters (helper-view_parity.R),
# and every figure both show must be the same as rendered.
#
# Data: a synthetic firm table (with the country tables built from it, as the
# data build does) and the committed aggregate tables. No survey microdata.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_identical, expect_setequal,
           skip_if_not_installed],
  shiny[testServer, reactive],
  app/logic/view_figures[DEFAULT_FILTERS, headline_figures, view_data, dataset_figures,
                         same_filters, filter_choices],
  app/view/mod_mobile_ui
)

skip_if_not_installed("xml2")

# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------

test_that("both views show the same figures on firm rows, for every filter set", {
  data <- synthetic_data()
  for (case in names(FILTER_SETS)) {
    f <- FILTER_SETS[[case]]
    country <- view_data(data, f)$country[1]
    expect_same_view(data, f, country, case)
  }
  expect_same_view(data, filters(firm_size = "Small"), "Avalon", "size")
  # an economy with no figure on some radar spokes and accordion items
  sparse <- data
  sparse$latest$export_firms_pct[sparse$latest$country == "Avalon"] <- NA
  sparse$latest$water_insufficiency_pct[sparse$latest$country == "Avalon"] <- NA
  expect_same_view(sparse, filters(), "Avalon", "sparse")
})

test_that("both views show the same figures on the committed aggregate tables", {
  data <- committed_data()
  sets <- c(FILTER_SETS, list(region_income = filters(region = "AFR", income = "Low"),
                              size = filters(firm_size = "small(<20)")))
  for (case in names(sets)) {
    f <- sets[[case]]
    in_view <- view_data(data, f)$country
    expect_true(length(in_view) > 0, info = case)
    country <- if ("Kenya" %in% in_view) "Kenya" else in_view[1]
    expect_same_view(data, f, country, case)
  }
})

test_that("the headline figures follow their stated definitions", {
  data <- synthetic_data()
  rows <- data$processed
  latest_year <- tapply(rows$year, rows$country, max)
  latest_rows <- rows[rows$year == latest_year[rows$country], ]

  h <- headline_figures(data, filters())
  expect_equal(h$economies, 12)
  expect_equal(h$firms, nrow(latest_rows))                 # firms in each economy's latest survey
  expect_equal(h$years, c(2019, 2023))
  expect_equal(h$years_text, "2019-2023")

  h <- headline_figures(data, filters(year = "all"))
  expect_equal(h$firms, nrow(rows))                        # every survey's firms
  expect_equal(h$years, c(2015, 2019, 2023))

  h <- headline_figures(data, filters(year = "2019"))
  expect_equal(h$firms, sum(rows$year == 2019))
  expect_equal(h$years_text, "2019")
  expect_equal(h$labels$years, "Survey year in view")

  h <- headline_figures(data, filters(region = "AFR", sector = "Manufacturing"))
  keep <- latest_rows$region == "AFR" & latest_rows$sector == "Manufacturing"
  expect_equal(h$economies, length(unique(latest_rows$country[keep])))
  expect_equal(h$firms, sum(keep))

  # indicators: each counted once (a World Bank code repeating a named column is not counted)
  expect_equal(h$indicators, 15)
})

test_that("headings and the About page count from the data, not fixed text", {
  for (f in c("app/view/mod_overview.R", "app/view/mod_about.R", "app/view/mod_mobile_ui.R")) {
    src <- paste(readLines(here::here(f)), collapse = "\n")
    expect_false(grepl("168 economies|150\\+|181 economies|292,314|64,190|ncol\\(", src), info = f)
  }
  data <- committed_data()
  d <- dataset_figures(data)
  expect_equal(d$economies, length(unique(data$country_panel$country)))
  expect_equal(d$surveys, nrow(data$country_panel))
  expect_equal(d$firms, sum(data$country_panel$sample_size))
  # "All Years" with no other filter covers the whole data set
  h <- headline_figures(data, filters(year = "all"))
  expect_equal(h$economies, d$economies)
})

test_that("the phone's Filters tab and the sidebar are one filter state", {
  data <- synthetic_data()
  ch <- filter_choices(data)
  expect_setequal(unname(ch$region), c("all", data$regions))
  expect_true(all(c("latest", "all", "2015", "2019", "2023") %in% ch$year))
  expect_true(same_filters(filters(), list(region = "all", year = "latest")))
  expect_true(same_filters(filters(year = c("2019", "2015")), filters(year = c("2015", "2019"))))
  expect_true(!same_filters(filters(region = "AFR"), filters()))

  # the phone shows the sidebar's filters, whatever its own inputs say
  f <- filters(region = "EAP")
  testServer(mod_mobile_ui$server, args = list(wbes_data = reactive(data), global_filters = reactive(f)), {
    session$setInputs(mobile_region_filter = "all", map_indicator_mobile = "power_outages_per_month")
    expect_identical(tile(output$kpi_countries_mobile)$value, "4")
    # and returns its own selections for main.R to copy to the sidebar
    session$setInputs(mobile_region_filter = "LAC")
    expect_identical(session$returned()$region, "LAC")
  })
  # main.R copies the phone's selections to the sidebar inputs
  src <- paste(readLines(here::here("app/main.R")), collapse = "\n")
  expect_true(grepl("mobile_filters <- mod_mobile_ui$server(", src, fixed = TRUE))
  expect_true(grepl('updateSelectInput(session, "global_region_filter", selected = one(phone$region, "all"))',
                    src, fixed = TRUE))
})

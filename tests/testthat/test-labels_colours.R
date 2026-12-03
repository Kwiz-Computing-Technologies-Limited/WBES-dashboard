# tests/testthat/test-labels_colours.R
# Labels and colors that must say what the data are:
# - map popups and legends carry each indicator's own unit (outages a month,
#   hours, % of sales), not "%" after every value;
# - map circles darken as they grow (some maps reversed the palette, so the
#   biggest circles were the palest);
# - scatter axes show labels, not column codes (labels went into the color,
#   shape and title slots);
# - chart titles name what is plotted;
# - the comparison pages' controls all do something.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_match, expect_gt,
           expect_lt],
  app/logic/wbes_map[indicator_unit, map_color_fn, create_wbes_map, create_wbes_map_3d]
)

luminance <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  as.numeric(c(0.2126, 0.7152, 0.0722) %*% rgb)
}

circles <- function(map) Filter(function(x) x$method == "addCircleMarkers", map$x$calls)[[1]]$args
popups <- function(map) {
  args <- circles(map)
  Filter(function(a) is.character(a) && any(grepl("<strong>", a, fixed = TRUE)), args)[[1]]
}
legend <- function(map) Filter(function(x) x$method == "addLegend", map$x$calls)[[1]]$args[[1]]

points <- function(col, values) {
  d <- data.frame(country = c("A", "B", "C"), lat = c(0, 10, 20), lng = c(0, 10, 20))
  d[[col]] <- values
  d
}
coords <- data.frame(country = c("A", "B", "C"), lat = c(0, 10, 20), lng = c(0, 10, 20))

test_that("each indicator has its own unit", {
  expect_equal(indicator_unit("power_outages_per_month")$popup, " a month")
  expect_equal(indicator_unit("power_outages_per_month")$legend, "")
  expect_equal(indicator_unit("avg_outage_duration_hrs")$popup, " hours")
  expect_equal(indicator_unit("days_to_internet_connection")$popup, " days")
  expect_equal(indicator_unit("security_costs_pct")$popup, "% of sales")
  expect_equal(indicator_unit("collateral_required_pct")$popup, "% of the loan's value")
  expect_equal(indicator_unit("crime_obstacle_pct")$popup, "% of firms")
  expect_equal(indicator_unit("IC.FRM.CORR.ZS")$popup, "% of firms")
  expect_equal(indicator_unit("transport_perception_index")$legend, "")
})

test_that("map popups and legends use the indicator's unit", {
  m <- create_wbes_map(points("power_outages_per_month", c(1, 5, 10)), coords,
                       "power_outages_per_month", "Power Outages")
  expect_match(popups(m)[3], "Power Outages: 10 a month", fixed = TRUE)
  expect_false(any(grepl("%", popups(m), fixed = TRUE)))
  expect_false(any(grepl("%", legend(m)$labels, fixed = TRUE)))

  share <- create_wbes_map(points("crime_obstacle_pct", c(5, 20, 40)), coords,
                           "crime_obstacle_pct", "Crime")
  expect_match(popups(share)[1], "5% of firms", fixed = TRUE)
  expect_true(all(grepl("%$", legend(share)$labels)))

  m3 <- create_wbes_map_3d(points("avg_outage_duration_hrs", c(1, 2, 3)), coords,
                           "avg_outage_duration_hrs", color_label = "Outage Duration")
  expect_match(popups(m3)[3], "Outage Duration: 3 hours", fixed = TRUE)
})

test_that("bigger circles are darker on every map", {
  fn <- map_color_fn(c(1, 10), "YlOrRd")
  expect_lt(luminance(fn(10)), luminance(fn(1)))
  for (palette in c("Reds", "Oranges", "Blues", "Greens", "Purples", "YlOrRd")) {
    m <- create_wbes_map(points("power_outages_per_month", c(1, 5, 10)), coords,
                         "power_outages_per_month", "Outages", color_palette = palette)
    a <- circles(m)
    radius <- a[[3]]
    fill <- a[[6]]$fillColor
    expect_equal(which.max(radius), 3, info = palette)
    expect_lt(luminance(fill[3]), luminance(fill[1]))
  }
  m3 <- create_wbes_map_3d(points("crime_obstacle_pct", c(5, 20, 40)), coords,
                           "crime_obstacle_pct", color_palette = "Reds")
  fill3 <- circles(m3)[[6]]$fillColor
  expect_lt(luminance(fill3[3]), luminance(fill3[1]))
  # nothing reverses a palette any more
  src <- paste(unlist(lapply(c(list.files(here::here("app/view"), "[.]R$", full.names = TRUE),
                               here::here("app/logic/wbes_map.R")), readLines)), collapse = "\n")
  expect_false(grepl("reverse_colors", src, fixed = TRUE))
  expect_false(grepl("rev(brewer.pal", src, fixed = TRUE))
})

# All calls to `fns` inside an expression, skipping empty arguments (as in
# test-chart_descriptions.R)
find_calls <- function(e, fns) {
  found <- list()
  if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% fns) found <- list(e)
  if (is.call(e) || is.pairlist(e) || is.expression(e)) {
    parts <- as.list(e)
    for (i in seq_along(parts)) {
      if (identical(parts[[i]], quote(expr = ))) next
      if (is.call(parts[[i]]) || is.pairlist(parts[[i]]) || is.expression(parts[[i]])) {
        found <- c(found, find_calls(parts[[i]], fns))
      }
    }
  }
  found
}

calls_to <- function(fn) {
  files <- list.files(here::here("app/view"), "[.]R$", full.names = TRUE)
  unlist(lapply(files, function(f) find_calls(parse(f, keep.source = FALSE), fn)),
         recursive = FALSE)
}

test_that("scatter axis labels are passed as labels, not as color, shape or title", {
  calls <- calls_to("create_scatter_with_trend")
  expect_gt(length(calls), 20)
  for (cl in calls) {
    args <- as.list(cl)[-1]
    nm <- names(args)
    if (is.null(nm)) nm <- rep("", length(args))
    # data, x_col and y_col may be positional; nothing after them is
    positional <- which(nm == "")
    expect_true(all(positional <= 3), info = paste(deparse(cl), collapse = ""))
    expect_true(all(c("x_label", "y_label") %in% nm), info = paste(deparse(cl), collapse = ""))
  }
})

test_that("chart titles name what is plotted", {
  src <- paste(unlist(lapply(list.files(here::here("app/view"), "[.]R$", full.names = TRUE),
                             readLines)), collapse = "\n")
  for (wrong in c("Bribery by Transaction Type", "Training & Skills", "Training & Development",
                  "Internet & Telecom Access", "Corruption vs. Business Growth",
                  "Corruption vs. Investment", "Female Participation Trends",
                  "Skills & Gender Correlation", "Exports, Imports & FDI")) {
    expect_false(grepl(wrong, src, fixed = TRUE), info = wrong)
  }
  # NY.GDP.PCAP.KD.ZG is GDP per capita growth, never plain "GDP growth"
  all_src <- paste(src, paste(readLines(here::here("app/logic/wb_integration/wb_api.R")),
                              collapse = "\n"))
  expect_false(grepl("GDP Growth(?! *per)", gsub("GDP per Capita Growth", "", all_src),
                     perl = TRUE))
})

test_that("the comparison pages' Sort Order works and no button is left idle", {
  for (m in c("benchmark_regional", "benchmark_sector", "benchmark_size")) {
    src <- paste(readLines(here::here("app/view", paste0("mod_", m, ".R"))), collapse = "\n")
    expect_true(grepl("input$sort_order", src, fixed = TRUE), info = m)
    expect_true(grepl("categoryorder = bar_order()", src, fixed = TRUE), info = m)
    buttons <- regmatches(src, gregexpr('actionButton\\(ns\\("([a-z_]+)"\\)', src))[[1]]
    for (b in sub('.*ns\\("([a-z_]+)"\\).*', "\\1", buttons)) {
      expect_true(grepl(paste0("input$", b), src, fixed = TRUE), info = paste(m, b))
    }
  }
})

test_that("the crime risk pie keeps red for high risk whichever bands appear", {
  src <- paste(readLines(here::here("app/view/mod_crime.R")), collapse = "\n")
  expect_match(src, '"High Risk" = "#dc3545"', fixed = TRUE)
  expect_match(src, '"Low Risk" = "#2E7D32"', fixed = TRUE)
  expect_match(src, "filter(!is.na(IC.FRM.CRIM.ZS))", fixed = TRUE)
})

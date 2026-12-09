# tests/testthat/test-informal_filters.R
# The sidebar's Region, Income Group and Survey Year filters narrow the informal
# pages (their map, tiles, tables and pickers) through informal_surveys_in_view();
# Sector and Firm Size do not apply there and are greyed out.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_setequal, expect_lt, expect_gt,
           skip_if_not, skip_if_not_installed, skip_if],
  app/logic/informal_charts[informal_tables, informal_surveys_in_view, informal_city_map, informal_map_view]
)

path <- function(name) here::here("data", "processed", paste0(name, ".parquet"))

tables <- function() {
  skip_if_not(file.exists(path("informal_surveys")), "informal tables not built")
  informal_tables(list(
    informal_surveys = arrow::read_parquet(path("informal_surveys")),
    informal_cities = arrow::read_parquet(path("informal_cities")),
    informal_estimates = arrow::read_parquet(path("informal_estimates"))
  ))
}

filters <- function(region = "all", income = "all", year = "latest") {
  list(region = region, income = income, year = year, sector = "all", firm_size = "all",
       custom_regions = list(), custom_sectors = list())
}

test_that("Region and Income Group keep the surveys of matching economies", {
  tb <- tables()
  all_years <- informal_surveys_in_view(tb, filters(year = "all"))
  expect_equal(nrow(all_years), nrow(tb$surveys))
  afr <- informal_surveys_in_view(tb, filters(region = "AFR", year = "all"))
  expect_gt(nrow(afr), 0)
  expect_lt(nrow(afr), nrow(all_years))
  expect_true(all(afr$region == "AFR"))
  low <- informal_surveys_in_view(tb, filters(income = "Low", year = "all"))
  expect_true(all(low$income == "Low"))
  expect_lt(nrow(low), nrow(all_years))
  none <- informal_surveys_in_view(tb, filters(region = "ECA", year = "all"))
  expect_equal(nrow(none), 0)
  # a custom region is a set of economy names
  custom <- informal_surveys_in_view(tb, list(
    region = "custom:Two", income = "all", year = "all",
    custom_regions = list(Two = list(countries = c("Ghana", "Peru")))))
  expect_setequal(custom$economy, c("Ghana", "Peru"))
})

test_that("Survey Year works as on the formal pages: latest per economy, or chosen years", {
  tb <- tables()
  latest <- informal_surveys_in_view(tb, filters(year = "latest"))
  expect_equal(nrow(latest), length(unique(tb$surveys$economy)))
  expect_true("Lao PDR2026" %in% latest$survey)
  expect_false("Lao PDR2019" %in% latest$survey)
  y2019 <- informal_surveys_in_view(tb, filters(year = "2019"))
  expect_true(all(y2019$year == 2019))
  expect_true("Lao PDR2019" %in% y2019$survey)
  two <- informal_surveys_in_view(tb, filters(year = c("2019", "2026")))
  expect_setequal(unique(two$year), c(2019, 2026))
  # Sector and Firm Size never remove an informal survey
  f <- filters(year = "all"); f$sector <- "Manufacturing"; f$firm_size <- "Small"
  expect_equal(nrow(informal_surveys_in_view(tb, f)), nrow(tb$surveys))
})

test_that("the map draws only the cities of the surveys in view, and looks at them", {
  tb <- tables()
  markers <- function(m) {
    calls <- m$x$calls
    i <- which(vapply(calls, function(k) k$method, "") == "addCircleMarkers")
    if (length(i) == 0) return(0L)
    length(calls[[i[1]]]$args[[1]])
  }
  view <- function(m) m$x$setView   # list(c(lat, lng), zoom, options)
  world <- informal_city_map(tb, informal_surveys_in_view(tb, filters(year = "all")))
  expect_equal(markers(world), nrow(tb$cities))
  expect_equal(view(world)[[2]], 2)
  afr <- informal_surveys_in_view(tb, filters(region = "AFR", year = "all"))
  m_afr <- informal_city_map(tb, afr)
  expect_equal(markers(m_afr), sum(tb$cities$survey %in% afr$survey))
  expect_lt(markers(m_afr), markers(world))
  lac <- informal_surveys_in_view(tb, filters(region = "LAC", year = "all"))
  m_lac <- informal_city_map(tb, lac)
  expect_equal(markers(m_lac), sum(tb$cities$survey %in% lac$survey))
  v <- view(m_lac)   # centred on the cities, zoomed in
  expect_gt(v[[2]], 2)
  expect_lt(v[[1]][[2]], 0)   # a western longitude: Peru's cities are on screen
  expect_equal(markers(informal_city_map(tb, informal_surveys_in_view(tb, filters(region = "ECA")))), 0L)
})

test_that("the map view is the world for spread-out points and closer for one country", {
  expect_equal(informal_map_view(numeric(0), numeric(0))$zoom, 2)
  expect_equal(informal_map_view(c(-77, 100), c(-12, 20))$zoom, 2)
  one <- informal_map_view(c(-77.0, -76.9), c(-12.1, -12.0))
  expect_equal(one$zoom, 5)
  expect_equal(one$lng, -76.95)
})

test_that("in a browser, Region narrows the informal map and tiles, and Sector is greyed out", {
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "no Chrome or Chromium for the browser check")
  skip_if_not(file.exists(path("informal_surveys")), "informal tables not built")
  withr::local_envvar(NOT_CRAN = "true")
  chrome <- chromote::default_chromote_object()
  old_timeout <- chrome$default_timeout
  chrome$default_timeout <- 60
  withr::defer(chrome$default_timeout <- old_timeout)

  app <- shinytest2::AppDriver$new(
    here::here(), name = "informal-filters", width = 1440, height = 900,
    load_timeout = 180 * 1000, timeout = 60 * 1000,
    options = list(lifecycle_verbosity = "quiet")
  )
  withr::defer(app$stop())

  tile <- "(function () { var t = document.querySelector('#informal_overview-tiles .kpi-value');
    return t ? parseInt(t.textContent, 10) : -1; })()"
  markers <- "(function () { try { var n = 0;
    HTMLWidgets.find('#informal_overview-city_map').getMap().eachLayer(function (l) { if (l instanceof L.CircleMarker) n++; });
    return n; } catch (e) { return -1; } })()"
  rows <- "document.querySelectorAll('#informal_overview-survey_table table tbody tr').length"
  sector_disabled <- "(function () { var s = document.getElementById('global_sector_filter');
    return s.disabled || (s.selectize && s.selectize.isDisabled); })()"

  # open the Informal Sector: Overview page as a reader would, from the menu
  app$run_js("document.querySelector(\".navbar a[data-bs-toggle='tab'][data-value='informal_overview']\").click()")
  app$wait_for_js(paste0(tile, " > 0 && ", markers, " > 0 && ", rows, " > 0"), timeout = 60 * 1000)
  tb <- tables()
  n_latest <- length(unique(tb$surveys$economy))
  expect_equal(app$get_js(tile), n_latest)             # Survey Year defaults to Latest
  expect_true(app$get_js(sector_disabled))              # Sector greyed out here
  world_markers <- app$get_js(markers)
  expect_gt(world_markers, 0)

  app$set_inputs(global_region_filter = "AFR", wait_ = FALSE)
  afr <- informal_surveys_in_view(tb, filters(region = "AFR"))
  app$wait_for_js(paste0(tile, " === ", nrow(afr)), timeout = 60 * 1000)
  app$wait_for_js(paste0(markers, " === ", sum(tb$cities$survey %in% afr$survey)), timeout = 60 * 1000)
  expect_lt(app$get_js(markers), world_markers)
  expect_equal(app$get_js(rows), nrow(afr))

  # All Years brings Lao PDR 2019 back
  app$set_inputs(global_year_filter = "all", wait_ = FALSE)
  afr_all <- informal_surveys_in_view(tb, filters(region = "AFR", year = "all"))
  app$wait_for_js(paste0(tile, " === ", nrow(afr_all)), timeout = 60 * 1000)
  app$set_inputs(global_region_filter = "all", wait_ = FALSE)
  app$wait_for_js(paste0(tile, " === ", nrow(tb$surveys)), timeout = 60 * 1000)

  # back on a formal page the sector filter is usable again
  app$run_js("document.querySelector(\".navbar a[data-bs-toggle='tab'][data-value='overview']\").click()")
  app$wait_for_js(paste0("!", sector_disabled), timeout = 30 * 1000)
})

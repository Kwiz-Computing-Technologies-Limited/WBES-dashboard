# tests/testthat/helper-view_parity.R
# Runs the desktop pages and the phone view side by side (shiny::testServer)
# on the same data and the same filters, and compares every figure both show
# as rendered: the headline tiles, the map, the obstacle and regional charts,
# the gauges, the distribution charts and fits, the country profile, the domain
# figures and the informal-sector coverage. Used by test-view_parity.R (synthetic
# and committed aggregate data) and test-view_parity_live.R (the full data, on
# Modal, in both data modes).

options(box.path = here::here())

box::use(
  testthat[expect_equal, expect_true, expect_gt, expect_identical, skip_if_not],
  shiny[testServer, reactive],
  app/logic/firm_aggregates[build_country_tables],
  app/logic/view_figures[DEFAULT_FILTERS, view_data],
  app/view/mod_overview,
  app/view/mod_mobile_ui,
  app/view/mod_country_profile,
  app/view/mod_infrastructure,
  app/view/mod_corruption,
  app/view/mod_workforce,
  app/view/mod_performance,
  app/view/mod_crime,
  app/view/mod_finance_access,
  app/view/mod_informal_overview
)

# ---------------------------------------------------------------------------
# Data
# ---------------------------------------------------------------------------

processed_path <- function(name) here::here("data", "processed", paste0(name, ".parquet"))

informal_parts <- function() {
  if (!file.exists(processed_path("informal_surveys"))) return(list())
  list(
    informal_surveys = arrow::read_parquet(processed_path("informal_surveys")),
    informal_cities = arrow::read_parquet(processed_path("informal_cities")),
    informal_estimates = arrow::read_parquet(processed_path("informal_estimates"))
  )
}

# Twelve made-up economies in three regions and two income groups. Six were
# surveyed in 2015 and 2019, six in 2019 and 2023; 150 firms a survey, a third
# in each sector and size.
synthetic_data <- function() {
  set.seed(20261215)
  econ <- data.frame(
    country = c("Avalon", "Borduria", "Carpania", "Dorne", "Elbonia", "Freedonia",
                "Genovia", "Hyrkania", "Illyria", "Krakozhia", "Latveria", "Molvania"),
    region = rep(c("AFR", "EAP", "LAC"), each = 4),
    income = rep(c("Low", "Upper-Middle"), 6),
    stringsAsFactors = FALSE
  )
  econ$country_code <- toupper(substr(econ$country, 1, 3))
  surveys <- rbind(
    data.frame(country = econ$country[1:6], year = 2015),
    data.frame(country = econ$country, year = 2019),
    data.frame(country = econ$country[7:12], year = 2023)
  )
  n <- 150
  rows <- do.call(rbind, lapply(seq_len(nrow(surveys)), function(i) {
    e <- econ[econ$country == surveys$country[i], ]
    shift <- i / nrow(surveys)
    yes <- function(p) ifelse(stats::runif(n) < p, 100, 0)
    data.frame(
      country = e$country, country_code = e$country_code, region = e$region, income = e$income,
      year = surveys$year[i],
      sector = rep(c("Manufacturing", "Retail", "Services"), length.out = n),
      firm_size = rep(c("Small", "Medium", "Large"), each = 1, length.out = n)[sample(n)],
      sample_weight = stats::runif(n, 0.5, 3),
      female_ownership = stats::runif(n) < 0.3,
      power_outages_per_month = stats::rpois(n, 1 + 6 * shift),
      outage_duration_hrs = stats::rexp(n, 1 / (1 + 4 * shift)),
      firms_with_generator_pct = yes(0.2 + 0.5 * shift),
      water_insufficiency_pct = yes(0.1 + 0.2 * shift),
      firms_with_credit_line_pct = yes(0.6 - 0.4 * shift),
      firms_with_bank_account_pct = yes(0.9 - 0.2 * shift),
      collateral_required_pct = yes(0.5 + 0.3 * shift),
      bribery_incidence_pct = yes(0.05 + 0.3 * shift),
      mgmt_time_regulations_pct = stats::runif(n, 0, 30),
      informal_competition_pct = yes(0.3 + 0.2 * shift),
      capacity_utilization_pct = stats::runif(n, 40 + 20 * shift, 95),
      female_workers_pct = stats::runif(n, 10, 60),
      female_ownership_pct = yes(0.3),
      export_firms_pct = yes(0.1 + 0.2 * shift),
      security_costs_pct = stats::runif(n, 0, 4 * shift + 0.5),
      IC.FRM.FINA.ZS = yes(0.15 + 0.3 * shift),
      IC.FRM.CORR.ZS = yes(0.10 + 0.3 * shift),
      IC.FRM.CRIM.ZS = yes(0.05 + 0.2 * shift),
      IC.FRM.WKFC.ZS = yes(0.10 + 0.25 * shift),
      stringsAsFactors = FALSE
    )
  }))
  tables <- build_country_tables(rows)
  c(tables, list(
    processed = rows,
    firm_data_mode = "firm",
    countries = econ$country,
    years = sort(unique(rows$year)),
    regions = sort(unique(econ$region)),
    sectors = sort(unique(rows$sector)),
    country_coordinates = data.frame(country = econ$country, lat = seq(-30, 40, length.out = 12),
                                     lng = seq(-80, 120, length.out = 12))
  ), informal_parts())
}

# The committed aggregate tables, as a deploy without firm rows loads them
committed_data <- function() {
  skip_if_not(file.exists(processed_path("latest")), "aggregate tables not built")
  box::use(app/logic/data_artifacts[load_precomputed])
  d <- suppressMessages(load_precomputed(here::here("data")))
  d$processed <- NULL
  d$firm_data_mode <- "none"
  d
}

filters <- function(...) utils::modifyList(DEFAULT_FILTERS, list(...))

# Defaults, a region, an income group, a year, a sector, and every year
FILTER_SETS <- list(
  defaults = filters(),
  region = filters(region = "AFR"),
  income = filters(income = "Low"),
  year = filters(year = "2019"),
  sector = filters(sector = "Manufacturing"),
  all_years = filters(year = "all")
)

# The same on the full data, plus a region with a firm size
LIVE_SETS <- c(FILTER_SETS, list(region_size = filters(region = "SAR", firm_size = "small(<20)")))

# The data the app loads here, in each mode it can: the private firm table
# (where the suite runs next to it, on Modal) and, with WBES_DATA_MODE=aggregated,
# the public cells and tables scripts/build_public_cells.R writes to data/public/.
# A mode whose data is absent (a laptop has only the aggregate tables) is left out.
live_modes <- function() {
  box::use(app/logic/data_artifacts[load_precomputed])
  load <- function(mode) {
    env <- if (mode == "aggregated") c(WBES_DATA_MODE = "aggregated") else c(WBES_DATA_MODE = NA)
    d <- withr::with_envvar(env, suppressMessages(load_precomputed(here::here("data"))))
    if (!is.null(d) && identical(d$firm_data_mode, mode)) d
  }
  Filter(Negate(is.null), list(firm = load("firm"), aggregated = load("aggregated")))
}

# ---------------------------------------------------------------------------
# Reading rendered outputs
# ---------------------------------------------------------------------------

html_of <- function(x) {
  if (is.list(x) && !is.null(x$html)) as.character(x$html) else as.character(x)
}
doc_of <- function(x) xml2::read_html(paste0("<div>", html_of(x), "</div>"))
squash <- function(x) gsub("\\s+", " ", trimws(x))
has_class <- function(cls) sprintf("contains(concat(' ', normalize-space(@class), ' '), ' %s ')", cls)

# A headline tile: its figure (the full number where it is shortened) and label
tile <- function(x) {
  doc <- doc_of(x)
  v <- xml2::xml_find_first(doc, sprintf("//*[%s]", has_class("kpi-value")))
  sr <- xml2::xml_find_first(v, sprintf(".//*[%s]", has_class("kpi-sr")))
  value <- squash(xml2::xml_text(if (inherits(sr, "xml_missing")) v else sr))
  label <- xml2::xml_find_first(doc, sprintf("//*[%s] | //*[%s]/p", has_class("kpi-label"), has_class("kpi-mobile")))
  list(value = value, label = squash(xml2::xml_text(label)))
}

# The numbers in a piece of rendered text, in order
numbers <- function(x) {
  txt <- gsub(",", "", squash(xml2::xml_text(doc_of(x))))
  as.numeric(regmatches(txt, gregexpr("-?[0-9]+(\\.[0-9]+)?", txt))[[1]])
}

# The data of a plotly chart: each trace's x, y (or r, theta, value) and name
traces <- function(json) {
  w <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  lapply(w$x$data, function(t) {
    keep <- t[intersect(c("x", "y", "r", "theta", "value", "name", "type"), names(t))]
    lapply(keep, function(v) if (is.list(v)) unlist(v) else v)
  })
}

# The circles of a leaflet map: position and popup
circles <- function(json) {
  w <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  calls <- Filter(function(cl) identical(cl$method, "addCircleMarkers"), w$x$calls)
  if (length(calls) == 0) return(data.frame(lat = numeric(0), lng = numeric(0), popup = character(0)))
  a <- calls[[1]]$args
  is_popup <- vapply(a, function(v) {
    v <- unlist(v)
    is.character(v) && length(v) > 0 && all(grepl("<strong>", v, fixed = TRUE))
  }, logical(1))
  out <- data.frame(lat = unlist(a[[1]]), lng = unlist(a[[2]]),
                    popup = if (any(is_popup)) unlist(a[[which(is_popup)[1]]]) else NA_character_,
                    stringsAsFactors = FALSE)
  out[order(out$lat, out$lng), , drop = FALSE]
}

# The rows of a fitted-distributions table: distribution, AIC, p-value
fit_rows <- function(x) {
  doc <- doc_of(x)
  rows <- xml2::xml_find_all(doc, "//tbody/tr")
  vapply(rows, function(r) {
    cells <- squash(xml2::xml_text(xml2::xml_find_all(r, "./td")))
    paste(cells[c(2, 4, 6)], collapse = " | ")
  }, character(1))
}

# ---------------------------------------------------------------------------
# Both views, run on the same data and filters
# ---------------------------------------------------------------------------

DENSITY <- c("female_workers_pct", "capacity_utilization_pct")

desktop_view <- function(data, f, country) {
  out <- list()
  testServer(mod_overview$server, args = list(wbes_data = reactive(data), global_filters = reactive(f)), {
    session$setInputs(map_indicator = "power_outages_per_month", density_var_1 = DENSITY[1],
                      density_var_2 = DENSITY[2])
    out$tiles <<- lapply(list(output$kpi_countries, output$kpi_firms, output$kpi_years,
                              output$kpi_indicators), tile)
    out$scope <<- tryCatch(squash(xml2::xml_text(doc_of(output$kpi_scope))), error = function(e) NA)
    out$map <<- circles(output$world_map)
    out$obstacles <<- traces(output$obstacles_chart)
    out$regional <<- traces(output$regional_comparison)
    out$gauges <<- c(traces(output$infrastructure_gauge), traces(output$finance_gauge))
    out$density <<- c(traces(output$density_plot_1), traces(output$density_plot_2))
    out$stats <<- list(numbers(output$density_stats_1), numbers(output$density_stats_2))
    out$fits <<- list(fit_rows(output$dist_fit_table_1), fit_rows(output$dist_fit_table_2))
  })
  suppressWarnings(testServer(mod_country_profile$server,
             args = list(wbes_data = reactive(data), global_filters = reactive(f),
                         wb_prefetched_data = reactive(if (is.null(data$wb_macro)) list() else data$wb_macro)), {
    session$setInputs(country_select = country)
    s <- doc_of(output$country_summary)
    vals <- squash(xml2::xml_text(xml2::xml_find_all(s, sprintf("//*[%s]", has_class("kpi-value")))))
    sr <- xml2::xml_find_first(s, sprintf("//*[%s]", has_class("kpi-sr")))
    out$country <<- list(
      year = vals[1], region = vals[2], income = vals[3],
      firms = if (inherits(sr, "xml_missing")) vals[5] else squash(xml2::xml_text(sr))
    )
    out$radar <<- traces(output$radar_chart)
    m <- doc_of(output$key_metrics)
    spans <- squash(xml2::xml_text(xml2::xml_find_all(m, "//span[contains(@class, 'fw-bold')]")))
    out$metrics <<- stats::setNames(spans, c("outages", "duration", "credit", "bribery", "capacity", "female_ownership"))
  }))
  # (the domain pages' other charts warn about rows they leave out; not compared here)
  domain <- function(module, ids) {
    vals <- list()
    suppressWarnings(testServer(module$server, args = list(wbes_data = reactive(data), global_filters = reactive(f)), {
      for (id in ids) vals[[id]] <<- numbers(output[[id]])[1]
    }))
    vals
  }
  out$domain <- c(
    domain(mod_infrastructure, c("kpi_outages", "kpi_generator")),
    domain(mod_corruption, "kpi_bribery"),
    domain(mod_workforce, "kpi_female_workers"),
    domain(mod_performance, "kpi_capacity"),
    domain(mod_crime, "kpi_security_cost")
  )
  if (!is.null(data$processed)) out$domain <- c(out$domain, domain(mod_finance_access, "kpi_credit_line"))
  if (!is.null(data$informal_surveys)) {
    testServer(mod_informal_overview$server, args = list(wbes_data = reactive(data), global_filters = reactive(f)), {
      session$setInputs(indicator = "bank_account")
      t <- doc_of(output$tiles)
      v <- xml2::xml_find_all(t, sprintf("//*[%s]", has_class("kpi-value")))
      out$informal <<- list(
        surveys = squash(xml2::xml_text(v[[1]])), economies = squash(xml2::xml_text(v[[2]])),
        city_surveys = squash(xml2::xml_text(v[[3]])),
        bars = traces(output$survey_bars)
      )
    })
  }
  out
}

phone_view <- function(data, f, country) {
  out <- list()
  testServer(mod_mobile_ui$server, args = list(wbes_data = reactive(data), global_filters = reactive(f)), {
    session$setInputs(map_indicator_mobile = "power_outages_per_month",
                      density_var_1_mobile = DENSITY[1], density_var_2_mobile = DENSITY[2],
                      country_select_mobile = country)
    out$tiles <<- lapply(list(output$kpi_countries_mobile, output$kpi_firms_mobile,
                              output$kpi_years_mobile, output$kpi_indicators_mobile), tile)
    out$scope <<- tryCatch(squash(xml2::xml_text(doc_of(output$kpi_scope_mobile))), error = function(e) NA)
    out$map <<- circles(output$world_map_mobile)
    out$obstacles <<- traces(output$obstacles_chart_mobile)
    out$regional <<- traces(output$regional_comparison_mobile)
    out$gauges <<- c(traces(output$infrastructure_gauge_mobile), traces(output$finance_gauge_mobile))
    out$density <<- c(traces(output$density_plot_1_mobile), traces(output$density_plot_2_mobile))
    out$stats <<- list(numbers(output$density_stats_1_mobile), numbers(output$density_stats_2_mobile))
    out$fits <<- list(fit_rows(output$dist_fit_table_1_mobile), fit_rows(output$dist_fit_table_2_mobile))
    chips <- squash(xml2::xml_text(xml2::xml_find_all(doc_of(output$country_kpis_mobile),
                                                      "//*[contains(@class, 'chip-label')]")))
    chip <- function(name) {
      hit <- grep(paste0("^", name, ":"), chips, value = TRUE)
      if (length(hit) == 0) NA_character_ else squash(sub(paste0("^", name, ":"), "", hit[1]))
    }
    out$country <<- list(year = chip("Survey year"), region = chip("Region"), income = chip("Income"),
                         firms = chip("Firms surveyed"))
    out$radar <<- traces(output$country_radar_mobile)
    acc <- function(x) numbers(x)
    out$accordions <<- list(infra = acc(output$country_infrastructure_mobile),
                            finance = acc(output$country_finance_mobile),
                            governance = acc(output$country_governance_mobile))
    first <- function(x) numbers(x)[1]
    infra <- numbers(output$domain_infrastructure_mobile)
    out$domain <<- list(
      kpi_outages = infra[1], kpi_generator = infra[2],
      kpi_bribery = first(output$domain_corruption_mobile),
      kpi_female_workers = first(output$domain_workforce_mobile),
      kpi_capacity = first(output$domain_performance_mobile),
      kpi_security_cost = first(output$domain_crime_mobile),
      kpi_credit_line = first(output$domain_finance_mobile)
    )
    if (!is.null(data$informal_surveys)) {
      txt <- numbers(output$domain_informal_mobile)
      out$informal <<- list(text = txt, bars = traces(output$informal_chart_mobile))
    }
  })
  out
}

expect_same_view <- function(data, f, country, case) {
  d <- desktop_view(data, f, country)
  p <- phone_view(data, f, country)
  info <- function(what) paste(case, what)

  # Headline figures: the same value and the same label in both views
  for (k in seq_along(d$tiles)) {
    expect_identical(p$tiles[[k]]$value, d$tiles[[k]]$value, info = info(paste("tile", k)))
    expect_identical(p$tiles[[k]]$label, d$tiles[[k]]$label, info = info(paste("tile label", k)))
  }
  expect_identical(p$scope, d$scope, info = info("scope"))

  # Map, obstacles, regions, gauges: the same data drawn
  expect_gt(nrow(d$map), 0)
  expect_equal(p$map, d$map, info = info("map"), ignore_attr = TRUE)
  strip <- function(tr) lapply(tr, function(t) t[intersect(c("x", "y", "r", "theta", "value"), names(t))])
  expect_equal(strip(p$obstacles), strip(d$obstacles), info = info("obstacles"))
  expect_equal(strip(p$regional), strip(d$regional), info = info("regional"))
  expect_equal(strip(p$gauges), strip(d$gauges), info = info("gauges"))
  expect_equal(strip(p$density), strip(d$density), info = info("density"))
  expect_equal(p$stats, d$stats, info = info("density stats"))
  for (k in 1:2) {
    expect_identical(p$fits[[k]], utils::head(d$fits[[k]], 2), info = info(paste("fits", k)))
  }

  # Country profile: facts, radar and the figures both list
  expect_identical(p$country$year, d$country$year, info = info("country year"))
  expect_identical(p$country$region, d$country$region, info = info("country region"))
  expect_identical(p$country$income, d$country$income, info = info("country income"))
  expect_identical(p$country$firms, d$country$firms, info = info("country firms"))
  expect_equal(strip(p$radar), strip(d$radar), info = info("radar"))
  num <- function(x) suppressWarnings(as.numeric(x))
  expect_equal(p$accordions$infra[1], num(d$metrics[["outages"]]), info = info("country outages"))
  expect_equal(p$accordions$finance[1], num(d$metrics[["credit"]]), info = info("country credit"))
  expect_equal(p$accordions$governance[1], num(d$metrics[["bribery"]]), info = info("country bribery"))

  # Domain figures: each phone panel against its desktop page
  for (id in names(d$domain)) {
    expect_equal(p$domain[[id]], d$domain[[id]], info = info(id))
  }

  # Informal sector: the same surveys in view
  if (!is.null(d$informal)) {
    expect_equal(p$informal$text[1], as.numeric(d$informal$surveys), info = info("informal surveys"))
    expect_true(as.numeric(d$informal$economies) %in% p$informal$text, info = info("informal economies"))
    expect_true(as.numeric(gsub(",", "", d$informal$city_surveys)) %in% p$informal$text,
                info = info("informal city surveys"))
    expect_equal(strip(p$informal$bars), strip(d$informal$bars), info = info("informal bars"))
  }
  invisible(list(desktop = d, phone = p))
}


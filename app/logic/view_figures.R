# app/logic/view_figures.R
# Every figure the desktop pages and the phone view both show, worked out once.
#
# Both views call these functions with the same data and the same filters (the
# sidebar's filters; the phone's Filters tab sets the same ones), so switching
# view never changes a number. Each figure has one definition, and its label
# says what it counts:
#
# - Economies in view: the economies the filters keep.
# - Firms surveyed: the firms in the surveys in view. With "Latest Year (per
#   country)" that is the firms in each economy's latest survey; with "All
#   Years" every survey's firms; with chosen years the firms in those years'
#   surveys. A sector or size filter counts only that sector's or size's firms.
# - Survey years: the years of the surveys in view, first to last, and how many.
# - Indicators: the indicators with a figure for at least one economy in view
#   (each counted once: the World Bank code columns repeat named ones).
#
# The two data modes compute every figure the same way. Where the public
# (aggregated) data cannot give the same number, mode_notes() says why, in one
# line each, under the headline figures of both views, under the desktop
# sidebar's filters (every page) and on the phone's Domains and Filters tabs:
# - it leaves out firms in groups of fewer than 5 and blanks answers given by
#   fewer than 5 firms of a group, so counts and averages can differ, most for
#   questions few firms answer;
# - a sector or size breakdown leaves out the firms whose sector or size it
#   withholds (with how many);
# - medians need each firm's answer: they come from the published tables, so a
#   view worked out from the cells (a sector or size filter, All Years) shows
#   them as N/A.

box::use(
  stats[na.omit, sd, median, var, ks.test],
  MASS[fitdistr],
  app/logic/country_data[country_values, with_coordinates, year_choice, view_table, firm_rows],
  app/logic/firm_aggregates[indicator_columns],
  app/logic/data_artifacts[is_aggregated, withheld_note],
  app/logic/indicator_methods[MEDIAN_COLUMNS],
  app/logic/public_data[MIN_CELL],
  app/logic/shared_filters[get_filter_choices],
  app/logic/custom_regions[get_region_choices],
  app/logic/custom_sectors[get_sector_choices]
)

#' The filters when none are set: every economy, each at its latest survey
#' @export
DEFAULT_FILTERS <- list(region = "all", sector = "all", firm_size = "all", income = "all",
                        year = "latest", custom_regions = list(), custom_sectors = list())

# World Bank code columns (IC.FRM.*); each repeats a named indicator column.
WB_CODE <- "^IC[.]FRM[.]"

or_default <- function(filters) if (is.null(filters)) DEFAULT_FILTERS else filters

#' The choices of each filter, the same in the sidebar and the phone's Filters tab
#'
#' @param data The app data list
#' @param custom_regions Custom regions (named list)
#' @param custom_sectors Custom sector groups (named list)
#' @return list(region, sector, firm_size, income, year), each a named vector
#' @export
filter_choices <- function(data, custom_regions = list(), custom_sectors = list()) {
  d <- function() data
  years <- if (is.null(data$years)) character(0) else as.character(sort(data$years))
  list(
    region = get_region_choices(d, custom_regions),
    sector = get_sector_choices(d, custom_sectors),
    firm_size = get_filter_choices(data$country_size, "firm_size", add_all = TRUE, all_label = "All Sizes"),
    income = get_filter_choices(data$latest, "income", add_all = TRUE, all_label = "All Income Levels"),
    year = c("Latest Year (per country)" = "latest", "All Years" = "all", stats::setNames(years, years))
  )
}

#' Whether two filter sets keep the same firms (the custom groups aside)
#' @param a,b Filter lists
#' @return TRUE or FALSE
#' @export
same_filters <- function(a, b) {
  norm <- function(x, default) {
    x <- as.character(unlist(x))
    if (length(x) == 0) default else sort(x)
  }
  keys <- c(region = "all", sector = "all", firm_size = "all", income = "all", year = "latest")
  all(vapply(names(keys), function(k) identical(norm(a[[k]], keys[[k]]), norm(b[[k]], keys[[k]])),
             logical(1)))
}

#' The country rows both views show for a filter set
#'
#' One row per economy (per economy and year when years are picked), from the
#' firms the filters keep, with map coordinates.
#'
#' @param data The app data list
#' @param filters The filters (NULL for the defaults)
#' @return Data frame, or NULL without data
#' @export
view_data <- function(data, filters = NULL) {
  if (is.null(data)) return(NULL)
  with_coordinates(country_values(data, or_default(filters)), data)
}

#' Indicators with a figure for at least one economy in view
#' @param cv view_data()
#' @return Character vector of column names
#' @export
indicators_in_view <- function(cv) {
  if (is.null(cv) || nrow(cv) == 0) return(character(0))
  cols <- indicator_columns(cv)
  cols <- cols[!grepl(WB_CODE, cols)]
  cols[vapply(cv[cols], function(v) any(!is.na(v)), logical(1))]
}

#' The survey years in view
#'
#' The years of the surveys the filters keep: each economy's latest survey
#' year, the years picked, or (All Years) every year its economies were
#' surveyed.
#'
#' @param data The app data list
#' @param filters The filters
#' @param cv view_data() for these filters
#' @return Sorted numeric vector
#' @export
survey_years_in_view <- function(data, filters = NULL, cv = view_data(data, filters)) {
  if (is.null(cv) || nrow(cv) == 0) return(numeric(0))
  yc <- year_choice(or_default(filters)$year)
  years <- if (yc$mode == "all" && !"year" %in% names(cv) && !is.null(data$country_panel)) {
    data$country_panel$year[data$country_panel$country %in% cv$country]
  } else if ("year" %in% names(cv)) {
    cv$year
  } else {
    numeric(0)
  }
  sort(unique(as.numeric(years[!is.na(years)])))
}

#' A span of years as text: "2009-2026", "2019", or "None"
#' @param years Numeric years
#' @return Character
#' @export
year_span <- function(years) {
  years <- years[!is.na(years)]
  if (length(years) == 0) return("None")
  lo <- min(years)
  hi <- max(years)
  if (lo == hi) as.character(lo) else paste0(lo, "-", hi)
}

#' Which surveys are in view, in words (shown under the headline figures)
#' @param filters The filters
#' @return Character
#' @export
view_scope <- function(filters = NULL) {
  yc <- year_choice(or_default(filters)$year)
  surveys <- switch(yc$mode,
    latest = "each economy's latest survey",
    all = "every survey of each economy",
    years = paste("the surveys of", paste(sort(yc$years), collapse = ", "))
  )
  paste0("Figures for the filters set, from ", surveys, ".")
}

#' The public data's one-line note on what it leaves out
#' @export
PUBLIC_DATA_NOTE <- paste0(
  "Public data: firms in groups of fewer than ", MIN_CELL, " are left out, and an answer given ",
  "by fewer than ", MIN_CELL, " firms of a group is blanked, so counts and averages can differ ",
  "from the full survey data, most for questions few firms answer."
)

#' The public data's one-line note on medians it cannot show
#' @export
MEDIAN_NOTE <- paste(
  "Public data: medians (outage duration, outage losses, days to a water or internet",
  "connection) need each firm's answer, so with these filters they show as N/A; they are",
  "shown for each economy's latest survey or chosen survey years, with no sector or size filter."
)

#' Whether the medians (outage duration, ...) have figures for these filters
#'
#' Always with the firm data. The public (aggregated) data has them only where
#' a published table holds the firms the filters keep (country_data's
#' view_table()); cells hold means, and a median cannot be rebuilt from them.
#'
#' @param data The app data list
#' @param filters The filters
#' @param group NULL, "firm_size" or "sector" (as country_values())
#' @return TRUE or FALSE
#' @export
medians_available <- function(data, filters = NULL, group = NULL) {
  if (!is_aggregated(data)) return(TRUE)
  tbl <- view_table(or_default(filters), group)
  !is.null(tbl) && !is.null(data[[tbl]])
}

#' Why the figures for these filters can differ from the full survey data
#'
#' Empty with the firm data. With the public (aggregated) data: what it leaves
#' out (always), the firms a sector or size filter leaves out (with how many),
#' and, where it applies, that medians are not available.
#'
#' @param data The app data list
#' @param filters The filters
#' @return Character vector, one line per note
#' @export
mode_notes <- function(data, filters = NULL) {
  if (is.null(data) || !is_aggregated(data)) return(character(0))
  f <- or_default(filters)
  active <- function(x) !is.null(x) && length(x) > 0 && !all(x %in% c("all", "", NA))
  dims <- c(if (active(f$sector)) "sector", if (active(f$firm_size)) "firm_size")
  withheld <- if (length(dims)) {
    withheld_note(firm_rows(data, utils::modifyList(f, list(sector = "all", firm_size = "all"))), dims)
  }
  c(PUBLIC_DATA_NOTE, withheld, if (!medians_available(data, f)) MEDIAN_NOTE)
}

#' The headline figures, as both views show them
#'
#' @param data The app data list
#' @param filters The filters
#' @param cv view_data() for these filters (computed when not given)
#' @return list(economies, firms, years, years_text, n_years, indicators, labels,
#'   scope, notes (mode_notes()))
#' @export
headline_figures <- function(data, filters = NULL, cv = view_data(data, filters)) {
  years <- survey_years_in_view(data, filters, cv)
  n_years <- length(years)
  list(
    economies = if (is.null(cv)) 0L else length(unique(na.omit(cv$country))),
    firms = if (is.null(cv)) 0 else sum(cv$sample_size, na.rm = TRUE),
    years = years,
    years_text = year_span(years),
    n_years = n_years,
    indicators = length(indicators_in_view(cv)),
    labels = list(
      economies = "Economies in view",
      firms = "Firms surveyed in view",
      years = if (n_years == 1) "Survey year in view" else paste0("Survey years in view (", n_years, ")"),
      indicators = "Indicators with data in view"
    ),
    scope = view_scope(filters),
    notes = mode_notes(data, filters)
  )
}

#' Figures for the whole data set (page headings, the About page)
#'
#' @param data The app data list
#' @return list(economies, surveys, firms, first_year, last_year, indicators,
#'   informal = list(surveys, interviews, cities, economies, first_year, last_year))
#' @export
dataset_figures <- function(data) {
  panel <- data$country_panel
  if (is.null(panel)) panel <- data$latest
  out <- list(
    economies = length(unique(na.omit(panel$country))),
    surveys = nrow(panel),
    firms = sum(panel$sample_size, na.rm = TRUE),
    first_year = suppressWarnings(min(panel$year, na.rm = TRUE)),
    last_year = suppressWarnings(max(panel$year, na.rm = TRUE)),
    indicators = length(indicators_in_view(data$latest)),
    informal = NULL
  )
  s <- data$informal_surveys
  if (!is.null(s) && nrow(s) > 0) out$informal <- informal_coverage(as.data.frame(s), data$informal_cities)
  out
}

#' What a set of informal surveys covers
#' @param surveys Informal surveys (informal_surveys_in_view())
#' @param cities The informal city table (one row per city survey), to count
#'   distinct cities; NULL to count city surveys only
#' @return list(surveys, economies, city_surveys, cities, interviews, businesses,
#'   first_year, last_year, median_year)
#' @export
informal_coverage <- function(surveys, cities = NULL) {
  if (is.null(surveys) || nrow(surveys) == 0) {
    return(list(surveys = 0L, economies = 0L, city_surveys = 0, cities = 0, interviews = 0,
                businesses = 0, first_year = NA, last_year = NA, median_year = NA))
  }
  distinct <- sum(surveys$cities)
  if (!is.null(cities) && all(c("survey", "city") %in% names(cities))) {
    kept <- cities[cities$survey %in% surveys$survey, , drop = FALSE]
    economy <- surveys$economy[match(kept$survey, surveys$survey)]
    distinct <- length(unique(paste(economy, kept$city)))
  }
  list(
    surveys = nrow(surveys),
    economies = length(unique(surveys$iso3)),
    city_surveys = sum(surveys$cities),
    cities = distinct,
    interviews = sum(surveys$interviews),
    businesses = round(sum(surveys$est_businesses), -3),
    first_year = min(surveys$year),
    last_year = max(surveys$year),
    median_year = round(median(surveys$year))
  )
}

# ---------------------------------------------------------------------------
# Overview panels
# ---------------------------------------------------------------------------

# The obstacles the Overview ranks: label, then the column holding the share of
# firms naming it a major obstacle.
OBSTACLES <- c(
  "Access to Finance" = "IC.FRM.FINA.ZS",
  "Electricity" = "IC.FRM.ELEC.ZS",
  "Corruption" = "IC.FRM.CORR.ZS",
  "Infrastructure" = "IC.FRM.INFRA.ZS",
  "Crime" = "IC.FRM.CRIM.ZS",
  "Workforce Quality" = "IC.FRM.WKFC.ZS"
)

col_mean <- function(d, col) {
  if (is.null(d) || !col %in% names(d)) return(NA_real_)
  v <- mean(d[[col]], na.rm = TRUE)
  if (is.nan(v)) NA_real_ else v
}

#' Share of firms naming each obstacle a major one, averaged over the economies
#' in view, smallest first
#' @param cv view_data()
#' @return data.frame(obstacle, pct)
#' @export
obstacle_shares <- function(cv) {
  pct <- vapply(OBSTACLES, function(col) col_mean(cv, col), numeric(1))
  out <- data.frame(obstacle = names(OBSTACLES), pct = unname(pct), stringsAsFactors = FALSE)
  out <- out[!is.na(out$pct), , drop = FALSE]
  out <- out[order(out$pct), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Regions as the plain mean of their economies in view
#' @param cv view_data()
#' @param cols Indicator columns
#' @return data.frame(region, one column per indicator)
#' @export
regional_means <- function(cv, cols = c("power_outages_per_month", "firms_with_credit_line_pct",
                                        "bribery_incidence_pct")) {
  if (is.null(cv) || !"region" %in% names(cv)) return(data.frame(region = character(0)))
  d <- cv[!is.na(cv$region), , drop = FALSE]
  regions <- sort(unique(as.character(d$region)))
  out <- data.frame(region = regions, stringsAsFactors = FALSE)
  for (col in cols) {
    out[[col]] <- vapply(regions, function(r) col_mean(d[d$region == r, , drop = FALSE], col),
                         numeric(1), USE.NAMES = FALSE)
  }
  out
}

#' The Infrastructure Quality score: 100 less 10 points per average monthly
#' outage over the economies in view, kept within 0 to 100
#' @param cv view_data()
#' @return Number (one decimal), or NA
#' @export
infrastructure_score <- function(cv) {
  outages <- col_mean(cv, "power_outages_per_month")
  if (is.na(outages)) return(NA_real_)
  round(max(0, min(100, 100 - outages * 10)), 1)
}

#' The Credit Access score: the average share of firms with a credit line over
#' the economies in view
#' @param cv view_data()
#' @return Number (one decimal), or NA
#' @export
finance_score <- function(cv) {
  round(col_mean(cv, "firms_with_credit_line_pct"), 1)
}

#' A readable label for an indicator column
#' @param col Column name
#' @return Character
#' @export
indicator_label <- function(col) {
  x <- gsub("_pct$", " (%)", col)
  x <- gsub("_per_month$", " (per month)", x)
  x <- gsub("_", " ", x)
  x <- gsub("IC\\.FRM\\.", "", x)
  tools::toTitleCase(x)
}

#' The indicators the distribution charts offer: every indicator in view
#' @param cv view_data()
#' @return Named character vector (label = column)
#' @export
density_variables <- function(cv) {
  cols <- indicators_in_view(cv)
  stats::setNames(cols, vapply(cols, indicator_label, character(1), USE.NAMES = FALSE))
}

#' The two indicators the distribution charts open on
#' @param choices density_variables()
#' @return Character vector of two columns
#' @export
density_defaults <- function(choices) {
  pick <- function(want, fallback) if (want %in% choices) want else fallback
  c(pick("female_workers_pct", choices[1]),
    pick("capacity_utilization_pct", choices[min(2, length(choices))]))
}

#' The values of one indicator over the economies in view
#' @param cv view_data()
#' @param col Column
#' @return Numeric vector without missing values (NULL when the column is absent)
#' @export
indicator_values <- function(cv, col) {
  if (is.null(cv) || is.null(col) || length(col) != 1 || col == "" || !col %in% names(cv)) return(NULL)
  v <- cv[[col]]
  v[!is.na(v) & is.finite(v)]
}

#' Summary of one indicator over the economies in view (the distribution charts)
#' @param values indicator_values()
#' @return list(n, min, max, sd, mean, median), each rounded as shown; NULL
#'   below 3 values
#' @export
value_summary <- function(values) {
  if (is.null(values) || length(values) < 3) return(NULL)
  list(n = length(values), min = round(min(values), 1), max = round(max(values), 1),
       sd = round(sd(values), 1), mean = round(mean(values), 1),
       median = round(median(values), 1))
}

fit_row <- function(distribution, params, aic, ks) {
  data.frame(
    Distribution = distribution, Parameters = params, AIC = round(aic, 1),
    `KS Stat` = if (is.null(ks) || !is.finite(ks$statistic)) NA_real_ else round(unname(ks$statistic), 4),
    `p-value` = if (is.null(ks) || !is.finite(ks$p.value)) NA_real_ else round(ks$p.value, 4),
    stringsAsFactors = FALSE, check.names = FALSE
  )
}

quiet_ks <- function(...) tryCatch(suppressWarnings(ks.test(...)), error = function(e) NULL)

#' Distributions fitted to one indicator over the economies in view
#'
#' Normal, log-normal, gamma, exponential and Weibull (positive values), and
#' beta (shares from 0 to 100), each with its AIC and Kolmogorov-Smirnov test.
#' Ranked: fits the test does not reject (p >= 0.05) first, then by AIC.
#'
#' @param values indicator_values()
#' @return data.frame(Rank, Distribution, Parameters, AIC, KS Stat, p-value),
#'   with attribute "any_significant"; NULL below 10 values; a 0-row frame when
#'   nothing fits
#' @export
distribution_fits <- function(values) {
  if (is.null(values) || length(values) < 10) return(NULL)
  rows <- list()
  add <- function(expr) {
    r <- tryCatch(suppressWarnings(expr), error = function(e) NULL)
    if (!is.null(r)) rows[[length(rows) + 1]] <<- r
  }
  add({
    f <- fitdistr(values, "normal")
    fit_row("Normal", paste0("μ=", round(f$estimate["mean"], 2), ", σ=", round(f$estimate["sd"], 2)),
            2 * 2 - 2 * f$loglik,
            quiet_ks(values, "pnorm", mean = f$estimate["mean"], sd = f$estimate["sd"]))
  })
  if (all(values > 0)) {
    add({
      f <- fitdistr(values, "lognormal")
      fit_row("Log-normal", paste0("μₗ=", round(f$estimate["meanlog"], 2), ", σₗ=",
                                   round(f$estimate["sdlog"], 2)),
              2 * 2 - 2 * f$loglik,
              quiet_ks(values, "plnorm", meanlog = f$estimate["meanlog"], sdlog = f$estimate["sdlog"]))
    })
    add({
      f <- fitdistr(values, "gamma")
      fit_row("Gamma", paste0("k=", round(f$estimate["shape"], 2), ", θ=", round(1 / f$estimate["rate"], 2)),
              2 * 2 - 2 * f$loglik,
              quiet_ks(values, "pgamma", shape = f$estimate["shape"], rate = f$estimate["rate"]))
    })
    add({
      f <- fitdistr(values, "exponential")
      fit_row("Exponential", paste0("λ=", round(f$estimate["rate"], 4)), 2 * 1 - 2 * f$loglik,
              quiet_ks(values, "pexp", rate = f$estimate["rate"]))
    })
    add({
      f <- fitdistr(values, "weibull")
      fit_row("Weibull", paste0("k=", round(f$estimate["shape"], 2), ", λ=", round(f$estimate["scale"], 2)),
              2 * 2 - 2 * f$loglik,
              quiet_ks(values, "pweibull", shape = f$estimate["shape"], scale = f$estimate["scale"]))
    })
  }
  if (all(values >= 0) && all(values <= 100)) {
    scaled <- pmax(0.001, pmin(0.999, values / 100))
    m <- mean(scaled)
    v <- var(scaled)
    if (v > 1e-10 && v < m * (1 - m)) {
      a <- m * ((m * (1 - m) / v) - 1)
      b <- (1 - m) * ((m * (1 - m) / v) - 1)
      if (a > 0.01 && b > 0.01 && is.finite(a) && is.finite(b)) {
        add({
          f <- fitdistr(scaled, "beta", start = list(shape1 = a, shape2 = b))
          ks <- quiet_ks(scaled, "pbeta", shape1 = f$estimate["shape1"], shape2 = f$estimate["shape2"])
          if (is.null(ks)) NULL else
            fit_row("Beta", paste0("α=", round(f$estimate["shape1"], 2), ", β=", round(f$estimate["shape2"], 2)),
                    2 * 2 - 2 * f$loglik, ks)
        })
      }
    }
  }
  if (length(rows) == 0) {
    out <- data.frame(Rank = integer(0), Distribution = character(0))
    attr(out, "any_significant") <- FALSE
    return(out)
  }
  df <- do.call(rbind, rows)
  sig <- !is.na(df$`p-value`) & df$`p-value` >= 0.05
  df <- df[order(-sig, df$AIC), , drop = FALSE]
  rownames(df) <- NULL
  df <- cbind(Rank = seq_len(nrow(df)), df)
  attr(df, "any_significant") <- any(sig)
  df
}

# ---------------------------------------------------------------------------
# Country profile
# ---------------------------------------------------------------------------

#' The economies a country picker offers: those in view, sorted
#' @param cv view_data()
#' @return Character vector
#' @export
countries_in_view <- function(cv) {
  if (is.null(cv) || nrow(cv) == 0) return(character(0))
  sort(unique(as.character(na.omit(cv$country))))
}

#' One economy's rows in view
#' @param cv view_data()
#' @param country Economy name
#' @return Data frame (one row, or one per year picked)
#' @export
country_rows <- function(cv, country) {
  if (is.null(cv) || is.null(country) || length(country) != 1) return(cv[0, , drop = FALSE])
  cv[!is.na(cv$country) & cv$country == country, , drop = FALSE]
}

first_text <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) "N/A" else as.character(x[1])
}

#' Facts about one economy in view: firms surveyed, region, income group,
#' survey year
#' @param rows country_rows()
#' @return list(firms, region, income, year)
#' @export
country_facts <- function(rows) {
  if (is.null(rows) || nrow(rows) == 0) {
    return(list(firms = NA_real_, region = "N/A", income = "N/A", year = "N/A"))
  }
  list(
    firms = if ("sample_size" %in% names(rows) && !is.na(rows$sample_size[1])) round(rows$sample_size[1]) else NA_real_,
    region = first_text(rows$region),
    income = first_text(rows$income),
    year = if ("year" %in% names(rows)) first_text(rows$year) else "N/A"
  )
}

#' One indicator for one economy, rounded as shown
#' @param rows country_rows()
#' @param col Column
#' @param digits Decimals
#' @return Number or NA
#' @export
country_metric <- function(rows, col, digits = 1) {
  if (is.null(rows) || nrow(rows) == 0 || !col %in% names(rows) || is.na(rows[[col]][1])) return(NA_real_)
  round(rows[[col]][1], digits)
}

#' The country radar: six 0 to 100 scores, NA where the economy has no figure
#' @param rows country_rows()
#' @return Named numeric vector
#' @export
country_radar_values <- function(rows) {
  val <- function(col, scale = 1, invert = FALSE) {
    if (is.null(rows) || nrow(rows) == 0 || !col %in% names(rows) || is.na(rows[[col]][1])) return(NA_real_)
    v <- rows[[col]][1] * scale
    if (invert) 100 - min(v, 100) else min(v, 100)
  }
  c(
    "Infrastructure" = val("power_outages_per_month", scale = 5, invert = TRUE),
    "Finance Access" = val("firms_with_credit_line_pct"),
    "Low Corruption" = val("bribery_incidence_pct", invert = TRUE),
    "Capacity Use" = val("capacity_utilization_pct"),
    "Export Orient." = val("export_firms_pct", scale = 2),
    "Gender Equity" = val("female_ownership_pct", scale = 2)
  )
}

#' The column behind each radar axis
#' @export
RADAR_COLUMNS <- c(
  "Infrastructure" = "power_outages_per_month",
  "Finance Access" = "firms_with_credit_line_pct",
  "Low Corruption" = "bribery_incidence_pct",
  "Capacity Use" = "capacity_utilization_pct",
  "Export Orient." = "export_firms_pct",
  "Gender Equity" = "female_ownership_pct"
)

# ---------------------------------------------------------------------------
# Domain pages
# ---------------------------------------------------------------------------

#' The domain pages' headline figures: averages over the economies in view,
#' rounded as shown
#' @param cv view_data()
#' @return Named list of numbers (NA where no economy has a figure)
#' @export
domain_figures <- function(cv) {
  r <- function(col, digits = 1) round(col_mean(cv, col), digits)
  list(
    outages = r("power_outages_per_month"),
    outage_duration = r("outage_duration_hrs"),
    generator = r("firms_with_generator_pct"),
    credit_line = r("firms_with_credit_line_pct"),
    bank_account = r("firms_with_bank_account_pct"),
    bribery = r("bribery_incidence_pct"),
    female_workers = r("female_workers_pct"),
    capacity = r("capacity_utilization_pct"),
    security_costs = r("security_costs_pct", 2)
  )
}

#' A figure as shown: the number with its unit, or "N/A"
#' @param x Number
#' @param suffix Unit, e.g. "%"
#' @return Character
#' @export
shown <- function(x, suffix = "") {
  if (is.null(x) || length(x) == 0 || is.na(x)) "N/A" else paste0(x, suffix)
}

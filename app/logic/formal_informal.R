# app/logic/formal_informal.R
# The rules for setting formal and informal figures side by side
# (docs/informal-sector-review.md, section 2.7; approved 8 Dec 2026):
#
# - matched questions only: the pairs below, whose wording is the same or close;
# - the same city where the formal survey is stratified by it (the formal
#   survey's sampling region), otherwise the formal national figure, marked so;
# - survey years no more than two years apart; further apart is "too far apart"
#   and not shown;
# - each population labelled; never averaged, summed or ranked together.
#
# The comparison table is built on Modal from both raw files
# (scripts/build_informal.R) and holds only aggregates.

#' The matched questions: informal indicator, formal Indicators Database
#' variable, how close the wording is, and what to tell the reader
#' @export
MATCHED_QUESTIONS <- data.frame(
  informal = c("bank_account", "female_owner", "no_loan_needed", "loan_terms_deterred",
               "inputs_on_credit", "bought_equipment", "sold_on_credit"),
  formal = c("fin15", "gend1", "fin20", "fin26", "fin22", "perf4", "fin18_any"),
  label = c("Bank account", "Woman among the owners", "Did not apply for a loan: no need",
            "Did not apply: put off by procedures, rates or guarantees",
            "Credit from suppliers or customers", "Bought machinery, equipment or vehicles",
            "Sells on credit"),
  match = c("comparable", "close", "comparable", "close", "close", "close", "close"),
  note = c(
    "Informal: a bank account to run the business. Formal: a checking or savings account.",
    "Informal: the owner is a woman. Formal: any woman among the owners.",
    "Both: share of all businesses that did not apply because they needed no loan.",
    "Formal adds loan size and expecting a refusal; informal adds not being registered.",
    "Informal: bought inputs on credit or took advances. Formal: used supplier or customer credit for working capital.",
    "Informal: bought machinery, equipment or vehicles. Formal: bought fixed assets in the last fiscal year.",
    "Informal: sold on credit. Formal: some of last year's sales paid after delivery."
  ),
  stringsAsFactors = FALSE
)

#' Most years allowed between the informal and the formal survey
#' @export
MAX_YEARS_APART <- 2L

#' Formal sampling regions that are the same city as an informal survey city
#' (or its metropolitan area). Other cities are compared with national figures.
#' @export
CITY_TO_FORMAL_REGION <- data.frame(
  iso3 = c("AFG", "BGD", "BGD", "BGD", "KHM", "CAF", "CAF", "COD", "IRQ", "IRQ", "IRQ", "IRQ",
           "IDN", "LAO", "MOZ", "MOZ", "PER", "PER", "TZA", "ZMB", "ZMB", "ZMB", "ZWE"),
  city = c("Kabul", "Dhaka MA", "Chittagong MA", "Cox's Bazar", "Phnom Penh", "Bangui", "Berberati",
           "Kinshasa", "Baghdad", "Basrah", "Najaf", "Sulaymaniyah", "Jakarta DKI (Java)", "Vientiane",
           "Maputo", "Nampula", "Lima", "Trujillo", "Dar es Salaam", "Kitwe", "Lusaka", "Ndola", "Harare"),
  formal_region = c("Kabul", "Dhaka City", "Chattogram", "Cox'S Bazar", "Phnom Penh", "Bangui",
                    "Berberati", "Kinshasa", "Baghdad", "Basrah", "Najaf", "Sulaymaniyah",
                    "Special Capital Region Of Jakarta", "Vientiane", "Maputo (Greater)", "Nampula",
                    "Lima", "Trujillo", "Dar-Es-Salaam", "Kitwe", "Lusaka", "Ndola", "Harare"),
  stringsAsFactors = FALSE
)

#' The formal firm values each matched question compares with
#'
#' @param f Formal firm rows from the Indicators Database (wbcode, year, wt,
#'   strata, a2x, size, idstd and the formal variables)
#' @return f with one numeric column per MATCHED_QUESTIONS$formal (0 or 100,
#'   or NA where the firm did not answer); fin18_any is 100 when some of last
#'   year's sales were paid after delivery (fin18 > 0)
#' @export
formal_matched_values <- function(f) {
  num <- function(x) suppressWarnings(as.numeric(x))
  for (v in intersect(setdiff(MATCHED_QUESTIONS$formal, "fin18_any"), names(f))) f[[v]] <- num(f[[v]])
  if ("fin18" %in% names(f)) {
    fin18 <- num(f$fin18)
    f$fin18_any <- ifelse(is.na(fin18), NA_real_, ifelse(fin18 > 0, 100, 0))
  }
  f
}

#' Formal and informal figures side by side, under the rules above
#'
#' For every informal survey: the formal survey of the same economy closest in
#' time; for each matched question, the informal figure for the survey's cities
#' together beside the formal national figure (all firms, and small firms of 5
#' to 19 workers); and for each city the formal survey stratifies by, the
#' informal city figure beside the formal figure for that city or region.
#'
#' @param inf_est Informal estimates (informal_estimates(), group_type "all")
#' @param inf_surveys Informal surveys table (survey, iso3, year)
#' @param f Formal firm rows, after formal_matched_values()
#' @param estimate design_estimate() (passed in to keep this module light)
#' @param status informal_status()
#' @return Long data frame, one row per survey, place and matched question
#' @export
build_pairs <- function(inf_est, inf_surveys, f, estimate, status) {
  f$iso3 <- substr(as.character(f$wbcode), 1, 3)
  f$year <- as.integer(f$year)
  rows <- list()
  formal_fig <- function(g, v) {
    r <- estimate(g[[v]], g$wt, paste(g$wbcode, g$strata), as.character(g$idstd))
    # every formal figure is shown, however few firms answered; blank only when none did
    ok <- r$n > 0
    list(est = if (ok) r$est else NA_real_, lo = if (ok) max(0, r$est - 1.96 * r$se) else NA_real_,
         hi = if (ok) min(100, r$est + 1.96 * r$se) else NA_real_, n = r$n)
  }
  for (k in seq_len(nrow(inf_surveys))) {
    s <- inf_surveys[k, ]
    fy <- sort(unique(f$year[f$iso3 == s$iso3]))
    if (length(fy) == 0) next
    year <- fy[which.min(abs(fy - s$year))]
    apart <- year - s$year
    g_all <- f[f$iso3 == s$iso3 & f$year == year, , drop = FALSE]
    places <- data.frame(city = "All surveyed cities", formal_region = NA_character_,
                         scope = "national", stringsAsFactors = FALSE)
    m <- CITY_TO_FORMAL_REGION[CITY_TO_FORMAL_REGION$iso3 == s$iso3, , drop = FALSE]
    if (nrow(m)) places <- rbind(places, data.frame(city = m$city, formal_region = m$formal_region,
                                                    scope = "same city", stringsAsFactors = FALSE))
    for (p in seq_len(nrow(places))) {
      pl <- places[p, ]
      g <- if (pl$scope == "national") g_all else g_all[as.character(g_all$a2x) == pl$formal_region, , drop = FALSE]
      if (nrow(g) == 0) next
      small <- g[!is.na(g$size) & as.numeric(g$size) == 1, , drop = FALSE]
      for (q in seq_len(nrow(MATCHED_QUESTIONS))) {
        mq <- MATCHED_QUESTIONS[q, ]
        ie <- inf_est[inf_est$survey == s$survey & inf_est$city == pl$city &
                        inf_est$group_type == "all" & inf_est$indicator == mq$informal, , drop = FALSE]
        if (nrow(ie) == 0) next
        fa <- formal_fig(g, mq$formal)
        fs <- if (pl$scope == "national") formal_fig(small, mq$formal) else list(est = NA_real_, n = NA_integer_)
        rows[[length(rows) + 1]] <- data.frame(
          survey = s$survey, city = pl$city, scope = pl$scope, formal_region = pl$formal_region,
          question = mq$informal, formal_variable = mq$formal,
          informal_est = ie$est, informal_lo = ie$ci_lo, informal_hi = ie$ci_hi, informal_n = ie$n,
          informal_status = ie$status,
          formal_year = year, years_apart = apart,
          formal_est = fa$est, formal_lo = fa$lo, formal_hi = fa$hi, formal_n = fa$n,
          formal_small_est = fs$est, formal_small_n = fs$n,
          shown = abs(apart) <= MAX_YEARS_APART & !is.na(ie$est) & !is.na(fa$est),
          stringsAsFactors = FALSE
        )
      }
    }
  }
  do.call(rbind, rows)
}

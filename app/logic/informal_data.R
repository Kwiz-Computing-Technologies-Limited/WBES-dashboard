# app/logic/informal_data.R
# The World Bank's Informal Sector Enterprise Surveys: indicator definitions and
# the survey estimator that turns the raw interviews into publishable figures.
#
# These surveys interview unregistered businesses in named cities, chosen by
# block (area) sampling, not from a list of registered firms. Their figures
# describe the informal businesses of the surveyed cities, never a country, and
# they are kept in their own tables: they are never averaged or added together
# with the formal Enterprise Surveys (docs/informal-sector-review.md).
#
# Defaults Jean approved (8 Dec 2026), recorded in docs/data-defaults.md:
# - weight: wweak (the World Bank's own choice since May 2025), wmedian for the
#   two early surveys that carry no other (Mozambique 2018, Zimbabwe 2017);
# - geography: each city, plus "All surveyed cities" per survey;
# - uncertainty: standard errors from the design, strata within each city and
#   clusters of blocks (id_cluster, or the block, id_square, where a survey has
#   no clusters), by Taylor linearisation;
# - publishing: a figure needs at least 30 businesses that answered and an
#   effective sample (after weighting) of at least 30; it is flagged "low
#   precision" when the effective sample is below 50.
#
# The build (scripts/build_informal.R, run on Modal next to the raw data)
# writes only the resulting aggregate tables.

box::use(
  stats[setNames],
  app/logic/firm_aggregates[weighted_median]
)

#' Label used for a survey's cities taken together
#' @export
ALL_CITIES <- "All surveyed cities"

#' Smallest number of businesses that answered behind a published figure
#' @export
INFORMAL_MIN_N <- 30L
#' Smallest effective sample behind a published figure
#' @export
INFORMAL_MIN_NEFF <- 30L
#' Effective sample below which a figure is flagged as imprecise
#' @export
INFORMAL_LOW_NEFF <- 50L

# --- recoding helpers --------------------------------------------------------

num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# 1 = yes, 2 = no; negative codes (don't know, refused, not applicable) missing
yes_no <- function(x, base = NULL) {
  v <- num(x)
  out <- ifelse(v == 1, 100, ifelse(v == 2, 0, NA_real_))
  if (!is.null(base)) out[!base] <- NA_real_
  out
}

# 100 when the answer is one of `codes`, 0 for another valid answer
one_of <- function(x, codes, valid = NULL) {
  v <- num(x)
  ok <- if (is.null(valid)) !is.na(v) & v >= 0 else v %in% valid
  out <- ifelse(v %in% codes, 100, 0)
  out[!ok] <- NA_real_
  out
}

# A count or amount; negative codes missing
amount <- function(x, lo = 0, hi = Inf) {
  v <- num(x)
  v[!is.na(v) & (v < lo | v > hi)] <- NA_real_
  v
}

col <- function(d, name) if (name %in% names(d)) d[[name]] else rep(NA, nrow(d))

# --- indicators --------------------------------------------------------------

#' The informal indicators: what each measures, how, and from which question
#'
#' `stat` is "pct" (share of businesses, %), or "median" (a survey-weighted
#' median of a count or amount). `base` says which businesses the share is of.
#' @export
INFORMAL_INDICATORS <- data.frame(
  indicator = c(
    # the owner
    "female_owner", "owner_age", "owner_no_schooling", "owner_secondary_plus", "owner_experience",
    "necessity_start", "opportunity_start", "own_funds_start", "had_contract_job", "has_contract_job",
    # the business
    "workers", "one_person", "five_plus", "unpaid_workers", "family_workers",
    "home_based", "fixed_premises", "temporary_stall", "mobile_hawker",
    "activity_making", "activity_reselling", "activity_services",
    "months_open", "hours_open", "written_records", "separate_accounts", "written_budget",
    "sales_target", "profit_last_month", "uses_machinery", "uses_vehicles",
    # money
    "bank_account", "mobile_money", "mm_pay_suppliers", "mm_save", "mm_pay_bills",
    "mm_receive_payments", "mm_pay_loans", "mm_pay_workers",
    "has_loan", "applied_loan", "why_no_need", "why_complex", "why_rates", "why_guarantee",
    "why_not_registered", "why_other", "no_loan_needed", "loan_terms_deterred",
    "daytoday_banks", "daytoday_microfinance", "daytoday_moneylenders", "daytoday_friends",
    "inputs_on_credit", "sold_on_credit", "bought_equipment",
    # infrastructure
    "needs_electricity", "grid_connected", "pays_electricity", "outage_last_month",
    "uses_water", "water_short_last_month", "cellphone", "computer",
    # registration and informality
    "registered_main_agency", "why_unreg_cost_time", "why_unreg_taxes", "why_unreg_inspections",
    "why_unreg_bribes", "why_unreg_no_benefit", "why_unreg_no_info",
    "benefit_finance", "benefit_inputs_services", "benefit_fewer_bribes", "benefit_customers",
    "prices_lower", "bribes_to_operate"
  ),
  label = c(
    "Owner is a woman", "Owner's age (median, years)", "Owner had no schooling",
    "Owner completed senior secondary school or more", "Owner's years of experience (median)",
    "Started because no other source of income", "Started to build a profitable business",
    "Started with own funds", "Owner once had a wage job with a contract",
    "Owner has a wage job with a contract now",
    "People working last month (median)", "One person working", "Five or more people working",
    "Some unpaid workers", "Some family members working",
    "Run from home", "Fixed premises outside the home", "Stall or other temporary structure",
    "No fixed premises (hawker or mobile)",
    "Makes goods", "Resells goods", "Provides services",
    "Months open a year (median)", "Hours open on a normal day (median)",
    "Keeps written business records", "Keeps business money apart from the household's",
    "Has a written budget", "Has a sales target", "Made a profit last month",
    "Uses machinery or equipment", "Uses vehicles",
    "Has a bank account for the business", "Uses mobile money",
    "Pays suppliers with mobile money", "Saves with mobile money", "Pays utility bills with mobile money",
    "Receives customer payments with mobile money", "Repays loans with mobile money",
    "Pays workers with mobile money",
    "Has a loan for the business", "Applied for a loan in the last year",
    "Did not apply: no need", "Did not apply: procedures too complex",
    "Did not apply: interest rates too high", "Did not apply: no required guarantee",
    "Did not apply: not registered, so would be refused", "Did not apply: other reason",
    "Did not apply because no loan was needed", "Did not apply: put off by procedures, rates or guarantees",
    "Uses banks for day-to-day operations", "Uses microfinance for day-to-day operations",
    "Uses moneylenders for day-to-day operations", "Uses friends or relatives for day-to-day operations",
    "Buys inputs on credit or takes customer advances", "Sells on credit",
    "Bought machinery, equipment or vehicles",
    "Needs electricity to work", "Connected to the electricity grid", "Pays for electricity",
    "Had a power outage last month", "Uses water to work", "Had too little water last month",
    "Uses a mobile phone", "Uses a computer",
    "Registered with the main registration agency",
    "Not registered: cost and time", "Not registered: taxes", "Not registered: inspections and meetings",
    "Not registered: informal payments", "Not registered: no benefit", "Not registered: does not know how",
    "Registering would help: finance", "Registering would help: inputs and public services",
    "Registering would help: fewer bribes", "Registering would help: customers",
    "Prices lower than registered businesses'", "Must give gifts or bribes to stay in business"
  ),
  domain = c(
    rep("owner", 10), rep("business", 21), rep("money", 25), rep("infrastructure", 8),
    rep("registration", 13)
  ),
  stat = c(
    "pct", "median", "pct", "pct", "median", "pct", "pct", "pct", "pct", "pct",
    "median", "pct", "pct", "pct", "pct", "pct", "pct", "pct", "pct", "pct", "pct", "pct",
    "median", "median", "pct", "pct", "pct", "pct", "pct", "pct", "pct",
    rep("pct", 25), rep("pct", 8), rep("pct", 13)
  ),
  base = c(
    "all businesses", "all businesses", "all businesses", "all businesses", "all businesses",
    "all businesses", "all businesses", "all businesses", "all businesses", "all businesses",
    "all businesses", "all businesses", "all businesses", "all businesses", "all businesses",
    rep("all businesses", 7), "all businesses", "all businesses",
    rep("all businesses", 7),
    "all businesses", "all businesses", rep("businesses using mobile money", 6),
    "all businesses", "all businesses", rep("businesses that did not apply", 6),
    "all businesses", "all businesses", rep("all businesses", 4), rep("all businesses", 3),
    "all businesses", "businesses that need electricity", "businesses on the grid",
    "businesses on the grid", "all businesses", "businesses that use water",
    "all businesses", "all businesses",
    "all businesses", rep("all businesses", 6), rep("all businesses", 4),
    "all businesses", "all businesses"
  ),
  question = c(
    "b2a", "b9", "b11", "b11", "b10", "b6d", "b6b", "b8", "b18", "b17",
    "sc2", "sc2", "sc2", "l1b", "l2", "c1a", "c1a", "c1a", "c1a", "a41a", "a41a", "a41a",
    "d9", "d10", "ir4", "k3", "ir6", "ir7", "n7", "n3", "n4",
    "k10", "k11a", "k11b", "k11c", "k11d", "k11e", "k11f", "k11g",
    "k12", "k17", "k18", "k18", "k18", "k18", "k18", "k18", "k17, k18", "k17, k18",
    "k4d", "k4c", "k4b", "k4e", "k3b", "k5", "k6",
    "c31", "c31a", "c31b", "c32", "c38", "c39", "c42c", "c42a",
    "sc3a", "r2a", "r2b", "r2c", "r2d", "r2e", "r2f", "r6a", "r6b", "r6c", "r6d", "r10", "r5"
  ),
  stringsAsFactors = FALSE
)

#' Derive every indicator from the raw interview answers
#'
#' @param d Raw interviews (the Informal Sector Enterprise Surveys raw database)
#' @return Data frame, one row per interview, one column per indicator
#' @export
informal_frame <- function(d) {
  n <- nrow(d)
  c31 <- num(col(d, "c31")); c31a <- num(col(d, "c31a")); c38 <- num(col(d, "c38"))
  k11a <- num(col(d, "k11a")); k17 <- num(col(d, "k17")); k18 <- num(col(d, "k18"))
  sc2 <- amount(col(d, "sc2"), 1, 1000)
  b11 <- num(col(d, "b11"))
  non_applicant <- k17 == 2 & !is.na(k17)
  # fin20 and fin26 construction (shares of all businesses, applicants count 0)
  answered_k <- k17 %in% c(1, 2) & (k17 == 1 | k18 %in% 1:6)
  out <- data.frame(
    female_owner = yes_no(col(d, "b2a")),
    owner_age = amount(col(d, "b9"), 10, 100),
    owner_no_schooling = ifelse(b11 >= 1, ifelse(b11 == 1, 100, 0), NA_real_),
    owner_secondary_plus = ifelse(b11 >= 1, ifelse(b11 >= 7, 100, 0), NA_real_),
    owner_experience = amount(col(d, "b10"), 0, 80),
    necessity_start = yes_no(col(d, "b6d")),
    opportunity_start = yes_no(col(d, "b6b")),
    own_funds_start = one_of(col(d, "b8"), 1, valid = 1:7),
    had_contract_job = yes_no(col(d, "b18")),
    has_contract_job = yes_no(col(d, "b17")),
    workers = sc2,
    one_person = ifelse(is.na(sc2), NA_real_, 100 * (sc2 == 1)),
    five_plus = ifelse(is.na(sc2), NA_real_, 100 * (sc2 >= 5)),
    unpaid_workers = { v <- amount(col(d, "l1b"), 0, 1000); ifelse(is.na(v), NA_real_, 100 * (v > 0)) },
    family_workers = { v <- amount(col(d, "l2"), 0, 1000); ifelse(is.na(v), NA_real_, 100 * (v > 0)) },
    home_based = one_of(col(d, "c1a"), 1, valid = 1:4),
    fixed_premises = one_of(col(d, "c1a"), 2, valid = 1:4),
    temporary_stall = one_of(col(d, "c1a"), 3, valid = 1:4),
    mobile_hawker = one_of(col(d, "c1a"), 4, valid = 1:4),
    activity_making = one_of(col(d, "a41a"), 1, valid = 1:3),
    activity_reselling = one_of(col(d, "a41a"), 2, valid = 1:3),
    activity_services = one_of(col(d, "a41a"), 3, valid = 1:3),
    months_open = amount(col(d, "d9"), 1, 12),
    hours_open = amount(col(d, "d10"), 1, 24),
    written_records = yes_no(col(d, "ir4")),
    separate_accounts = yes_no(col(d, "k3")),
    written_budget = yes_no(col(d, "ir6")),
    sales_target = yes_no(col(d, "ir7")),
    profit_last_month = one_of(col(d, "n7"), 1, valid = 1:3),
    uses_machinery = yes_no(col(d, "n3")),
    uses_vehicles = yes_no(col(d, "n4")),
    bank_account = yes_no(col(d, "k10")),
    mobile_money = yes_no(col(d, "k11a")),
    mm_pay_suppliers = yes_no(col(d, "k11b"), k11a == 1 & !is.na(k11a)),
    mm_save = yes_no(col(d, "k11c"), k11a == 1 & !is.na(k11a)),
    mm_pay_bills = yes_no(col(d, "k11d"), k11a == 1 & !is.na(k11a)),
    mm_receive_payments = yes_no(col(d, "k11e"), k11a == 1 & !is.na(k11a)),
    mm_pay_loans = yes_no(col(d, "k11f"), k11a == 1 & !is.na(k11a)),
    mm_pay_workers = yes_no(col(d, "k11g"), k11a == 1 & !is.na(k11a)),
    has_loan = yes_no(col(d, "k12")),
    applied_loan = yes_no(col(d, "k17")),
    why_no_need = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 1), NA_real_),
    why_complex = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 2), NA_real_),
    why_rates = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 3), NA_real_),
    why_guarantee = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 4), NA_real_),
    why_not_registered = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 5), NA_real_),
    why_other = ifelse(non_applicant & k18 %in% 1:6, 100 * (k18 == 6), NA_real_),
    no_loan_needed = ifelse(answered_k, 100 * (k17 == 2 & k18 %in% 1), NA_real_),
    loan_terms_deterred = ifelse(answered_k, 100 * (k17 == 2 & k18 %in% 2:4), NA_real_),
    daytoday_banks = yes_no(col(d, "k4d")),
    daytoday_microfinance = yes_no(col(d, "k4c")),
    daytoday_moneylenders = yes_no(col(d, "k4b")),
    daytoday_friends = yes_no(col(d, "k4e")),
    inputs_on_credit = yes_no(col(d, "k3b")),
    sold_on_credit = yes_no(col(d, "k5")),
    bought_equipment = yes_no(col(d, "k6")),
    needs_electricity = yes_no(col(d, "c31")),
    grid_connected = yes_no(col(d, "c31a"), c31 == 1 & !is.na(c31)),
    pays_electricity = yes_no(col(d, "c31b"), c31a == 1 & !is.na(c31a)),
    outage_last_month = yes_no(col(d, "c32"), c31a == 1 & !is.na(c31a)),
    uses_water = yes_no(col(d, "c38")),
    water_short_last_month = yes_no(col(d, "c39"), c38 == 1 & !is.na(c38)),
    cellphone = yes_no(col(d, "c42c")),
    computer = yes_no(col(d, "c42a")),
    registered_main_agency = yes_no(col(d, "sc3a")),
    why_unreg_cost_time = yes_no(col(d, "r2a")),
    why_unreg_taxes = yes_no(col(d, "r2b")),
    why_unreg_inspections = yes_no(col(d, "r2c")),
    why_unreg_bribes = yes_no(col(d, "r2d")),
    why_unreg_no_benefit = yes_no(col(d, "r2e")),
    why_unreg_no_info = yes_no(col(d, "r2f")),
    benefit_finance = yes_no(col(d, "r6a")),
    benefit_inputs_services = yes_no(col(d, "r6b")),
    benefit_fewer_bribes = yes_no(col(d, "r6c")),
    benefit_customers = yes_no(col(d, "r6d")),
    prices_lower = one_of(col(d, "r10"), 1, valid = 1:3),
    bribes_to_operate = yes_no(col(d, "r5"))
  )
  stopifnot(identical(names(out), INFORMAL_INDICATORS$indicator))
  out
}

# --- design ------------------------------------------------------------------

#' Survey weights and design variables of every interview
#'
#' @param d Raw interviews
#' @return Data frame: survey, city, weight, weight_name, stratum, psu
#' @export
informal_design <- function(d) {
  wweak <- num(col(d, "wweak")); wmedian <- num(col(d, "wmedian"))
  survey <- as.character(col(d, "country"))
  city <- as.character(col(d, "cityx"))
  cl <- as.character(col(d, "id_cluster")); sq <- as.character(col(d, "id_square"))
  blank <- function(x) is.na(x) | trimws(x) %in% c("", "nan", "NA")
  psu <- ifelse(!blank(cl), paste0("c", cl), ifelse(!blank(sq), paste0("s", sq), NA_character_))
  # no cluster or block identifier at all (Zimbabwe 2017): each interview its own unit
  psu[is.na(psu)] <- paste0("i", seq_len(nrow(d)))[is.na(psu)]
  data.frame(
    survey = survey, city = city,
    weight = ifelse(!is.na(wweak), wweak, wmedian),
    weight_name = ifelse(!is.na(wweak), "wweak", ifelse(!is.na(wmedian), "wmedian", NA_character_)),
    stratum = paste(survey, city, as.character(col(d, "strata")), sep = "|"),
    psu = paste(survey, city, psu, sep = "|"),
    stringsAsFactors = FALSE
  )
}

#' Survey-weighted estimate with a design-based standard error
#'
#' The estimate is the weighted mean over the interviews that answered. Its
#' variance is the Taylor linearisation of a ratio: each interview contributes
#' w (y - estimate) / sum(w), contributions are summed within clusters, and the
#' cluster totals vary within strata (with n_h / (n_h - 1) for a stratum's n_h
#' clusters; a stratum with one cluster adds nothing). This is what survey
#' software computes with strata, clusters and weights (with replacement).
#'
#' @param y Values (NA = did not answer)
#' @param w Weights
#' @param stratum Stratum of each interview
#' @param psu Cluster of each interview
#' @return list(est, se, n, n_eff)
#' @export
design_estimate <- function(y, w, stratum, psu) {
  ok <- !is.na(y) & !is.na(w) & w > 0
  n <- sum(ok)
  if (n == 0) return(list(est = NA_real_, se = NA_real_, n = 0L, n_eff = 0))
  y <- y[ok]; w <- w[ok]; stratum <- stratum[ok]; psu <- psu[ok]
  W <- sum(w)
  est <- sum(w * y) / W
  z <- w * (y - est) / W
  tot <- rowsum(z, paste(stratum, psu, sep = "\r"))[, 1]
  h <- sub("\r.*$", "", names(tot))
  var <- 0
  for (s in unique(h)) {
    t <- tot[h == s]
    k <- length(t)
    if (k > 1) var <- var + k / (k - 1) * sum((t - mean(t))^2)
  }
  list(est = est, se = sqrt(var), n = n, n_eff = W^2 / sum(w^2))
}

#' Whether a figure may be published, and its flag
#'
#' @param n Businesses that answered
#' @param n_eff Effective sample size
#' @return "suppressed", "low precision" or "ok"
#' @export
informal_status <- function(n, n_eff) {
  ifelse(n < INFORMAL_MIN_N | n_eff < INFORMAL_MIN_NEFF, "suppressed",
         ifelse(n_eff < INFORMAL_LOW_NEFF, "low precision", "ok"))
}

#' Every indicator, for every survey and city, overall and by group
#'
#' @param ind Indicators (informal_frame())
#' @param des Design (informal_design())
#' @param groups Named list of grouping vectors (one value per interview), for
#'   breakdowns; "all" is always included
#' @return Long data frame: survey, city, group_type, group, indicator, est, se,
#'   ci_lo, ci_hi, n, n_eff, status. Suppressed figures keep their counts and
#'   have est, se and the interval blank.
#' @export
informal_estimates <- function(ind, des, groups = list()) {
  groups <- c(list(all = rep("All businesses", nrow(ind))), groups)
  meta <- INFORMAL_INDICATORS
  rows <- list()
  for (gt in names(groups)) {
    g <- as.character(groups[[gt]])
    for (geo in c("city", "survey")) {
      place <- if (geo == "city") des$city else rep(ALL_CITIES, nrow(des))
      key <- paste(des$survey, place, g, sep = "\r")
      key[is.na(g)] <- NA
      idx <- split(seq_len(nrow(ind)), key)
      for (k in names(idx)) {
        i <- idx[[k]]
        parts <- strsplit(k, "\r", fixed = TRUE)[[1]]
        for (j in seq_len(nrow(meta))) {
          v <- meta$indicator[j]
          y <- ind[[v]][i]
          if (all(is.na(y))) next
          r <- design_estimate(y, des$weight[i], des$stratum[i], des$psu[i])
          if (meta$stat[j] == "median") {
            r$est <- weighted_median(y, des$weight[i]); r$se <- NA_real_
          }
          rows[[length(rows) + 1]] <- list(
            survey = parts[1], city = parts[2], group_type = gt, group = parts[3],
            indicator = v, est = r$est, se = r$se, n = r$n, n_eff = r$n_eff
          )
        }
      }
    }
  }
  out <- do.call(rbind.data.frame, c(rows, stringsAsFactors = FALSE))
  pct <- meta$stat[match(out$indicator, meta$indicator)] == "pct"
  out$ci_lo <- ifelse(is.na(out$se), NA_real_, out$est - 1.96 * out$se)
  out$ci_hi <- ifelse(is.na(out$se), NA_real_, out$est + 1.96 * out$se)
  out$ci_lo[pct] <- pmax(0, out$ci_lo[pct]); out$ci_hi[pct] <- pmin(100, out$ci_hi[pct])
  out$status <- informal_status(out$n, out$n_eff)
  hide <- out$status == "suppressed"
  out$est[hide] <- NA_real_; out$se[hide] <- NA_real_
  out$ci_lo[hide] <- NA_real_; out$ci_hi[hide] <- NA_real_
  out$n <- as.integer(out$n)
  out[, c("survey", "city", "group_type", "group", "indicator", "est", "se", "ci_lo", "ci_hi",
          "n", "n_eff", "status")]
}

#' Size band of a business by the people working there
#' @param workers People who worked last month
#' @return "1 person", "2 people", "3 to 4 people", "5 or more people" or NA
#' @export
size_band <- function(workers) {
  cut(workers, c(0, 1, 2, 4, Inf), right = TRUE,
      labels = c("1 person", "2 people", "3 to 4 people", "5 or more people"))
}

#' Readable survey name: "Ghana2022" becomes "Ghana 2022"
#' @param survey Survey identifiers as in the raw file
#' @return Character vector
#' @export
survey_label <- function(survey) {
  sub("^(.*?)\\s*([0-9]{4})$", "\\1 \\2", survey)
}

#' The survey's year (the year in its name)
#' @param survey Survey identifiers
#' @return Integer vector
#' @export
survey_year <- function(survey) {
  as.integer(sub("^.*([0-9]{4})$", "\\1", survey))
}

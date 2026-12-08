#!/usr/bin/env Rscript
# scripts/build_informal.R
# =============================================================================
# Builds the informal-sector tables from the World Bank's Informal Sector
# Enterprise Surveys raw database. Run on Modal, next to the raw file, which
# never leaves the private Volume:
#
#   modal run deploy/modal/wbes_build.py --step informal
#   modal volume get wbes-data build/informal/ data/processed/ --force   (the three tables)
#
# Writes only aggregates, all publishable (app/logic/informal_data.R):
#   informal_surveys.parquet    one row per survey: economy, year, cities, interviews,
#                               weight used, estimated number of informal businesses
#   informal_cities.parquet     one row per survey and city, with map coordinates
#   informal_pairs.parquet      formal and informal side by side: matched questions,
#                               same city where possible, surveys at most 2 years apart
#   informal_estimates.parquet  every indicator by survey and city (and all surveyed
#                               cities), overall and by activity, owner's gender and
#                               size band: estimate, standard error, 95% interval,
#                               respondents, effective sample, status
#
# Environment: WBES_INFORMAL_DTA (the raw .dta), WBES_INFORMAL_OUT (output folder).
# WBES_CHECK_SURVEY=1 also checks the standard errors against the survey package.
# =============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(haven)
})
options(box.path = getwd())
box::use(
  app/logic/informal_data[informal_frame, informal_design, informal_estimates, size_band,
                          survey_label, survey_year, design_estimate, ALL_CITIES,
                          informal_status],
  app/logic/informal_places[INFORMAL_CITY_COORDS, city_label],
  app/logic/wbes_data[dta_encoding, fix_mojibake],
  app/logic/formal_informal[formal_matched_values, build_pairs, CITY_TO_FORMAL_REGION]
)

src <- Sys.getenv("WBES_INFORMAL_DTA")
out_dir <- Sys.getenv("WBES_INFORMAL_OUT", "data/processed")
stopifnot(nzchar(src), file.exists(src))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

raw <- read_dta(src, encoding = dta_encoding(src))
raw <- as.data.frame(lapply(raw, function(x) fix_mojibake(if (inherits(x, "haven_labelled")) zap_labels(x) else x)))
cat(sprintf("read %d interviews x %d variables\n", nrow(raw), ncol(raw)))

des <- informal_design(raw)
ind <- informal_frame(raw)
keep <- !is.na(des$weight) & des$weight > 0
cat(sprintf("interviews with a weight: %d (dropped %d without one)\n", sum(keep), sum(!keep)))
raw <- raw[keep, , drop = FALSE]; des <- des[keep, , drop = FALSE]; ind <- ind[keep, , drop = FALSE]

# Breakdowns
activity <- c("1" = "Makes goods", "2" = "Resells goods", "3" = "Provides services")[
  as.character(suppressWarnings(as.integer(raw$a41a)))]
gender <- ifelse(ind$female_owner == 100, "Woman owner", ifelse(ind$female_owner == 0, "Man owner", NA))
groups <- list(activity = unname(activity), owner_gender = gender,
               size_band = as.character(size_band(ind$workers)))

est <- informal_estimates(ind, des, groups)
cat(sprintf("estimates: %d (published %d, low precision %d, suppressed %d)\n", nrow(est),
            sum(est$status != "suppressed"), sum(est$status == "low precision"),
            sum(est$status == "suppressed")))

# Surveys and cities
iso <- tapply(as.character(raw$country_abr), des$survey, function(x) x[1])
surveys <- do.call(rbind, lapply(split(seq_len(nrow(des)), des$survey), function(i) {
  s <- des$survey[i[1]]
  years <- suppressWarnings(as.integer(as.character(raw$a14y[i])))
  years <- sort(unique(years[!is.na(years)]))
  data.frame(
    survey = s, survey_label = survey_label(s), iso3 = iso[[s]], year = survey_year(s),
    economy = sub(" [0-9]{4}$", "", survey_label(s)),
    fieldwork = if (length(years) == 0) NA_character_ else if (length(years) == 1) as.character(years)
                else paste(min(years), "to", max(years)),
    cities = length(unique(des$city[i])), interviews = length(i),
    weight = paste(sort(unique(des$weight_name[i])), collapse = "/"),
    est_businesses = round(sum(des$weight[i])),
    clusters = !all(grepl("\\|i[0-9]+$", des$psu[i])),
    stringsAsFactors = FALSE
  )
}))
cities <- do.call(rbind, lapply(split(seq_len(nrow(des)), paste(des$survey, des$city, sep = "\r")), function(i) {
  w <- des$weight[i]
  data.frame(survey = des$survey[i[1]], city = des$city[i[1]], interviews = length(i),
             est_businesses = round(sum(w)), n_eff = sum(w)^2 / sum(w^2), stringsAsFactors = FALSE)
}))
coords <- INFORMAL_CITY_COORDS
cities <- merge(cities, coords, by = "city", all.x = TRUE)
cities$city_label <- city_label(cities$city)
missing <- cities$city[is.na(cities$lat)]
if (length(missing)) stop("cities without coordinates: ", paste(missing, collapse = ", "))

# Region and income group of each economy, from the formal tables of this build
latest <- read_parquet("data/processed/latest.parquet")
# economy names as on the formal pages (e.g. "Congo, Dem. Rep."), where the economy has a formal survey
formal_name <- latest$country[match(surveys$iso3, latest$country_code)]
surveys$economy <- ifelse(is.na(formal_name), surveys$economy, formal_name)
surveys$survey_label <- paste(surveys$economy, surveys$year)
surveys$region <- latest$region[match(surveys$iso3, latest$country_code)]
surveys$income <- latest$income[match(surveys$iso3, latest$country_code)]
rownames(surveys) <- NULL; rownames(cities) <- NULL

if (identical(Sys.getenv("WBES_CHECK_SURVEY"), "1")) {
  if (!requireNamespace("survey", quietly = TRUE)) install.packages("survey", quiet = TRUE)
  options(survey.lonely.psu = "certainty")
  for (v in c("bank_account", "female_owner", "mobile_money")) {
    s1 <- names(which.max(table(des$survey)))
    i <- des$survey == s1 & !is.na(ind[[v]])
    d <- data.frame(y = ind[[v]][i], w = des$weight[i], h = des$stratum[i], p = des$psu[i])
    dz <- survey::svydesign(ids = ~p, strata = ~h, weights = ~w, data = d, nest = TRUE)
    m <- survey::svymean(~y, dz)
    ours <- design_estimate(d$y, d$w, d$h, d$p)
    cat(sprintf("check %s %s: est %.4f vs %.4f, se %.4f vs %.4f\n", s1, v, ours$est, coef(m),
                ours$se, survey::SE(m)))
  }
}


# --- Formal and informal side by side (app/logic/formal_informal.R) ----------
# Matched questions only, the same city where the formal survey is stratified
# by it, surveys at most two years apart; aggregates only.
fdta <- Sys.getenv("WBES_FORMAL_DTA")
if (nzchar(fdta) && file.exists(fdta)) {
  cols <- c("wbcode", "year", "wt", "strata", "a2x", "size", "idstd",
            "fin15", "gend1", "fin20", "fin26", "fin22", "perf4", "fin18")
  f <- read_dta(fdta, encoding = dta_encoding(fdta), col_select = dplyr::all_of(cols))
  f <- as.data.frame(lapply(f, function(x) fix_mojibake(if (inherits(x, "haven_labelled")) zap_labels(x) else x)))
  f <- formal_matched_values(f)
  pairs <- build_pairs(est[est$group_type == "all", , drop = FALSE], surveys, f,
                       design_estimate, informal_status)
  write_parquet(pairs, file.path(out_dir, "informal_pairs.parquet"), compression = "zstd")
  cat(sprintf("side-by-side rows: %d (shown %d; too far apart %d)\n", nrow(pairs), sum(pairs$shown),
              sum(abs(pairs$years_apart) > 2)))
  missing_regions <- setdiff(CITY_TO_FORMAL_REGION$formal_region, unique(as.character(f$a2x)))
  if (length(missing_regions)) cat("formal regions not found:", paste(missing_regions, collapse = ", "), "\n")
}

write_parquet(surveys, file.path(out_dir, "informal_surveys.parquet"), compression = "zstd")
write_parquet(cities, file.path(out_dir, "informal_cities.parquet"), compression = "zstd")
write_parquet(est, file.path(out_dir, "informal_estimates.parquet"), compression = "zstd")
for (f in c("informal_surveys", "informal_cities", "informal_estimates")) {
  p <- file.path(out_dir, paste0(f, ".parquet"))
  cat(sprintf("  %-22s %8.1f KB\n", basename(p), file.size(p) / 1024))
}

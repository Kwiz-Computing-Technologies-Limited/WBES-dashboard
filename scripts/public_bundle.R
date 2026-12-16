# scripts/public_bundle.R
# =============================================================================
# The public copy's bundle: what scripts/deploy_shinyapps.R uploads to
# shinyapps.io, and what tests/testthat/test-public_memory_live.R starts to
# measure its memory, so the test measures exactly what is deployed.
#
# The bundle is assembled in a clean directory from explicit lists, so
# firm-level data cannot be shipped by accident: the raw survey file
# (data/assets.zip, *.dta) and the firm table (data/processed/processed.parquet)
# are never copied, and staging fails if either is found in it.
#
# It holds the data/public/ set (every firm's answers in cells of
# survey-weighted means, nothing left out, and the country tables rebuilt from
# those cells; app/logic/public_data.R) and the aggregate tables that are the
# same in both data modes: labels, map coordinates, World Bank API data and the
# informal sector tables. Every table is written as .rds, R's own format, from
# its .parquet file, so the app reads it without loading arrow, whose library
# alone takes about 120 MB of the 1 GB host (app/logic/data_artifacts.R reads
# .rds first).
#
# shinyapps.io does not take environment variables from deployApp(), so the
# bundle's .Renviron sets them; R reads it at start-up.
#
# Usage: source("scripts/public_bundle.R"); stage_public_bundle(dir)
# =============================================================================

# The public set from build_public_cells.R: the cells and every country table
# rebuilt from them.
PUBLIC_TABLES <- c(
  "processed_cells", "latest", "country_panel", "country_sector", "country_size",
  "country_region", "regional"
)
# Aggregate tables that are the same in both data modes (data/processed/):
# map coordinates and the informal sector tables (scripts/build_informal.R).
SHARED_TABLES <- c(
  "country_coordinates", "informal_surveys", "informal_cities", "informal_estimates",
  "informal_pairs"
)
# Labels and dimensions, and World Bank API data, already in R's format.
SHARED_RDS <- c("meta.rds", "wb_macro.rds")
APP_FILES <- c("app.R", "config.yml", "rhino.yml", "dependencies.R")
# Read by R at start-up in the bundle's directory. Besides the data mode, two
# settings of R's memory manager (see R's memory.c): R collects garbage once
# its heap passes a limit it sets above what is in use, and by default lets
# that limit run about 40% past it, which on this app is some 200 MB of
# garbage. Raising the trigger to 75% of the limit and growing it in steps of
# 5% collects sooner: about 130 MB lower peak, measured on Modal, for a little
# more time spent collecting.
BUNDLE_RENVIRON <- c(
  "WBES_DATA_MODE=aggregated",
  "R_GC_GROWFRAC=0.75",
  "R_GC_GROWINCRFRAC=0.05"
)

#' The files a public bundle needs that are missing from the working tree
#' @param root Repository root
#' @return Character vector of missing paths (empty when ready)
public_bundle_missing <- function(root = ".") {
  needed <- c(file.path("data/public", paste0(PUBLIC_TABLES, ".parquet")),
              file.path("data/processed", paste0(SHARED_TABLES, ".parquet")),
              file.path("data/processed", SHARED_RDS),
              APP_FILES, "app")
  needed[!file.exists(file.path(root, needed))]
}

#' Assemble the public bundle in a new directory
#'
#' @param stage Directory to create (must not exist)
#' @param root Repository root
#' @return The bundle's file list, relative to stage (invisibly)
stage_public_bundle <- function(stage, root = ".") {
  missing <- public_bundle_missing(root)
  if (length(missing) > 0) {
    stop("Missing for the public bundle: ", paste(missing, collapse = ", "),
         " (run scripts/build_public_cells.R for data/public/)")
  }
  if (file.exists(stage)) stop("Bundle directory already exists: ", stage)
  out <- file.path(stage, "data", "processed")
  dir.create(out, recursive = TRUE)
  file.copy(file.path(root, APP_FILES), stage)
  file.copy(file.path(root, "app"), stage, recursive = TRUE)
  # The public set goes where the app looks for its tables, as .rds.
  # Plain R vectors: arrow otherwise hands back columns that stay backed by its
  # own memory (ALTREP), and reading those from .rds loads arrow again.
  old <- options(arrow.use_altrep = FALSE)
  on.exit(options(old), add = TRUE)
  as_rds <- function(from, name) {
    table <- arrow::read_parquet(file.path(root, from, paste0(name, ".parquet")), as_data_frame = TRUE)
    saveRDS(table, file.path(out, paste0(name, ".rds")))
  }
  for (name in PUBLIC_TABLES) as_rds("data/public", name)
  for (name in SHARED_TABLES) as_rds("data/processed", name)
  file.copy(file.path(root, "data/processed", SHARED_RDS), out)
  writeLines(BUNDLE_RENVIRON, file.path(stage, ".Renviron"))

  # Refuse to ship anything firm-level.
  bundle <- list.files(stage, recursive = TRUE, all.files = TRUE)
  forbidden <- grep("(^|/)(processed\\.(parquet|rds)|assets\\.zip)$|\\.dta$", bundle, value = TRUE)
  if (length(forbidden) > 0) {
    stop("Refusing to bundle firm-level data: ", paste(forbidden, collapse = ", "))
  }
  invisible(bundle)
}

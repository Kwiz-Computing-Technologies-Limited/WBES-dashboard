#!/usr/bin/env Rscript
# scripts/deploy_shinyapps.R
# =============================================================================
# Deploy the dashboard to shinyapps.io in the public aggregated data mode.
#
# The bundle is assembled by scripts/public_bundle.R in a clean staging
# directory from explicit lists, so firm-level data cannot be uploaded by
# accident: the raw survey file (data/assets.zip, *.dta) and the firm table
# (data/processed/processed.parquet) are never copied, and staging fails if
# either is found in it. The app then runs on the data/public/ set: every
# firm's answers collapsed into cells of survey-weighted means, nothing left
# out, and every table rebuilt from those cells (app/logic/public_data.R), plus
# the informal sector tables. tests/testthat/test-public_memory_live.R starts
# the same bundle and fails if its peak memory nears the instance's 1 GB.
#
# shinyapps.io does not take environment variables from deployApp(), so the
# mode is set by a .Renviron in the bundle (read by R at app start-up).
#
# Prerequisites:
#   Rscript scripts/build_public_cells.R      # writes the data/public/ set
#   rsconnect account configured for the target (rsconnect::accounts())
#
# Usage (from project root):
#   Rscript scripts/deploy_shinyapps.R [account] [app_name]
#   defaults: kwizresearchservices  wbes-dashboard
# =============================================================================

args <- commandArgs(trailingOnly = TRUE)
account <- if (length(args) >= 1) args[[1]] else "kwizresearchservices"
app_name <- if (length(args) >= 2) args[[2]] else "wbes-dashboard"

stopifnot(file.exists("rhino.yml"))
source("scripts/public_bundle.R")
stage <- file.path(tempfile("wbes-shinyapps-"), app_name)
bundle <- stage_public_bundle(stage)
size_mb <- sum(file.size(file.path(stage, bundle))) / 1024^2
cat(sprintf("Bundle: %d files, %.1f MB -> %s/%s\n", length(bundle), size_mb, account, app_name))

rsconnect::deployApp(
  appDir = stage,
  appName = app_name,
  appTitle = "Business Environment Benchmarking",
  account = account,
  server = "shinyapps.io",
  forceUpdate = TRUE,
  launch.browser = FALSE,
  lint = FALSE
)

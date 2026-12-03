#!/usr/bin/env Rscript
# scripts/build_aggregates.R
# =============================================================================
# Rebuilds the committed country tables from the firm-level table alone.
#
# scripts/build_data.R runs the full ETL from the raw Stata file. This script
# needs only data/processed/processed.parquet (the firm rows that build
# writes) and redoes its last step: the country, panel, sector, size, region
# and regional tables, as survey-weighted means with each country at its
# latest survey (app/logic/firm_aggregates.R). Run it after changing how those
# tables are computed; the ETL uses the same functions, so both agree.
#
# Usage (from project root, needs data/processed/processed.parquet):
#   Rscript scripts/build_aggregates.R
# =============================================================================

suppressPackageStartupMessages(library(arrow))

options(box.path = getwd())
box::use(
  app/logic/firm_aggregates[build_country_tables, indicator_columns],
  app/logic/data_artifacts[fix_legacy_columns],
  app/logic/shared_filters[remove_na_columns]
)

dir <- "data/processed"
src <- file.path(dir, "processed.parquet")
if (!file.exists(src)) stop("needs ", src, " (the firm-level table from build_data.R)")

firms <- fix_legacy_columns(read_parquet(src))
tables <- build_country_tables(firms, indicator_columns(firms))

coords <- read_parquet(file.path(dir, "country_coordinates.parquet"))
tables$latest <- merge(tables$latest, coords, by = "country", all.x = TRUE)

for (name in names(tables)) {
  tbl <- if (name == "regional") tables[[name]] else remove_na_columns(tables[[name]])
  path <- file.path(dir, paste0(name, ".parquet"))
  write_parquet(tbl, path, compression = "zstd")
  cat(sprintf("  %-16s %4d rows x %2d cols  %6.1f KB\n", name, nrow(tbl), ncol(tbl),
              file.size(path) / 1024))
}

info_path <- file.path(dir, "build_info.rds")
info <- if (file.exists(info_path)) readRDS(info_path) else list()
info$aggregates_built_at <- Sys.time()
info$aggregates_builder <- "scripts/build_aggregates.R (survey-weighted, latest survey)"
saveRDS(info, info_path)

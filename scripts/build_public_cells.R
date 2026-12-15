#!/usr/bin/env Rscript
# scripts/build_public_cells.R
# =============================================================================
# Builds the PUBLIC, aggregated stand-in for the firm-level table.
#
# processed.parquet holds one row per surveyed firm. That is World Bank
# microdata and is never published or bundled into a public deploy. This script
# collapses it into cells (one per economy, survey year, region, income group,
# sector, size and ownership) and writes data/public/processed_cells.parquet.
#
# Each cell carries, for every indicator, its survey-weighted mean over the
# firms that answered (`<col>`), how many answered (`<col>__n`) and the sum of
# their survey weights (`<col>__w`). The app keeps the cells as rows
# (data_artifacts.R's aggregated_rows()) and weights each cell's mean by
# `<col>__w`, so any weighted mean it takes at cell granularity or coarser
# (country, year, region, sector, size, female ownership) equals the
# firm-level weighted mean, as in the firm-level mode, and its counts add up
# `n_firms`. Firm-level spread is gone, so the app switches off its
# significance tests in this mode.
#
# Every firm is in a cell and every answer is kept, however few firms a cell
# holds: nothing is pooled, dropped or blanked (Jean, 15 Dec 2026: show
# everything). So the public copy's means, counts and economies are those of
# the full survey data.
#
# Every other table published with the cells (latest, country_panel,
# country_sector, ...) is rebuilt from the cells and written with them to
# data/public/, so the tables and the figures the app works out from the cells
# agree. Each country is taken at its latest survey (the panel keeps every
# year), as in the firm-level tables.
#
# Medians (outage duration, outage losses, days to a water or internet
# connection) cannot be rebuilt from cell means, so the cells leave them out
# and the tables keep the firm-level medians the data/processed tables already
# publish. See app/logic/public_data.R (build_public_set()).
#
# Usage (from project root, needs data/processed/processed.parquet):
#   Rscript scripts/build_public_cells.R
# =============================================================================

suppressPackageStartupMessages(library(arrow))

SRC <- "data/processed/processed.parquet"
PUBLIC_DIR <- "data/public"
OUT <- file.path(PUBLIC_DIR, "processed_cells.parquet")

options(box.path = getwd())
box::use(
  app/logic/public_data[build_public_set],
  app/logic/data_artifacts[fix_legacy_columns]
)

stopifnot(file.exists(SRC))
firms <- fix_legacy_columns(read_parquet(SRC))

# Every table shipped with the cells is rebuilt from them (the medians, which
# the cells cannot carry, are the templates' own).
names_out <- c("latest", "country_panel", "country_sector", "country_size",
               "country_region", "regional")
templates <- lapply(setNames(names_out, names_out), function(tbl) {
  fix_legacy_columns(read_parquet(file.path("data/processed", paste0(tbl, ".parquet"))))
})
public <- build_public_set(firms, templates)
out <- public$cells
# Nothing left out: every firm is in a cell
stopifnot(public$in_cells == public$firms)

dir.create(PUBLIC_DIR, showWarnings = FALSE)
write_parquet(out, OUT)
for (tbl in names_out) {
  write_parquet(public$tables[[tbl]], file.path(PUBLIC_DIR, paste0(tbl, ".parquet")))
  cat(sprintf("  %-15s %4d of %4d rows rebuilt from cells\n", tbl, nrow(public$tables[[tbl]]),
              nrow(templates[[tbl]])))
}

cat(sprintf(
  paste0("cells: %d (%d of one firm); firms in cells: %d of %d\n",
         "wrote %s (%.1f KB)\n"),
  nrow(out), sum(out$n_firms == 1), public$in_cells, public$firms, OUT, file.size(OUT) / 1024
))

#!/usr/bin/env Rscript
# scripts/build_public_cells.R
# =============================================================================
# Builds the PUBLIC, aggregated stand-in for the firm-level table.
#
# processed.parquet holds one row per surveyed firm. That is World Bank
# microdata and is never published or bundled into a public deploy. This script
# collapses it into cells of at least MIN_CELL firms and writes
# data/public/processed_cells.parquet, which IS safe to ship.
#
# Each cell carries, for every indicator, its survey-weighted mean over the
# firms that answered (`<col>`), how many answered (`<col>__n`) and the sum of
# their survey weights (`<col>__w`). data_artifacts.R expands a cell back into
# n_firms rows with exactly `<col>__n` non-missing values, each carrying an
# equal share of `<col>__w`, so any weighted mean the app takes at cell
# granularity or coarser (country, year, region, sector, size, female
# ownership) equals the firm-level weighted mean, as in the firm-level mode.
# Firm-level spread is gone, so the app switches off its significance tests in
# this mode.
#
# Disclosure control: a cell below MIN_CELL firms is pooled with sector left
# blank; if still too small, with size blank too; then with ownership blank
# too; anything still below MIN_CELL is dropped. `pooled` records the stage
# (0 = full detail, 1 = sector withheld, 2 = + size, 3 = + ownership), so the
# app can say how many firms a sector, size or ownership breakdown leaves out.
# An indicator answered by fewer than MIN_CELL firms in a cell is blanked.
#
# Every other table published with the cells (latest, country_panel,
# country_sector, ...) is rebuilt from the cells alone and written with them
# to data/public/, so the public bundle is internally consistent: no table can
# be differenced against the cells to recover a withheld firm. Each country is
# taken at its latest survey (the panel keeps every year), as in the firm-level
# tables. See app/logic/public_data.R.
#
# Usage (from project root, needs data/processed/processed.parquet):
#   Rscript scripts/build_public_cells.R
# =============================================================================

suppressPackageStartupMessages(library(arrow))

MIN_CELL <- as.integer(Sys.getenv("WBES_MIN_CELL", "5"))
SRC <- "data/processed/processed.parquet"
PUBLIC_DIR <- "data/public"
OUT <- file.path(PUBLIC_DIR, "processed_cells.parquet")

options(box.path = getwd())
box::use(
  app/logic/public_data[pool_firms, collapse_cells, suppress_small_items, build_public_tables,
                        CELL_KEYS],
  app/logic/firm_aggregates[indicator_columns],
  app/logic/data_artifacts[fix_legacy_columns]
)

stopifnot(file.exists(SRC))
firms <- fix_legacy_columns(read_parquet(SRC))
indicators <- indicator_columns(firms)

pooled <- pool_firms(firms, MIN_CELL)
out <- collapse_cells(pooled$kept, indicators)
stopifnot(min(out$n_firms) >= MIN_CELL)

# Item-level control: a question answered by fewer than MIN_CELL firms in a
# cell is blanked, or its mean would be those few firms' own answers.
n_before <- sum(as.matrix(out[grep("__n$", names(out))]) > 0)
out <- suppress_small_items(out, MIN_CELL)
counts <- as.matrix(out[grep("__n$", names(out))])
stopifnot(all(counts == 0 | counts >= MIN_CELL))
n_blanked <- n_before - sum(counts > 0)

dir.create(PUBLIC_DIR, showWarnings = FALSE)
write_parquet(out, OUT)

# Differencing control: every table shipped with the cells is rebuilt from them.
names_out <- c("latest", "country_panel", "country_sector", "country_size",
               "country_region", "regional")
templates <- lapply(setNames(names_out, names_out), function(tbl) {
  fix_legacy_columns(read_parquet(file.path("data/processed", paste0(tbl, ".parquet"))))
})
public <- build_public_tables(out, templates)
for (tbl in names_out) {
  write_parquet(public[[tbl]], file.path(PUBLIC_DIR, paste0(tbl, ".parquet")))
  cat(sprintf("  %-15s %4d of %4d rows rebuilt from cells\n", tbl, nrow(public[[tbl]]),
              nrow(templates[[tbl]])))
}

stage_counts <- tabulate(pooled$kept$pooled + 1L, nbins = 4)
cat(sprintf(
  paste0("cells: %d (min %d firms)\nfirms kept by stage (full, -sector, -size, -ownership): %s;",
         " dropped %d of %d\nindicator values blanked (fewer than %d respondents): %d\n",
         "wrote %s (%.1f KB)\n"),
  nrow(out), min(out$n_firms), paste(stage_counts, collapse = " / "),
  nrow(pooled$dropped), nrow(firms), MIN_CELL, n_blanked, OUT, file.size(OUT) / 1024
))

# tests/testthat/test-public_bundle.R
# The public copy's bundle (scripts/public_bundle.R): what deploy_shinyapps.R
# uploads and test-public_memory_live.R measures. Its tables are written as
# .rds, so the app runs without loading arrow; these check that the .rds
# tables hold exactly what the .parquet files do, that nothing firm-level is
# bundled, and that the app reads the bundle as it reads the working tree.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_true, expect_false, expect_equal, expect_error, expect_identical,
           expect_setequal, skip_if_not, skip_if_not_installed],
  app/logic/data_artifacts[read_table, table_exists, load_precomputed]
)

bundle <- new.env()
sys.source(here::here("scripts/public_bundle.R"), envir = bundle)

# A small working tree with every file a bundle takes
fake_root <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(root, "data/public"), recursive = TRUE)
  dir.create(file.path(root, "data/processed"), recursive = TRUE)
  dir.create(file.path(root, "app/logic"), recursive = TRUE)
  writeLines("# app", file.path(root, "app/main.R"))
  for (f in bundle$APP_FILES) writeLines("# file", file.path(root, f))
  table <- data.frame(country = c("A", "B"), year = c(2020L, 2021L), value = c(1.5, NA),
                      stringsAsFactors = FALSE)
  for (t in bundle$PUBLIC_TABLES) arrow::write_parquet(table, file.path(root, "data/public", paste0(t, ".parquet")))
  for (t in bundle$SHARED_TABLES) arrow::write_parquet(table, file.path(root, "data/processed", paste0(t, ".parquet")))
  for (f in bundle$SHARED_RDS) saveRDS(list(f = f), file.path(root, "data/processed", f))
  root
}

test_that("read_table reads the .rds copy first, then the .parquet file, and both hold the same table", {
  skip_if_not_installed("arrow")
  dir <- withr::local_tempdir()
  table <- data.frame(country = c("A", "B"), n_firms = c(3L, 1L), value = c(0.25, NA))
  arrow::write_parquet(table, file.path(dir, "t.parquet"))
  from_parquet <- read_table(dir, "t")
  expect_true(table_exists(dir, "t"))
  saveRDS(from_parquet, file.path(dir, "t.rds"))
  unlink(file.path(dir, "t.parquet"))
  expect_identical(read_table(dir, "t"), from_parquet)
  expect_equal(as.data.frame(from_parquet), table)
  expect_false(table_exists(dir, "none"))
  expect_equal(read_table(dir, "none"), NULL)
})

test_that("a bundle holds every public and shared table as .rds, the same as its .parquet, and the mode", {
  skip_if_not_installed("arrow")
  root <- fake_root()
  stage <- file.path(withr::local_tempdir(), "app")
  files <- bundle$stage_public_bundle(stage, root = root)
  tables <- c(bundle$PUBLIC_TABLES, bundle$SHARED_TABLES)
  expect_setequal(grep("^data/", files, value = TRUE),
                  c(file.path("data/processed", c(paste0(tables, ".rds"), bundle$SHARED_RDS))))
  for (t in tables) {
    src <- if (t %in% bundle$PUBLIC_TABLES) "data/public" else "data/processed"
    expect_identical(readRDS(file.path(stage, "data/processed", paste0(t, ".rds"))),
                     arrow::read_parquet(file.path(root, src, paste0(t, ".parquet"))), info = t)
  }
  expect_true("WBES_DATA_MODE=aggregated" %in% readLines(file.path(stage, ".Renviron")))
  expect_true(all(c(bundle$APP_FILES, "app/main.R") %in% files))
  # no parquet: the app never needs arrow to read the bundle
  expect_false(any(grepl("[.]parquet$", files)))
  # and the .rds tables hold plain R vectors, so reading them does not load arrow
  skip_if_not_installed("processx")
  out <- processx::run("Rscript", c("-e", paste(
    "invisible(lapply(list.files('data/processed', '[.]rds$', full.names = TRUE), readRDS));",
    "cat('arrow loaded:', isNamespaceLoaded('arrow'), '\\n')"
  )), wd = stage, error_on_status = FALSE)
  expect_true(grepl("arrow loaded: FALSE", out$stdout, fixed = TRUE), info = out$stderr)
})

test_that("a bundle is refused when a table is missing or firm-level data would go in", {
  skip_if_not_installed("arrow")
  root <- fake_root()
  unlink(file.path(root, "data/public/processed_cells.parquet"))
  expect_error(bundle$stage_public_bundle(file.path(withr::local_tempdir(), "a"), root = root),
               "processed_cells")
  root <- fake_root()
  file.copy(file.path(root, "data/public/latest.parquet"), file.path(root, "app/logic/processed.parquet"))
  expect_error(bundle$stage_public_bundle(file.path(withr::local_tempdir(), "b"), root = root),
               "Refusing to bundle firm-level data")
})

test_that("the app reads the real bundle as it reads the public set, without loading arrow", {
  skip_if_not(length(bundle$public_bundle_missing(here::here())) == 0,
              "public set not built (scripts/build_public_cells.R; the Modal tests step builds it)")
  skip_if_not_installed("processx")
  stage <- file.path(withr::local_tempdir(), "wbes-dashboard")
  bundle$stage_public_bundle(stage, root = here::here())

  withr::local_envvar(WBES_DATA_MODE = "aggregated")
  from_tree <- load_precomputed(here::here("data"))
  from_bundle <- load_precomputed(file.path(stage, "data"))
  expect_identical(from_bundle$firm_data_mode, "aggregated")
  expect_setequal(names(from_bundle), names(from_tree))
  for (el in names(from_tree)) expect_identical(from_bundle[[el]], from_tree[[el]], info = el)
  expect_true(all(c("informal_estimates", "informal_pairs") %in% names(from_bundle)))

  # the whole app, loaded in the bundle as shinyapps.io loads it
  out <- processx::run("Rscript", c("-e", paste(
    "options(box.path = getwd()); box::use(app/main);",
    "cat('arrow loaded:', isNamespaceLoaded('arrow'), '\\n')"
  )), wd = stage, env = c("current", WBES_DATA_MODE = "aggregated"), error_on_status = FALSE)
  expect_equal(out$status, 0, info = utils::tail(strsplit(out$stderr, "\n")[[1]], 5))
  expect_true(grepl("arrow loaded: FALSE", out$stdout, fixed = TRUE), info = out$stdout)
})

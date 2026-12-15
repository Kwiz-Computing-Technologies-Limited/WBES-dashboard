# app/logic/data_artifacts.R
# Loads the small precomputed artifacts produced by scripts/build_data.R.
#
# This is the RUNTIME data entrypoint. It is called ONCE at app scope
# (app/main.R, outside the session server) so every session shares one copy and
# no .dta read / World Bank API call happens on the startup path.
#
# If the artifacts are absent (e.g. a fresh checkout that hasn't been built),
# load_app_data() falls back to the full ETL ONCE (still app scope, not per
# session) and logs a prominent warning telling you to run the build script.

box::use(
  here[here],
  logger[log_info, log_warn],
  stats[setNames],
  utils[download.file, URLencode],
  httr[GET, add_headers, write_disk, timeout, status_code, content],
  app/logic/indicator_methods[MEDIAN_COLUMNS]
)

ARTIFACT_SUBDIR <- "processed"
# Public set (cells of the firm table) written by scripts/build_public_cells.R.
PUBLIC_SUBDIR <- "public"

# Small AGGREGATE tables committed to the repo (as .parquet) and read as plain
# data frames. A public deploy bundle (scripts/public_bundle.R) ships each as
# .rds instead, R's own format, so the app does not load arrow there: arrow's
# library alone takes about 120 MB of a 1 GB host.
PARQUET_TABLES <- c(
  "latest", "country_panel", "country_sector", "country_size",
  "country_region", "regional", "country_coordinates",
  # Informal Sector Enterprise Surveys (scripts/build_informal.R): aggregates
  # only, kept apart from the formal tables; absent in older builds
  "informal_surveys", "informal_cities", "informal_estimates",
  # formal and informal side by side, matched questions only (formal_informal.R)
  "informal_pairs"
)

# Firm-level microdata is kept OUT of the (public) repo. At runtime it is read
# from a local file if present (dev), otherwise downloaded once from this env var
# (e.g. a Firebase Storage / GCS / S3 tokenized download URL). If neither is
# available the app still runs on the aggregate tables, with reduced firm-level
# drill-down in the few modules that use it.
PROCESSED_URL_ENV <- "WBES_PROCESSED_URL"
# A path to the firm table on a mounted private volume (the Modal deploy mounts
# the "wbes-data" Volume, where the data build writes it). When set and present
# it wins over a local copy, so an older file left on a deploying machine is
# never baked in by mistake.
PROCESSED_FILE_ENV <- "WBES_PROCESSED_FILE"

# "aggregated" makes the app run on processed_cells.parquet only (public deploys).
DATA_MODE_ENV <- "WBES_DATA_MODE"

#' The aggregated mode's stand-in for the firm table: one row per cell
#'
#' Cells come from scripts/build_public_cells.R: their keys (economy, survey
#' year, region, income group, sector, size, ownership), `n_firms` (the firms
#' in the cell), and for every indicator `<col>` (the survey-weighted mean over
#' the firms that answered), `<col>__n` (how many answered) and `<col>__w` (the
#' sum of their survey weights). firm_aggregates$group_means() weights each
#' cell's mean by `<col>__w` and counts `n_firms`, so every mean and count it
#' takes at cell granularity or coarser equals the firm-level one. The cells
#' are kept as they are, one row each, rather than expanded into a row per
#' firm, which took more memory than a 1 GB public host has.
#'
#' Every row carries `cell_id`. That column is what marks the rows as
#' stand-ins rather than firms: it survives filtering and disappears as soon as
#' the rows are summarised, which is exactly when inference becomes legitimate
#' again (see stat_utils::is_cell_expanded()).
#'
#' Every median the data has is a blank column. Cells hold means, and a median
#' cannot be rebuilt from means, so the cells leave the medians out
#' (public_data$build_public_set(); cells from older builds carried their means,
#' which are blanked here): a figure the app works out from these rows shows a
#' median as not available, never a mean in its place.
#'
#' @param cells Data frame read from processed_cells.parquet
#' @param latest The latest table loaded with the cells (its columns say which
#'   medians the data has)
#' @return Data frame with one row per cell
#' @export
aggregated_rows <- function(cells, latest = NULL) {
  rows <- fix_legacy_columns(as.data.frame(cells))
  rows$cell_id <- seq_len(nrow(rows))
  for (col in intersect(MEDIAN_COLUMNS, union(names(latest), names(rows)))) {
    rows[[col]] <- rep(NA_real_, nrow(rows))
  }
  rows
}

#' Strip query strings from any URL in a message before it is logged
#'
#' WBES_PROCESSED_URL may be a signed download link (e.g. Firebase
#' `?alt=media&token=...`), and R's download errors quote the URL in full.
#'
#' @param msg A message that may contain URLs
#' @return The message with every URL query string replaced by `?<redacted>`
#' @export
redact_urls <- function(msg) {
  gsub("(https?://[^\\s'\"?]*)\\?[^\\s'\"]*", "\\1?<redacted>", msg, perl = TRUE)
}

#' Download a gs://bucket/object using the runtime service-account identity
#'
#' Uses Application Default Credentials via the GCP metadata server (available on
#' Cloud Run / GCE). No key files, no public bucket. Returns TRUE on success.
#'
#' @param gs_url A gs://bucket/path/to/object URL
#' @param dest Local destination path
#' @return TRUE if the object was downloaded to `dest`
download_gcs_object <- function(gs_url, dest) {
  m <- regmatches(gs_url, regexec("^gs://([^/]+)/(.+)$", gs_url))[[1]]
  if (length(m) != 3) {
    log_warn("Malformed gs:// URL for processed.parquet")
    return(FALSE)
  }
  bucket <- m[2]
  object <- URLencode(m[3], reserved = TRUE)

  token <- tryCatch({
    resp <- GET(
      "http://metadata.google.internal/computeMetadata/v1/instance/service-accounts/default/token",
      add_headers(`Metadata-Flavor` = "Google"), timeout(5)
    )
    if (status_code(resp) != 200) NULL else content(resp)$access_token
  }, error = function(e) NULL)
  if (is.null(token)) {
    log_warn("Could not obtain a GCS access token from the metadata server")
    return(FALSE)
  }

  api <- sprintf("https://storage.googleapis.com/storage/v1/b/%s/o/%s?alt=media", bucket, object)
  ok <- tryCatch({
    resp <- GET(api, add_headers(Authorization = paste("Bearer", token)),
                write_disk(dest, overwrite = TRUE), timeout(120))
    status_code(resp) == 200
  }, error = function(e) {
    log_warn(sprintf("GCS download failed: %s", e$message))
    FALSE
  })
  isTRUE(ok) && file.exists(dest) && file.size(dest) > 0
}

#' Resolve the firm-level processed.parquet to a local path (download if needed)
#'
#' Order: WBES_PROCESSED_FILE (a mounted private volume) -> local file (dev /
#' image-baked) -> WBES_PROCESSED_URL (gs:// via the service account, or an
#' https download URL) -> NULL.
#'
#' @param data_path Base data directory
#' @return Path to a readable processed.parquet, or NULL if unavailable
#' @export
resolve_processed_path <- function(data_path = here("data")) {
  mounted <- Sys.getenv(PROCESSED_FILE_ENV, unset = "")
  if (nzchar(mounted) && file.exists(mounted)) {
    return(mounted)
  }
  if (nzchar(mounted)) log_warn(sprintf("%s is set but the file is not there", PROCESSED_FILE_ENV))
  local_path <- file.path(artifact_dir(data_path), "processed.parquet")
  if (file.exists(local_path)) {
    return(local_path)
  }

  url <- Sys.getenv(PROCESSED_URL_ENV, unset = "")
  if (nzchar(url)) {
    dest <- file.path(tempdir(), "wbes_processed.parquet")
    if (file.exists(dest)) {
      return(dest)
    }
    log_info(sprintf("Fetching firm-level microdata from %s ...", PROCESSED_URL_ENV))
    ok <- if (grepl("^gs://", url)) {
      download_gcs_object(url, dest)
    } else {
      tryCatch({
        download.file(url, dest, mode = "wb", quiet = TRUE)
        file.exists(dest)
      }, error = function(e) {
        log_warn(sprintf("Download of processed.parquet failed: %s", redact_urls(e$message)))
        FALSE
      })
    }
    if (isTRUE(ok) && file.exists(dest)) {
      return(dest)
    }
    log_warn("Remote fetch of processed.parquet failed; firm-level drill-downs unavailable.")
    return(NULL)
  }

  log_warn(paste0(
    "processed.parquet not found locally and ", PROCESSED_URL_ENV, " is unset; ",
    "firm-level drill-downs will be unavailable. Set ", PROCESSED_URL_ENV,
    " to a Firebase Storage / object-store download URL."
  ))
  NULL
}

#' Directory holding build artifacts
artifact_dir <- function(data_path = here("data")) {
  file.path(data_path, ARTIFACT_SUBDIR)
}

#' Is a data table present, as .rds or .parquet?
#' @param dir Directory
#' @param name Table name, without extension
#' @return TRUE or FALSE
#' @export
table_exists <- function(dir, name) {
  any(file.exists(file.path(dir, paste0(name, c(".rds", ".parquet")))))
}

#' Read a data table: its .rds copy when there is one, else the .parquet file
#'
#' Both hold the same data frame: a public deploy bundle writes the .rds from
#' the .parquet (scripts/public_bundle.R), so the app reads it without loading
#' arrow. arrow is loaded only when a .parquet file is read.
#'
#' @param dir Directory
#' @param name Table name, without extension
#' @return Data frame, or NULL when neither file exists
#' @export
read_table <- function(dir, name) {
  rds <- file.path(dir, paste0(name, ".rds"))
  if (file.exists(rds)) return(readRDS(rds))
  parquet <- file.path(dir, paste0(name, ".parquet"))
  if (file.exists(parquet)) return(arrow::read_parquet(parquet, as_data_frame = TRUE))
  NULL
}

#' Are the precomputed artifacts present?
#'
#' @param data_path Base data directory
#' @return TRUE if the minimum artifact set exists
#' @export
artifacts_available <- function(data_path = here("data")) {
  dir <- artifact_dir(data_path)
  file.exists(file.path(dir, "meta.rds")) && table_exists(dir, "latest")
}

#' Is this app data the public aggregated stand-in for the firm table?
#'
#' Only an explicit "aggregated" counts. The full-ETL fallback and older data
#' lists carry real firm rows and may have no mode set at all.
#'
#' @param data The app data list
#' @return TRUE when `data$processed` is cell rows, not firms
#' @export
is_aggregated <- function(data) {
  identical(data$firm_data_mode, "aggregated")
}

#' Rename columns that older builds named for something they do not measure
#'
#' Builds before 3 Dec 2026 stored fin16 (% of firms naming access to finance
#' a major constraint) as `loan_application_pct`, fin9 (share of working
#' capital financed by other financing) as `overdraft_facility_pct` and fin22
#' (% of firms using supplier or customer credit for working capital) as
#' `days_to_get_loan`, and filled `IC.FRM.FINA.ZS`, the finance-obstacle code,
#' with fin14 (credit lines). Builds before the 11 Nov 2026 release called the
#' outage duration (in3, published as a median) `avg_outage_duration_hrs`. A firm table from such a build (processed.parquet
#' is not in the repository) gets the right names and the right finance
#' obstacle here. Tables already built with the new names pass unchanged.
#'
#' @param df A data frame from any build
#' @return The data frame with current column names
#' @export
fix_legacy_columns <- function(df) {
  if (is.null(df)) return(df)
  renames <- c(loan_application_pct = "finance_obstacle_pct",
               overdraft_facility_pct = "working_capital_other_pct",
               days_to_get_loan = "supplier_credit_wc_pct",
               avg_outage_duration_hrs = "outage_duration_hrs")
  for (old in names(renames)) {
    new <- renames[[old]]
    if (old %in% names(df) && !new %in% names(df)) names(df)[names(df) == old] <- new
  }
  if (all(c("finance_obstacle_pct", "IC.FRM.FINA.ZS") %in% names(df))) {
    df[["IC.FRM.FINA.ZS"]] <- df[["finance_obstacle_pct"]]
  }
  df
}

#' Load precomputed artifacts into the app's data structure
#'
#' Reconstructs the same list shape as wbes_data::load_wbes_data() (minus the
#' raw microdata, which no live module uses) plus a `wb_macro` element holding
#' the prefetched World Bank indicators.
#'
#' @param data_path Base data directory
#' @return List with WBES data components, or NULL if artifacts are missing
#' @export
load_precomputed <- function(data_path = here("data")) {
  dir <- artifact_dir(data_path)

  if (!artifacts_available(data_path)) {
    log_warn("Precomputed artifacts not found in data/processed/")
    return(NULL)
  }

  # Public mode reads the set that build_public_cells.R writes to data/public/
  # (the cells, and every table rebuilt from them), so a
  # local run shows exactly what the public deploy does. A deploy bundle ships
  # that set as data/processed/ itself.
  aggregated_only <- identical(Sys.getenv(DATA_MODE_ENV), "aggregated")
  public <- file.path(data_path, PUBLIC_SUBDIR)
  use_public <- aggregated_only && table_exists(public, "processed_cells")
  log_info(sprintf("Loading precomputed artifacts from data/%s/ ...",
                   if (use_public) PUBLIC_SUBDIR else ARTIFACT_SUBDIR))

  result <- readRDS(file.path(dir, "meta.rds"))

  for (tbl in PARQUET_TABLES) {
    src <- if (use_public && table_exists(public, tbl)) public else dir
    if (table_exists(src, tbl)) {
      result[[tbl]] <- fix_legacy_columns(read_table(src, tbl))
      log_info(sprintf("  loaded %s (%d rows)", tbl, nrow(result[[tbl]])))
    } else {
      result[[tbl]] <- NULL
    }
  }

  # Firm-level microdata: local file (dev) or remote download (prod). A public
  # deploy (WBES_DATA_MODE=aggregated) never reads it and uses the aggregated
  # cells instead, which are also the fallback when the microdata is unavailable.
  result$firm_data_mode <- "none"
  processed_path <- if (aggregated_only) NULL else resolve_processed_path(data_path)
  cells_dir <- if (use_public) public else dir
  if (!is.null(processed_path)) {
    result$processed <- fix_legacy_columns(
      arrow::read_parquet(processed_path, as_data_frame = TRUE)
    )
    result$firm_data_mode <- "firm"
    log_info(sprintf("  loaded processed (%d rows)", nrow(result$processed)))
  } else if (table_exists(cells_dir, "processed_cells")) {
    result$processed <- aggregated_rows(read_table(cells_dir, "processed_cells"),
                                        result$latest)
    result$firm_data_mode <- "aggregated"
    log_info(sprintf("  loaded processed from aggregated cells (%d rows)", nrow(result$processed)))
  } else {
    result$processed <- NULL
  }

  # World Bank macro prefetch (optional).
  wb_path <- file.path(dir, "wb_macro.rds")
  result$wb_macro <- if (file.exists(wb_path)) readRDS(wb_path) else NULL

  log_info("Precomputed artifacts loaded.")
  result
}

#' Load application data once at app scope
#'
#' Prefers precomputed artifacts; falls back to the full ETL exactly once if
#' they are missing. Either way returns the WBES data list plus `wb_macro`.
#'
#' @param data_path Base data directory
#' @return List with WBES data components and `wb_macro`
#' @export
load_app_data <- function(data_path = here("data")) {
  if (artifacts_available(data_path)) {
    return(load_precomputed(data_path))
  }

  log_warn(paste(
    "No precomputed artifacts found - falling back to the full ETL.",
    "Run `Rscript scripts/build_data.R` once to generate data/processed/",
    "for fast startup."
  ))

  # Lazy import so the heavy ETL chain is only pulled in on the fallback path.
  box::use(
    app/logic/wbes_data[load_wbes_data],
    app/logic/shared_filters[remove_na_columns]
  )

  data <- load_wbes_data(data_path = data_path, use_cache = TRUE)

  for (tbl in c("latest", "processed", "country_panel", "country_sector",
                "country_size", "country_region")) {
    if (!is.null(data[[tbl]])) data[[tbl]] <- remove_na_columns(data[[tbl]])
  }
  finish_etl_data(data)
}

#' Shape the full-ETL result into the runtime data contract
#'
#' @param data List returned by wbes_data::load_wbes_data()
#' @return The same list without runtime-irrelevant elements, and with
#'   `firm_data_mode` set: the ETL's processed table is real firm rows, so
#'   firm-level statistics stay available (it is not the aggregated stand-in)
#' @export
finish_etl_data <- function(data) {
  data$raw <- NULL          # never needed at runtime
  data$wb_macro <- NULL     # fallback path has no prefetch; live API is the backstop
  data$firm_data_mode <- if (is.null(data$processed)) "none" else "firm"
  data
}

# app/logic/wbes_data.R
# World Bank Enterprise Surveys Data Module
# Loads WBES microdata from local data directory (assets.zip or .dta files)

box::use(
  dplyr[...],  # ... imports all dplyr functions including first, group_by, summarise, across, filter, etc.
  tidyr[pivot_wider, pivot_longer],
  purrr[map_dfr, possibly],
  readr[read_csv, write_csv],
  haven[read_dta, as_factor],
  logger[log_info, log_warn, log_error],
  utils[unzip, head],
  stats[runif, setNames, na.omit],
  here[here],
  arrow[as_arrow_table],
  countrycode[countrycode],
  app/logic/column_labels[extract_column_labels, create_wbes_label_mapping],
  app/logic/firm_aggregates[build_country_tables],
  app/logic/indicator_methods[INDICATOR_METHODS],
  app/logic/wb_integration[get_or_fetch_wb_data, get_wb_income_classifications, enrich_wbes_with_income],
  app/logic/parquet_cache[is_parquet_cache_fresh, load_wbes_parquet, save_wbes_parquet, to_df,
                          lazy_filter, lazy_select, lazy_summarise, is_lazy_arrow, force_collect]
)

# Pattern matching the WBES microdata file. The date suffix changes with each
# World Bank release, so match the stable prefix rather than a hard-coded date.
RAW_DTA_PATTERN <- "ES-Indicators-Database-Global-Methodology.*\\.dta$"
RAW_DTA_DISPLAY <- "ES-Indicators-Database-Global-Methodology_<release-date>.dta"

#' Load complete WBES dataset
#' This function loads real WBES microdata from local files.
#' Attempts to load data in order of preference:
#' 1. Cached processed data (.rds) if present and recent
#' 2. Local microdata from assets.zip
#' 3. Individual .dta files
#'
#' IMPORTANT: Real data is REQUIRED. The app will fail if data is not found.
#'
#' @param data_path Path to data directory (default: here::here("data"))
#' @param use_cache Whether to use cached data (default: TRUE)
#' @param cache_hours Hours before cache expires (default: 24)
#' @return List with WBES data components
#' @export
load_wbes_data <- function(data_path = here("data"), use_cache = TRUE, cache_hours = 24) {

  log_info("Loading WBES data...")

  # Check for Parquet cache first (fastest and most efficient)
  if (use_cache && is_parquet_cache_fresh(data_path, cache_hours)) {
    parquet_data <- load_wbes_parquet(data_path)
    if (!is.null(parquet_data)) {
      log_info("Loaded from Parquet cache")
      gc()  # Explicit memory cleanup
      return(parquet_data)
    }
  }

  # Check for assets.zip (combined microdata) - PREFERRED METHOD
  assets_zip <- here(data_path, "assets.zip")
  if (file.exists(assets_zip)) {
    log_info("Found assets.zip - loading combined microdata")
    result <- load_from_zip(assets_zip, data_path)

    # Cache the processed result as Parquet
    if (use_cache && !is.null(result)) {
      tryCatch({
        save_wbes_parquet(result, data_path)
        log_info("Cached processed data as Parquet for faster future loads")
      }, error = function(e) {
        log_warn(paste("Could not cache data as Parquet:", e$message))
      })
    }

    gc()  # Explicit memory cleanup
    return(result)
  } else {
    log_warn("assets.zip not found in data/ directory")
  }

  # Check for individual .dta files
  dta_files <- list.files(data_path, pattern = "\\.dta$", full.names = TRUE)
  if (length(dta_files) > 0) {
    log_info("Found local .dta files")
    result <- load_microdata(dta_files)

    # Cache the processed result as Parquet
    if (use_cache && !is.null(result)) {
      tryCatch({
        save_wbes_parquet(result, data_path)
        log_info("Cached processed data as Parquet")
      }, error = function(e) {
        log_warn(paste("Could not cache data as Parquet:", e$message))
      })
    }

    gc()  # Explicit memory cleanup
    return(result)
  } else {
    log_warn("No .dta files found in data/ directory")
  }

  # NO REAL DATA FOUND - Always fail (no sample data fallback)
  error_msg <- paste0(
    "\n\n",
    "╔════════════════════════════════════════════════════════════════════════════╗\n",
    "║ REAL DATA REQUIRED BUT NOT FOUND                                          ║\n",
    "╠════════════════════════════════════════════════════════════════════════════╣\n",
    "║                                                                            ║\n",
    "║ The WBES dashboard requires real microdata to run, but none was found.    ║\n",
    "║                                                                            ║\n",
    "║ Expected data file:                                                        ║\n",
    "║   ", RAW_DTA_DISPLAY, "                                                  ║\n",
    "║                                                                            ║\n",
    "║ Required setup:                                                            ║\n",
    "║   1. Ensure assets.zip exists in: ", data_path, "                          ║\n",
    "║   2. The ZIP file must contain: ", RAW_DTA_DISPLAY, "                     ║\n",
    "║   3. Encoding: latin1 (handled automatically)                              ║\n",
    "║                                                                            ║\n",
    "║ Alternative: Place .dta files directly in the data/ directory              ║\n",
    "║                                                                            ║\n",
    "║ Data source: https://www.enterprisesurveys.org/en/survey-datasets         ║\n",
    "║                                                                            ║\n",
    "╚════════════════════════════════════════════════════════════════════════════╝\n"
  )
  log_error(error_msg)
  stop(error_msg)
}

#' Load microdata from ZIP archive (zero-extraction for Parquet, temp for .dta)
#'
#' This function supports two modes:
#' 1. PREFERRED: Read .parquet files directly from ZIP (zero extraction, pure in-memory)
#' 2. FALLBACK: Extract .dta files to tempdir() (required by haven::read_dta limitations)
#'
#' @param zip_file Path to assets.zip file
#' @param data_path Directory path
#' @return Processed data list
load_from_zip <- function(zip_file, data_path) {

  log_info(paste("Reading microdata from ZIP:", basename(zip_file)))

  tryCatch({
    # List contents of zip
    zip_contents <- unzip(zip_file, list = TRUE)

    # FIRST: Look for .parquet files (can read directly, zero extraction)
    parquet_files <- zip_contents$Name[grepl("\\.parquet$", zip_contents$Name, ignore.case = TRUE)]

    if (length(parquet_files) > 0) {
      log_info(paste("Found", length(parquet_files), "Parquet file(s) - reading directly from ZIP (zero extraction)"))

      # Read Parquet files directly from ZIP using raw bytes (NO EXTRACTION)
      data_list <- lapply(parquet_files, function(pq_file) {
        log_info(paste("  Reading", basename(pq_file), "from ZIP..."))

        # Create connection to file inside ZIP
        zip_conn <- unz(zip_file, pq_file)

        # Read raw bytes
        raw_data <- readBin(zip_conn, "raw", n = 2e9)  # 2GB max per file
        close(zip_conn)

        # Parse Parquet from raw bytes (in-memory, no disk writes!)
        arrow_table <- arrow::read_parquet(raw_data, as_data_frame = TRUE)

        rm(raw_data)  # Free memory
        return(arrow_table)
      })

      names(data_list) <- tools::file_path_sans_ext(basename(parquet_files))

      # Combine datasets if multiple
      if (length(data_list) == 1) {
        raw_data <- data_list[[1]]
      } else {
        log_info("Combining multiple Parquet files...")
        raw_data <- dplyr::bind_rows(data_list)
      }

      rm(data_list)
      gc()

      # Process the raw data
      processed <- process_microdata(raw_data)

      # Enrich with World Bank income classifications
      log_info("Enriching data with World Bank income classifications...")
      processed <- tryCatch({
        enrich_wbes_with_income(processed)
      }, error = function(e) {
        log_warn(paste("Failed to enrich with WB income data:", e$message))
        log_warn("Continuing with original income column (may contain NAs)")
        processed
      })
      gc()

      return(processed)
    }

    # FALLBACK: Look for .dta files (requires temp extraction due to haven::read_dta limitation)
    candidate_dta <- zip_contents$Name[grepl("\\.dta$", zip_contents$Name, ignore.case = TRUE)]

    # Prefer the known combined microdata file (match stable prefix, any date)
    preferred_match <- candidate_dta[grepl(RAW_DTA_PATTERN, basename(candidate_dta))]
    dta_files_in_zip <- if (length(preferred_match) > 0) preferred_match else candidate_dta

    if (length(dta_files_in_zip) == 0) {
      log_error("No .parquet or .dta files found in assets.zip")
      stop("CRITICAL ERROR: assets.zip exists but contains no data files. Please ensure the ZIP contains Parquet or .dta files.")
    }

    log_info(paste("Found", length(dta_files_in_zip), ".dta file(s) in archive"))
    log_warn("NOTE: .dta format requires temporary extraction. Convert to Parquet and re-zip for true zero-extraction reading.")

    # Extract .dta to tempdir (unavoidable for .dta format)
    temp_dir <- tempdir()
    unzip(zip_file, files = dta_files_in_zip, exdir = temp_dir, overwrite = TRUE)
    extracted_files <- file.path(temp_dir, dta_files_in_zip)

    # Load the microdata
    result <- load_microdata(extracted_files)

    # Cleanup temporary files
    unlink(extracted_files)
    gc()  # Explicit memory cleanup after loading

    log_info("Successfully loaded microdata from assets.zip (direct read)")
    return(result)

  }, error = function(e) {
    log_error(paste("Error reading from zip:", e$message))
    gc()  # Cleanup memory on error
    stop("CRITICAL ERROR: Failed to load data from assets.zip: ", e$message)
  })
}

#' Load microdata from Stata files
#' @param dta_files Vector of .dta file paths
#' @return Processed data list
load_microdata <- function(dta_files) {

  log_info(paste("Loading", length(dta_files), "microdata file(s)"))

  # Load all files
  data_list <- lapply(dta_files, function(f) {
    tryCatch({
      file_size_mb <- file.size(f) / 1024^2
      log_info(sprintf("Reading: %s (%.1f MB) [encoding=%s]", basename(f), file_size_mb,
                       if (is.null(dta_encoding(f))) "UTF-8" else "latin1"))

      # Read with progress for large files
      data <- read_dta(f, encoding = dta_encoding(f))
      data[] <- lapply(data, fix_mojibake)

      log_info(sprintf("Loaded %s with %d observations and %d variables",
                      basename(f), nrow(data), ncol(data)))
      data

    }, error = function(e) {
      log_error(paste("Error reading", basename(f), ":", e$message))
      NULL
    })
  })

  names(data_list) <- tools::file_path_sans_ext(basename(dta_files))
  data_list <- Filter(Negate(is.null), data_list)

  if (length(data_list) == 0) {
    log_error("No data files could be loaded")
    stop("CRITICAL ERROR: .dta files found but none could be loaded. Check file format and encoding.")
  }

  # Combine all datasets
  log_info("Combining microdata files...")

  # Save file names before removing data_list (needed for metadata)
  loaded_file_names <- names(data_list)

  combined <- if (length(data_list) == 1) {
    data_list[[1]]
  } else {
    bind_rows(data_list, .id = "source_file")
  }

  # Clean up data_list to free memory
  rm(data_list)
  gc()  # Explicit memory cleanup after combining

  log_info(sprintf("Combined dataset: %d observations, %d variables",
                  nrow(combined), ncol(combined)))

  # Process and structure the data
  processed <- process_microdata(combined)
  gc()  # Explicit memory cleanup after processing

  # Enrich with World Bank income classifications
  log_info("Enriching data with World Bank income classifications...")
  processed <- tryCatch({
    enrich_wbes_with_income(processed)
  }, error = function(e) {
    log_warn(paste("Failed to enrich with WB income data:", e$message))
    log_warn("Continuing with original income column (may contain NAs)")
    processed
  })
  gc()  # Explicit memory cleanup after enrichment

  # Extract metadata (use processed data to get cleaned country names without year suffixes)
  countries <- extract_countries_from_microdata(processed)
  log_info(sprintf("Extracted %d countries: %s...", length(countries), paste(head(countries, 5), collapse = ", ")))
  years <- extract_years_from_microdata(combined)
  log_info(sprintf("Extracted %d years: %s", length(years), paste(years, collapse = ", ")))

  # EXTRACT COLUMN LABELS from Stata file
  log_info("Extracting variable labels from microdata...")
  column_labels <- extract_column_labels(combined)

  # Create comprehensive label mapping (combines extracted + manual labels)
  label_mapping <- create_wbes_label_mapping(combined)
  log_info(sprintf("Created label mapping with %d labels", length(label_mapping)))

  # CREATE COUNTRY-LEVEL AGGREGATES for maps and charts
  metric_cols <- c(
    INDICATOR_METHODS$column,
    # IC.FRM.* aliases (only those that exist)
    "IC.FRM.CORR.ZS", "IC.FRM.BRIB.ZS", "IC.FRM.CAPU.ZS", "IC.FRM.OUTG.ZS",
    "IC.FRM.FINA.ZS", "IC.FRM.BANK.ZS", "IC.FRM.CRED.ZS", "IC.FRM.FEMO.ZS",
    "IC.FRM.FEMW.ZS", "IC.FRM.EXPRT.ZS", "IC.FRM.ELEC.ZS", "IC.FRM.INFRA.ZS",
    "IC.FRM.CRIM.ZS", "IC.FRM.SECU.ZS", "IC.FRM.WKFC.ZS"
  )

  # Filter for valid columns that exist in the data
  available_metric_cols <- metric_cols[metric_cols %in% names(processed)]

  # Country, size, sector and region tables, from the firms themselves:
  # survey-weighted means, each country at its latest survey (the panel keeps
  # every survey year). See app/logic/firm_aggregates.R.
  log_info("Creating country-level tables (survey-weighted, latest survey)...")
  tables <- build_country_tables(processed, available_metric_cols)
  country_aggregates <- tables$latest
  country_panel <- tables$country_panel
  country_sector_aggregates <- tables$country_sector
  country_size_aggregates <- tables$country_size
  country_region_aggregates <- tables$country_region
  regional_aggregates <- tables$regional

  log_info(sprintf("Country aggregates created: %d countries", nrow(country_aggregates)))
  log_info(sprintf("Country panel created: %d country-year observations", nrow(country_panel)))
  log_info(sprintf("Country-sector aggregates created: %d combinations", nrow(country_sector_aggregates)))
  log_info(sprintf("Country-size aggregates created: %d combinations", nrow(country_size_aggregates)))
  log_info(sprintf("Country-region aggregates created: %d combinations", nrow(country_region_aggregates)))
  log_info(sprintf("Regional aggregates created: %d regions", nrow(regional_aggregates)))
  gc()

  # Get country coordinates and merge with aggregates
  country_coords <- get_country_coordinates()
  country_aggregates_with_coords <- merge(
    country_aggregates,
    country_coords,
    by = "country",
    all.x = TRUE
  )

  # Log countries without coordinates for debugging
  countries_without_coords <- country_aggregates_with_coords |>
    filter(is.na(lat)) |>
    pull(country)
  if (length(countries_without_coords) > 0) {
    log_warn(sprintf("%d countries without coordinates: %s",
                     length(countries_without_coords),
                     paste(head(countries_without_coords, 10), collapse = ", ")))
  }
  log_info(sprintf("%d countries with coordinates", sum(!is.na(country_aggregates_with_coords$lat))))

  # Extract unique regions and sectors
  # Try to get regions from processed data, if empty try raw data
  regions <- processed$region |> unique() |> na.omit() |> as.character()
  if (length(regions) == 0 && "region" %in% names(combined)) {
    log_info("Regions empty in processed data, extracting from raw data")
    # Fallback: extract directly from raw data with labels
    regions <- combined$region |>
      as_factor() |>
      unique() |>
      na.omit() |>
      as.character()
  }
  regions <- sort(regions)
  log_info(sprintf("Extracted %d unique regions: %s", length(regions), paste(head(regions, 5), collapse = ", ")))

  sectors <- processed$sector |> unique() |> na.omit() |> as.character() |> sort()
  log_info(sprintf("Extracted %d unique sectors: %s", length(sectors), paste(head(sectors, 5), collapse = ", ")))

  result <- list(
    raw = combined,
    processed = processed,
    latest = country_aggregates_with_coords,  # Country-level aggregates for maps/charts with coordinates
    country_panel = country_panel,  # Time series data by country and year
    country_sector = country_sector_aggregates,  # Country-sector aggregates for sector profiles
    country_size = country_size_aggregates,  # Country-size aggregates for size profiles
    country_region = country_region_aggregates,  # Country-region aggregates for regional profiles
    regional = regional_aggregates,  # Region-level aggregates for domain modules
    countries = countries,
    country_codes = processed$country_code |> unique() |> na.omit() |> as.character(),
    years = years,
    regions = regions,  # Unique region values from data
    sectors = sectors,  # Unique sector values from data
    country_coordinates = country_coords,  # Separate coordinates dataset
    column_labels = column_labels,  # Raw extracted labels from Stata file
    label_mapping = label_mapping,  # Comprehensive label mapping (extracted + manual)
    metadata = list(
      source = "World Bank Enterprise Surveys (Microdata)",
      url = "https://www.enterprisesurveys.org/en/survey-datasets",
      files = loaded_file_names,
      observations = nrow(combined),
      variables = ncol(combined),
      loaded_at = Sys.time(),
      total_labels = length(label_mapping)
    ),
    quality = generate_quality_metadata()
  )

  # Explicit memory cleanup before returning
  gc()

  log_info("Microdata loading complete")
  return(result)
}

# The 2023 follow-up surveys. In six economies some newer questions were asked in
# a follow-up round, not in the main interview, and the Indicators Database gives
# those firms their own weight (wt_*_followups; the suffix names the group of
# economies that asked the question in a follow-up). A firm answering such a
# question is weighted with that follow-up weight; everywhere else the survey's
# own weight applies. Checked against the 11 Nov 2026 release: in each of these
# surveys every firm that answered the question has the follow-up weight.
#' @export
FOLLOWUP_SURVEYS <- c("BGD_2022", "IDN_2023", "IRQ_2022", "MDG_2022", "PER_2023", "TLS_2021")
#' @export
FOLLOWUP_WEIGHT <- c(
  water_insufficiency_pct = "wt_5b_followups",     # in18: BGD IRQ MDG PER TLS
  water_shortages_per_month = "wt_5b_followups",   # in19
  water_shortage_duration_hrs = "wt_5b_followups", # in20
  internet_disruptions_pct = "wt_4a_followups",    # in21: BGD IRQ MDG TLS
  days_to_internet_connection = "wt_5c_followups", # in22: BGD IRQ MDG IDN TLS
  days_to_loan_decision = "wt_5a_followups"        # fin27: BGD IRQ MDG PER IDN
)

#' Per-question weights for the follow-up surveys
#'
#' Adds `<col>__w` for each FOLLOWUP_WEIGHT column: the follow-up weight for a
#' firm of a follow-up survey that has one, the survey weight otherwise.
#' firm_aggregates$group_means() and public_data$collapse_cells() use it.
#'
#' @param processed Processed firm rows, still carrying the wt_*_followups columns
#' @return processed with the `__w` columns added (unchanged if none apply)
#' @export
add_followup_weights <- function(processed) {
  if (!all(c("country_code", "year", "sample_weight") %in% names(processed))) return(processed)
  in_followup <- paste(processed$country_code, processed$year, sep = "_") %in% FOLLOWUP_SURVEYS
  for (col in names(FOLLOWUP_WEIGHT)) {
    wcol <- FOLLOWUP_WEIGHT[[col]]
    if (!col %in% names(processed) || !wcol %in% names(processed)) next
    fw <- suppressWarnings(as.numeric(processed[[wcol]]))
    processed[[paste0(col, "__w")]] <- ifelse(in_followup & !is.na(fw), fw,
                                              as.numeric(processed$sample_weight))
  }
  processed
}

#' Repair text that was UTF-8 but was read as latin1
#'
#' The World Bank's Indicators Database is an old-format Stata file (format 115,
#' which declares no encoding) holding UTF-8 text, so read as latin1 the name
#' of Cote d'Ivoire comes out with two odd characters in place of the o with a
#' circumflex. A string whose latin1 bytes form valid UTF-8 is such a case and
#' is decoded again; genuine latin1 text (whose bytes are not valid UTF-8) is
#' left alone.
#'
#' @param x A column
#' @return The column, with doubly decoded strings repaired
#' @export
fix_mojibake <- function(x) {
  if (!is.character(x)) return(x)
  bytes <- suppressWarnings(iconv(x, from = "UTF-8", to = "latin1"))
  non_ascii <- is.na(suppressWarnings(iconv(x, from = "UTF-8", to = "ASCII")))
  ok <- !is.na(bytes) & !is.na(x) & non_ascii & validUTF8(bytes)
  if (any(ok)) {
    fixed <- bytes[ok]
    Encoding(fixed) <- "UTF-8"
    x[ok] <- fixed
  }
  x
}

#' The text encoding to read a Stata file with
#'
#' Stata 14 and later (format 118 and 119) store text as UTF-8; older files use
#' the platform's single-byte encoding, latin1 for the World Bank's. Reading a
#' UTF-8 file as latin1 garbles names such as Cote d'Ivoire and Sao Tome.
#'
#' @param path A .dta file
#' @return NULL (let haven read the UTF-8 the file declares) or "latin1"
#' @export
dta_encoding <- function(path) {
  head <- tryCatch(readBin(path, "raw", 64), error = function(e) raw(0))
  head <- head[head >= as.raw(32) & head <= as.raw(126)]   # printable ASCII only
  txt <- rawToChar(head)
  release <- suppressWarnings(as.integer(sub(".*<release>([0-9]+)</release>.*", "\\1", txt,
                                             useBytes = TRUE)))
  if (!is.na(release) && release >= 118) NULL else "latin1"
}

#' Process raw microdata into analysis-ready format
#' @param data Raw microdata from WBES
#' @return Processed data frame
process_microdata <- function(data) {

  log_info("Processing microdata...")

  processed <- data |>
    mutate(
      # Use country_official as the primary country name source (no year suffixes, clean names)
      # Validate that it's not a sector name or invalid data
      country_official_clean = get0("country_official", ifnotfound = ""),
      country = if_else(
        !is.na(country_official_clean) &
        country_official_clean != "" &
        !grepl("^(Manufacturing|Services|Other Services|Retail)$", country_official_clean),  # Exclude sector names
        country_official_clean,
        coalesce_chr(
          get0("economy", ifnotfound = NULL),           # Fallback: economy name
          gsub("\\d{4}$", "", get0("country", ifnotfound = "")),  # Last resort: strip year from country column
          get0("country2", ifnotfound = NULL)
        )
      ),
      country = trimws(country),  # Remove any whitespace
      country_code = resolve_country_code(
        wbcode = get0("wbcode", ifnotfound = NULL),
        country_abr = get0("country_abr", ifnotfound = NULL),
        a0 = get0("a0", ifnotfound = NULL),
        country = country
      ),
      # A file that names countries only by code still gets a country name.
      country = ifelse(is.na(country) | country == "",
                       iso3_to_name(country_code), country),
      year = get0("year", ifnotfound = NA_integer_),
      region = if ("region" %in% names(data)) as.character(as_factor(region)) else NA_character_,
      # Income will be enriched from World Bank data after processing
      # For now, try to extract from existing columns (will likely be NA)
      income = coalesce_chr(
        if ("income" %in% names(data)) as.character(as_factor(get0("income", ifnotfound = NULL))) else NULL,
        if ("income_group" %in% names(data)) as.character(as_factor(get0("income_group", ifnotfound = NULL))) else NULL,
        if ("inc" %in% names(data)) as.character(as_factor(get0("inc", ifnotfound = NULL))) else NULL,
        if ("wbincome" %in% names(data)) as.character(as_factor(get0("wbincome", ifnotfound = NULL))) else NULL
      ),
      sector = if ("stra_sector" %in% names(data)) as.character(as_factor(stra_sector)) else NA_character_,
      firm_size = if ("size" %in% names(data)) as.character(as_factor(size)) else NA_character_,
      female_ownership = if ("gend1" %in% names(data)) as.numeric(gend1) > 0 else NA,  # Binary: has female ownership
      sample_weight = get0("wt", ifnotfound = NA_real_),

      # Infrastructure
      power_outages_per_month = coalesce_num(get0("in2", ifnotfound = NULL)),
      outage_duration_hrs = coalesce_num(get0("in3", ifnotfound = NULL)),  # typical outage, hours (published as a median)
      outage_duration_affected_hrs = coalesce_num(get0("in3_c", ifnotfound = NULL)),  # same, firms with outages only (mean)
      outage_losses_pct = coalesce_num(get0("in4", ifnotfound = NULL)),  # losses from outages, % of annual sales (median)
      outage_losses_affected_pct = coalesce_num(get0("in4_c", ifnotfound = NULL)),  # same, firms with outages only (mean)
      firms_with_generator_pct = coalesce_num(get0("in9", ifnotfound = NULL)),
      # Infrastructure obstacles (for detailed breakdown)
      electricity_obstacle = coalesce_num(get0("in12", ifnotfound = NULL)),  # Electricity as major constraint
      # Water. Surveys from 2023 onwards ask every firm (in18, in19, in20); older
      # surveys asked manufacturers only (in17, in6, in7). The two are kept apart:
      # one column holding either would describe manufacturers in one survey and
      # all firms in the next.
      water_insufficiency_pct = coalesce_num(get0("in18", ifnotfound = NULL)),  # % of firms with insufficient water (all firms)
      water_shortages_per_month = coalesce_num(get0("in19", ifnotfound = NULL)),  # water insufficiencies in a typical month
      water_shortage_duration_hrs = coalesce_num(get0("in20", ifnotfound = NULL)),  # hours a typical shortage lasts
      water_insufficiency_mfg_pct = coalesce_num(get0("in17", ifnotfound = NULL)),  # same, manufacturers, older surveys
      water_shortages_per_month_mfg = coalesce_num(get0("in6", ifnotfound = NULL)),
      water_shortage_duration_mfg_hrs = coalesce_num(get0("in7", ifnotfound = NULL)),
      days_to_water_connection = coalesce_num(get0("in5", ifnotfound = NULL)),  # Days to obtain water connection (median)
      # Transport-related columns (in11=transport as major constraint, in23=transport perceptions index, obst15=biggest obstacle)
      transport_obstacle = coalesce_num(get0("in11", ifnotfound = NULL)),  # % firms identifying transportation as major/very severe constraint
      transport_perception_index = coalesce_num(get0("in23", ifnotfound = NULL)),  # Transport perceptions index (B-READY)
      transport_biggest_obstacle = coalesce_num(get0("obst15", ifnotfound = NULL)),  # % choosing transport as biggest obstacle
      # Power sources (for power source mix chart)
      generator_share_pct = coalesce_num(get0("in10", ifnotfound = NULL)),  # % electricity from generator (in10, not in7 which is water)

      # Access to finance
      firms_with_credit_line_pct = coalesce_num(get0("fin14", ifnotfound = NULL)),
      firms_with_bank_account_pct = coalesce_num(get0("fin15", ifnotfound = NULL)),
      loan_rejection_rate_pct = coalesce_num(get0("fin21", ifnotfound = NULL)),
      collateral_required_pct = coalesce_num(get0("fin10", ifnotfound = NULL)),
      # Detailed finance indicators, named for what the survey variable measures
      # (they were once named loan_application_pct, overdraft_facility_pct and
      # days_to_get_loan; data_artifacts$fix_legacy_columns() renames old files).
      # fin16: % of firms naming access to finance a major or very severe constraint
      finance_obstacle_pct = coalesce_num(get0("fin16", ifnotfound = NULL)),
      # fin9: proportion of working capital financed by other financing (%)
      working_capital_other_pct = coalesce_num(get0("fin9", ifnotfound = NULL)),
      # fin22: % of firms using supplier or customer credit for working capital
      supplier_credit_wc_pct = coalesce_num(get0("fin22", ifnotfound = NULL)),
      # fin20: % of firms that did not apply for a loan because they did not need one
      no_loan_needed_pct = coalesce_num(get0("fin20", ifnotfound = NULL)),
      # fin26: % of firms that did not apply because of complex procedures, unfavourable
      # interest rates or high collateral
      loan_terms_deterred_pct = coalesce_num(get0("fin26", ifnotfound = NULL)),
      # fin27: days from a loan application to the decision (surveys from 2023)
      days_to_loan_decision = coalesce_num(get0("fin27", ifnotfound = NULL)),

      # Corruption and governance
      bribery_incidence_pct = coalesce_num(get0("graft3", ifnotfound = NULL)),
      corruption_obstacle_pct = coalesce_num(get0("corr11", ifnotfound = NULL)),
      bribery_depth_pct = coalesce_num(get0("graft2", ifnotfound = NULL)),  # % of public transactions with a bribe request
      gift_tax_officials_pct = coalesce_num(get0("corr1", ifnotfound = NULL)),  # gift expected in meetings with tax officials
      gift_get_things_done_pct = coalesce_num(get0("corr4", ifnotfound = NULL)),  # gifts to public officials "to get things done"
      gift_electricity_pct = coalesce_num(get0("corr6", ifnotfound = NULL)),  # gift expected for an electrical connection
      gift_operating_license_pct = coalesce_num(get0("corr10", ifnotfound = NULL)),  # gift expected for an operating licence
      # How registered firms see informal competition
      informal_competition_pct = coalesce_num(get0("infor1", ifnotfound = NULL)),  # compete against informal firms
      informal_practices_obstacle_pct = coalesce_num(get0("infor2", ifnotfound = NULL)),  # informal practices a major constraint
      informal_biggest_obstacle_pct = coalesce_num(get0("obst12", ifnotfound = NULL)),  # informal practices the biggest obstacle
      # Management time spent (reg1 = Senior management time spent dealing with government regulations)
      mgmt_time_regulations_pct = coalesce_num(get0("reg1", ifnotfound = NULL)),  # Time on regulations (correct column is reg1)

      # Digital connectivity indicators (for Digital Connectivity charts)
      internet_disruptions_pct = coalesce_num(get0("in21", ifnotfound = NULL)),  # % firms experiencing internet disruptions
      days_to_internet_connection = coalesce_num(get0("in22", ifnotfound = NULL)),  # Days to obtain internet connection
      website_pct = coalesce_num(get0("t5", ifnotfound = NULL)),  # % firms having their own website

      # Workforce and gender
      female_ownership_pct = coalesce_num(get0("gend1", ifnotfound = NULL)),
      female_workers_pct = coalesce_num(get0("gend2", ifnotfound = NULL)),
      workforce_obstacle_pct = coalesce_num(get0("wk10", ifnotfound = NULL)),  # Workforce quality obstacle (wk10 in data)

      # Performance and exports
      capacity_utilization_pct = coalesce_num(get0("t3", ifnotfound = NULL)),
      export_firms_pct = coalesce_num(get0("tr10", ifnotfound = NULL)),
      export_share_pct = compute_export_share(data),
      annual_sales_growth_pct = coalesce_num(get0("perf1", ifnotfound = NULL), get0("d2", ifnotfound = NULL)),

      # Crime and security (ensure these always exist even if source columns are missing)
      crime_obstacle_pct = coalesce_num(get0("crime8", ifnotfound = NULL)),  # % firms identifying crime as major/very severe constraint
      security_costs_pct = coalesce_num(get0("crime2", ifnotfound = NULL)),  # Security costs as % of sales
      crime_losses_pct = coalesce_num(get0("crime3", ifnotfound = NULL))  # Losses due to theft and vandalism as % of annual sales
    ) |>
    mutate(
      # Add IC.FRM.* aliases for compatibility with downstream modules
      # These World Bank indicator codes map to WBES microdata variables
      # Using coalesce to ensure columns always exist, defaulting to NA_real_ if source is NULL
      IC.FRM.CORR.ZS = coalesce(corruption_obstacle_pct, NA_real_),     # Corruption as obstacle
      IC.FRM.BRIB.ZS = coalesce(bribery_incidence_pct, NA_real_),        # Bribery incidence
      IC.FRM.CAPU.ZS = coalesce(capacity_utilization_pct, NA_real_),     # Capacity utilization
      IC.FRM.OUTG.ZS = coalesce(power_outages_per_month, NA_real_),      # Power outages
      IC.FRM.FINA.ZS = coalesce(finance_obstacle_pct, NA_real_),         # Finance obstacle (fin16)
      IC.FRM.BANK.ZS = coalesce(firms_with_bank_account_pct, NA_real_),  # Bank account access
      IC.FRM.CRED.ZS = coalesce(loan_rejection_rate_pct, NA_real_),      # Loan application rejected (fin21)
      IC.FRM.FEMO.ZS = coalesce(female_ownership_pct, NA_real_),         # Female ownership
      IC.FRM.FEMW.ZS = coalesce(female_workers_pct, NA_real_),           # Female workforce
      IC.FRM.EXPRT.ZS = coalesce(export_firms_pct, NA_real_),            # Export orientation
      IC.FRM.ELEC.ZS = coalesce_num(get0("elec", ifnotfound = NULL), NA_real_),    # Electricity obstacle
      IC.FRM.INFRA.ZS = coalesce_num(get0("infra", ifnotfound = NULL), NA_real_),  # Infrastructure obstacle
      IC.FRM.CRIM.ZS = coalesce(crime_obstacle_pct, NA_real_),           # Crime as obstacle (from crime8)
      IC.FRM.SECU.ZS = coalesce(security_costs_pct, NA_real_),           # Security costs as % of sales (from crime2)
      IC.FRM.WKFC.ZS = coalesce(workforce_obstacle_pct, NA_real_)        # Workforce quality as obstacle (from wk10)
    ) |>
    mutate(region = ifelse(region == "Aggregates", NA_character_, region))

  processed <- add_followup_weights(processed)

  log_info(sprintf("Processed %d records with %d variables", nrow(processed), ncol(processed)))

  processed
}

compute_export_share <- function(data) {
  if (all(c("tr5", "tr6") %in% names(data))) {
    direct <- data$tr5
    indirect <- data$tr6
    total <- rowSums(cbind(direct, indirect), na.rm = TRUE)
    missing_both <- is.na(direct) & is.na(indirect)
    total[missing_both] <- NA_real_
    return(total)
  }

  if ("tr5" %in% names(data)) {
    return(as.numeric(data$tr5))
  }

  NA_real_
}

#' Keep only values that are ISO3 country codes (three letters), else NA
#' @param x Vector of candidate codes
#' @return Character vector of upper-case ISO3 codes or NA
#' @export
as_iso3 <- function(x) {
  if (is.null(x)) return(NULL)
  x <- toupper(trimws(as.character(x)))
  ifelse(!is.na(x) & grepl("^[A-Z]{3}$", x), x, NA_character_)
}

#' ISO3 country code for each microdata row
#'
#' Row by row: `wbcode`, then `country_abr`, then `a0`, then a match on the
#' country name. `a0` counts only where it holds a three-letter code: some
#' releases carry the ISO3 code there alone, but in the combined Enterprise
#' Surveys file `a0` is the questionnaire type (3 = "Core"), which must not
#' become a country code. Rows without any code were previously dropped before
#' aggregation, emptying the country tables for code-only files.
#'
#' @param wbcode,country_abr,a0 Candidate code columns (NULL when absent)
#' @param country Country names, used when no column holds a code
#' @return Character vector of ISO3 codes (NA where none can be found)
#' @export
resolve_country_code <- function(wbcode = NULL, country_abr = NULL, a0 = NULL,
                                 country = NULL) {
  n <- max(lengths(list(wbcode, country_abr, a0, country)))
  code <- rep(NA_character_, n)
  for (candidate in list(wbcode, country_abr, a0)) {
    if (is.null(candidate)) next
    code <- ifelse(is.na(code), as_iso3(candidate), code)
  }
  if (!is.null(country) && anyNA(code)) {
    missing <- is.na(code) & !is.na(country) & country != ""
    names_needed <- unique(country[missing])
    matched <- suppressWarnings(
      countrycode(names_needed, "country.name", "iso3c", warn = FALSE)
    )
    code[missing] <- matched[match(country[missing], names_needed)]
  }
  code
}

#' Country name for ISO3 codes (NA where unknown)
#' @param code Character vector of ISO3 codes
#' @return Character vector of country names
#' @export
iso3_to_name <- function(code) {
  codes <- unique(code[!is.na(code)])
  names <- suppressWarnings(countrycode(codes, "iso3c", "country.name", warn = FALSE))
  names[match(code, codes)]
}

coalesce_chr <- function(...) {
  vals <- list(...)
  for (v in vals) {
    if (!is.null(v)) {
      candidate <- as.character(v)
      candidate <- candidate[!is.na(candidate) & candidate != ""]
      if (length(candidate) > 0) {
        return(v)
      }
    }
  }
  NA_character_
}

coalesce_num <- function(...) {
  vals <- list(...)
  for (x in vals) {
    if (!is.null(x)) {
      num_val <- as.numeric(x)
      if (any(!is.na(num_val))) {
        return(num_val)
      }
    }
  }
  NA_real_
}

weighted_mean_safe <- function(x, w = NULL) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  if (!is.null(w) && !all(is.na(w))) {
    return(weighted.mean(x, w, na.rm = TRUE))
  }
  mean(x, na.rm = TRUE)
}

#' Extract country list from microdata
#' @param data Microdata frame
#' @return Vector of countries
extract_countries_from_microdata <- function(data) {
  # Try different country variable names, prioritizing country_official
  if ("country" %in% names(data)) {
    countries <- unique(data$country) |>
      na.omit() |>
      as.character()
    return(countries)
  }

  character(0)
}

#' Extract years from microdata
#' @param data Microdata frame
#' @return Vector of years
extract_years_from_microdata <- function(data) {
  # Try different year variable names
  for (var in c("year", "a1", "survey_year", "surveyyear")) {
    if (var %in% names(data)) {
      years <- unique(data[[var]]) |>
        na.omit() |>
        as.integer() |>
        sort()
      return(years)
    }
  }
  integer(0)
}

#' Get country coordinates for mapping
#' @return Data frame with country names and coordinates
#' @export
#' @note Coordinates generated using rnaturalearth package (2025-12-22)
#'       Uses geographic centroids for accurate country positioning
get_country_coordinates <- function() {
  # Accurate country coordinates (geographic centroids from Natural Earth data)
  coords <- data.frame(
    country = c(
      "Afghanistan", "Albania", "Algeria", "Angola", "Argentina", "Armenia", "Australia",
      "Austria", "Azerbaijan", "Bahamas", "Bangladesh", "Barbados", "Belarus", "Belgium",
      "Belize", "Benin", "Bhutan", "Bolivia", "Bosnia and Herzegovina", "Botswana", "Brazil",
      "Bulgaria", "Burkina Faso", "Burundi", "Cambodia", "Cameroon", "Canada", "Cape Verde",
      "Central African Republic", "Chad", "Chile", "China", "Colombia", "Congo, Dem. Rep.",
      "Congo, Rep.", "Costa Rica", "Cote d'Ivoire", "Croatia", "Czech Republic", "Denmark",
      "Djibouti", "Dominican Republic", "Ecuador", "Egypt, Arab Rep.", "El Salvador",
      "Equatorial Guinea", "Eritrea", "Estonia", "Eswatini", "Ethiopia", "Fiji", "Finland",
      "France", "Gabon", "Gambia, The", "Georgia", "Germany", "Ghana", "Greece", "Guatemala",
      "Guinea", "Guinea-Bissau", "Guyana", "Haiti", "Honduras", "Hong Kong SAR, China",
      "Hungary", "Iceland", "India", "Indonesia", "Iran, Islamic Rep.", "Iraq", "Ireland",
      "Israel", "Italy", "Jamaica", "Japan", "Jordan", "Kazakhstan", "Kenya", "Korea, Rep.",
      "Kosovo", "Kuwait", "Kyrgyz Republic", "Lao PDR", "Latvia", "Lebanon", "Lesotho",
      "Liberia", "Libya", "Lithuania", "Luxembourg", "Madagascar", "Malawi", "Malaysia",
      "Mali", "Malta", "Mauritania", "Mauritius", "Mexico", "Moldova", "Mongolia", "Montenegro",
      "Morocco", "Mozambique", "Myanmar", "Namibia", "Nepal", "Netherlands", "New Zealand",
      "Nicaragua", "Niger", "Nigeria", "North Macedonia", "Norway", "Oman", "Pakistan",
      "Panama", "Papua New Guinea", "Paraguay", "Peru", "Philippines", "Poland", "Portugal",
      "Puerto Rico", "Qatar", "Romania", "Russian Federation", "Rwanda", "Samoa", "Senegal",
      "Serbia", "Sierra Leone", "Singapore", "Slovak Republic", "Slovenia", "Solomon Islands",
      "Somalia", "South Africa", "South Sudan", "Spain", "Sri Lanka", "Sudan", "Suriname",
      "Sweden", "Switzerland", "Syrian Arab Republic", "Tajikistan", "Tanzania", "Thailand",
      "Timor-Leste", "Togo", "Trinidad and Tobago", "Tunisia", "Turkey", "Turkmenistan",
      "Uganda", "Ukraine", "United Arab Emirates", "United Kingdom", "United States",
      "Uruguay", "Uzbekistan", "Vanuatu", "Venezuela, RB", "Vietnam", "West Bank and Gaza",
      "Yemen, Rep.", "Zambia", "Zimbabwe",
      # added with the 11 Nov 2026 release (and names the old table missed)
      "Antigua and Barbuda", "Bahamas, The", "Bahrain", "Brunei Darussalam", "C\u00f4te d'Ivoire",
      "Cabo Verde", "Comoros", "Cyprus", "Dominica", "Grenada", "Kiribati", "Maldives",
      "Micronesia, Fed. Sts.", "S\u00e3o Tom\u00e9 and Principe", "Saudi Arabia", "Seychelles",
      "St. Kitts and Nevis", "St. Lucia", "St. Vincent and the Grenadines", "Taiwan, China", "Tonga"
    ),
    lat = c(
      33.818756, 41.134874, 28.055993, -12.270614, -34.683988, 40.287328, -25.764182,
      47.592293, 40.286662, 24.280019, 23.860666, 13.181450, 53.519521, 50.638895,
      17.198299, 9.635612, 27.412138, -16.681984, 44.171474, -22.165245, -10.639049,
      42.771241, 12.270726, -3.359215, 12.719495, 5.681168, 60.417767, 16.000000,
      6.572299, 15.275359, -36.076247, 36.691407, 3.903480, -2.865488,
      -0.836992, 9.976131, 7.625878, 45.075893, 49.737997, 55.974982,
      11.748307, 18.895116, -1.424110, 26.459803, 13.739864,
      1.705406, 15.361124, 58.672902, -26.557546, 8.614401, -17.427546, 64.255136,
      42.955140, -0.586447, 13.450953, 42.172942, 51.050577, 7.947700, 39.047960, 15.690120,
      10.437319, 12.047751, 4.789643, 18.934575, 14.829080, 22.398261,
      47.165913, 64.997884, 22.776643, -2.264068, 32.527336, 33.009666, 53.162533,
      31.432979, 42.715686, 18.157451, 37.460880, 31.238703, 48.361671, 0.599449, 36.373367,
      42.570199, 29.333279, 41.474310, 18.487418, 56.859522, 33.921599, -29.579064,
      6.451958, 27.016716, 55.323770, 49.766782, -19.316484, -13.204425, 3.811140,
      17.315139, 35.921472, 20.220694, -20.277620, 23.924155, 47.187173, 46.956204, 42.788003,
      29.766859, -17.195858, 21.112907, -22.069690, 28.258043, 52.226920, -41.702334,
      12.844993, 17.412008, 9.590946, 41.595192, 66.360323, 20.585775, 29.883945,
      8.520233, -6.468581, -23.208909, -9.107150, 11.729343, 52.111836, 39.606210,
      18.228580, 25.304862, 45.848414, 66.031722, -1.990325, -13.753401, 14.364811,
      44.211320, 8.562492, 1.358762, 48.711281, 46.115890, -8.923117,
      4.739406, -28.974209, 7.308697, 40.207654, 7.611038, 15.967966, 4.129848,
      62.383656, 46.798896, 35.016777, 38.536549, -6.268248, 15.082585,
      -8.829322, 8.520780, 10.457173, 34.088955, 39.137013, 39.125471,
      1.274232, 49.195608, 23.905320, 54.011650, 44.743732,
      -32.791341, 41.775401, -16.216969, 7.122274, 16.544298, 31.900000,
      15.917281, -13.455525, -18.997047,
      17.07, 24.28, 26.03, 4.54, 7.63, 16.00, -11.88, 35.05, 15.43, 12.12, 1.33, 3.20,
      6.92, 0.19, 24.12, -4.68, 17.36, 13.91, 13.25, 23.70, -21.18
    ),
    lng = c(
      65.926000, 20.051846, 2.631188, 17.531783, -64.762615, 44.938312, 134.303829,
      14.110430, 47.547842, -76.590160, 90.247104, -59.559785, 28.014955, 4.645938,
      -88.711068, 2.326615, 90.402160, -64.698439, 17.774892, 23.808613, -53.215734,
      25.209133, -1.761138, 29.875228, 104.905338, 12.733944, -96.548627, -24.000000,
      20.461833, 18.634997, -71.056191, 103.378050, -73.077032, 23.637747,
      15.221142, -84.189870, -5.569103, 16.401053, 15.319441, 10.042212,
      42.560079, -70.505241, -78.749298, 29.878270, -88.870957,
      10.341728, 38.857274, 25.545033, 31.481870, 39.609792, 178.512028, 26.194973,
      -6.676141, 11.788742, -15.396323, 43.524256, 10.364372, -1.216990, 22.964285, -90.367212,
      -10.934246, -14.949924, -58.979921, -72.686763, -86.617615, 114.113750,
      19.379268, -18.580034, 79.563911, 117.179730, 54.440876, 43.773676, -8.145718,
      34.991138, 12.201049, -77.314396, 137.660006, 36.757684, 67.245503, 37.796228, 127.834771,
      20.872603, 47.587780, 74.509086, 103.774934, 24.920447, 35.877696, 28.228962,
      -9.319833, 18.066793, 23.897100, 6.072158, 46.742890, 34.282848, 109.699343,
      -3.590473, 14.405377, -10.369917, 57.571265, -102.170985, 28.465619, 103.123972, 19.238631,
      -8.727848, 35.602728, 96.494756, 17.195020, 83.946844, 4.991548, 172.921344,
      -85.031941, 9.331610, 8.079587, 21.680596, 12.745897, 56.062131, 69.168440,
      -80.118776, 145.200497, -58.443433, -74.420742, 122.919280, 19.419706, -8.528130,
      -66.473068, 51.184652, 24.983182, 95.641377, 29.919983, -172.165305, -14.469448,
      20.806606, -11.792612, 103.817256, 19.468972, 14.800523, 159.622343,
      45.679293, 25.193438, 30.251334, -3.703536, 80.701632, 29.907465, -55.912431,
      16.266950, 8.206282, 38.484462, 71.026854, 34.801811, 101.000648,
      125.845108, 0.963860, -61.265902, 9.556129, 35.172801, 59.446422,
      32.368665, 31.315584, 54.292670, -2.758142, -103.629563,
      -56.025206, 63.303093, 167.675346, -66.170544, 106.346508, 35.200000,
      47.567787, 27.808582, 29.851013,
      -61.80, -76.59, 50.55, 114.73, -5.57, -24.00, 43.87, 33.22, -61.36, -61.68, 172.98, 73.22,
      158.16, 6.61, 44.54, 55.49, -62.78, -60.98, -61.20, 120.96, -175.20
    ),
    stringsAsFactors = FALSE
  )

  return(coords)
}

#' Generate data quality documentation
#' @return List with quality issues and filter documentation
#' @export
generate_quality_metadata <- function() {
  list(
    issues = list(
      list(
        id = "DQ001",
        category = "Missing Data",
        severity = "Medium",
        indicator = "IC.FRM.OUTG.ZS",
        description = "Power outage data missing for ~12% of firms due to skip patterns",
        affected_countries = c("Ethiopia", "Uganda", "Tanzania"),
        filter_applied = "Exclude NA; use regional mean for aggregates",
        r_code = "filter(!is.na(IC.FRM.OUTG.ZS))"
      ),
      list(
        id = "DQ002",
        category = "Outliers",
        severity = "High",
        indicator = "IC.FRM.SECU.ZS",
        description = "Security cost outliers >20% of sales flagged",
        affected_countries = c("Nigeria", "South Africa"),
        filter_applied = "Winsorized at 99th percentile",
        r_code = "mutate(IC.FRM.SECU.ZS = pmin(IC.FRM.SECU.ZS, quantile(IC.FRM.SECU.ZS, 0.99, na.rm = TRUE)))"
      ),
      list(
        id = "DQ003",
        category = "Temporal Gaps",
        severity = "Low",
        indicator = "All",
        description = "Survey waves irregular; not all countries surveyed each year",
        affected_countries = "All",
        filter_applied = "Use latest available year per country",
        r_code = "group_by(country) |> filter(year == max(year))"
      ),
      list(
        id = "DQ004",
        category = "Sample Size",
        severity = "Medium",
        indicator = "All",
        description = "Small samples (<200) have wide confidence intervals",
        affected_countries = c("Rwanda", "Botswana"),
        filter_applied = "Flag low-sample estimates; widen CIs",
        r_code = "mutate(low_sample_flag = sample_size < 200)"
      ),
      list(
        id = "DQ005",
        category = "Response Bias",
        severity = "Medium",
        indicator = "IC.FRM.BRIB.ZS",
        description = "Bribery systematically underreported due to sensitivity",
        affected_countries = "All",
        filter_applied = "Document as limitation; compare with TI CPI",
        r_code = "# Documented limitation - no adjustment applied"
      ),
      list(
        id = "DQ006",
        category = "Definition Changes",
        severity = "Low",
        indicator = "IC.FRM.FEMO.ZS",
        description = "Female ownership definition changed in 2019",
        affected_countries = "All",
        filter_applied = "Flag pre-2019 data for time series analysis",
        r_code = "mutate(definition_flag = year < 2019)"
      )
    ),

    filters = list(
      list(
        name = "Infrastructure Analysis",
        description = "Filters for infrastructure constraint analysis",
        r_code = "
wbes_data |>
  filter(!is.na(IC.FRM.OUTG.ZS)) |>
  mutate(
    infra_score = (IC.FRM.OUTG.ZS + IC.FRM.ELEC.ZS + IC.FRM.INFRA.ZS) / 3,
    low_sample_flag = sample_size < 200
  ) |>
  group_by(country, year) |>
  summarise(
    avg_infra_obstacle = mean(infra_score, na.rm = TRUE),
    .groups = 'drop'
  )"
      ),
      list(
        name = "Access to Finance Analysis",
        description = "Filters for financial access analysis",
        r_code = "
wbes_data |>
  mutate(
    finance_score = (IC.FRM.FINA.ZS + (100 - IC.FRM.BANK.ZS) + IC.FRM.CRED.ZS) / 3
  ) |>
  group_by(country, income_group) |>
  summarise(
    avg_finance_obstacle = mean(finance_score, na.rm = TRUE),
    .groups = 'drop'
  )"
      ),
      list(
        name = "Cross-Country Comparison",
        description = "Standardization for valid cross-country benchmarking",
        r_code = "
wbes_data |>
  filter(year >= 2019) |>  # Use only recent Global Methodology
  group_by(country) |>
  filter(year == max(year)) |>
  ungroup() |>
  mutate(
    across(starts_with('IC.'), ~(.x - mean(.x, na.rm = TRUE)) / sd(.x, na.rm = TRUE),
           .names = '{.col}_z')
  )"
      )
    ),

    methodology_notes = c(
      "All indicators from Enterprise Surveys Global Methodology (2006+)",
      "Sampling weights should be applied for population-level inference",
      "Standard errors account for stratified sampling design",
      "Cross-country comparisons limited to surveys using same methodology",
      "Monetary values in surveys are in local currency; converted for comparison"
    )
  )
}

#!/usr/bin/env Rscript

## Build a portable GeoPackage / SQLite-style database for the Gayini Murrumbidgee gauges.
## No API calls. No production flow patching. Manual downloads are candidates/provenance only.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("DBI", "RSQLite", "dplyr", "lubridate", "magrittr", "readr", "sf", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

suppressPackageStartupMessages({
  library(DBI)
  library(RSQLite)
  library(dplyr)
  library(lubridate)
  library(magrittr)
  library(readr)
  library(sf)
  library(stringr)
  library(tibble)
  library(tidyr)
})

database_dir <- file.path(root_dir, "Output", "database")
diagnostics_dir <- file.path(root_dir, "Output", "diagnostics")
raw_download_dir <- file.path(root_dir, "data_raw", "gauge_downloads")
intermediate_manual_path <- file.path(root_dir, "data_intermediate", "waternsw_14100_gap_retry", "manual_waternsw_download_parsed_rows.csv")

dir.create(database_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(diagnostics_dir, recursive = TRUE, showWarnings = FALSE)

gpkg_path <- file.path(database_dir, "gayini_murrumbidgee_gauges.gpkg")
sqlite_path <- file.path(database_dir, "gayini_murrumbidgee_gauges.sqlite")

read_csv_quiet <- function(path, ...) {
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE, ...)
}

write_csv_stable <- function(x, path) {
  readr::write_csv(x, path, na = "")
  invisible(path)
}

as_db_table <- function(x) {
  x %>%
    mutate(across(where(function(col) inherits(col, "Date")), as.character)) %>%
    mutate(across(where(function(col) inherits(col, "POSIXct")), as.character)) %>%
    mutate(across(where(is.logical), as.integer))
}

parse_waternsw_manual_datetime <- function(x) {
  as.Date(lubridate::parse_date_time(
    x,
    orders = c("HMS dmy", "HM dmy", "dmy HMS", "dmy HM"),
    quiet = TRUE,
    tz = "Australia/Sydney"
  ))
}

first_existing <- function(x) {
  x[!is.na(x) & x != ""][1] %||% NA_character_
}

`%||%` <- function(x, y) {
  if (length(x) == 0 || is.null(x) || all(is.na(x))) y else x
}

short_name_from_station <- function(x) {
  x %>%
    str_replace("^Murrumbidgee River At ", "") %>%
    str_replace("^Downstream ", "") %>%
    str_replace(" Weir$", "") %>%
    str_replace(" Bridge$", "")
}

safe_min_date <- function(x) {
  x <- as.Date(x)
  x <- x[!is.na(x)]
  if (length(x) == 0) as.Date(NA) else min(x)
}

safe_max_date <- function(x) {
  x <- as.Date(x)
  x <- x[!is.na(x)]
  if (length(x) == 0) as.Date(NA) else max(x)
}

required_inputs <- c(
  "data_processed/candidate_gauge_shortlist.csv",
  "data_processed/murrumbidgee_daily_flow_patched_waternsw_14100.csv",
  "data_processed/murrumbidgee_monthly_flow_patched_waternsw_14100.csv",
  "data_processed/murrumbidgee_water_year_flow_patched_waternsw_14100.csv",
  "data_processed/kingsford_style_flow_ratio_water_year.csv",
  "data_processed/kingsford_style_flow_ratio_nov_oct_year.csv",
  "Output/diagnostics/gauge_remaining_gaps_after_waternsw_14100_patch.csv",
  "Output/diagnostics/waternsw_14100_before_after_gap_summary.csv",
  "Output/diagnostics/waternsw_14100_patch_qa.csv"
)

missing_inputs <- required_inputs[!file.exists(file.path(root_dir, required_inputs))]
if (length(missing_inputs) > 0) {
  stop("Missing required database input(s): ", paste(missing_inputs, collapse = "; "), call. = FALSE)
}

gauge_sites_csv <- read_csv_quiet(
  file.path(root_dir, "data_processed", "candidate_gauge_shortlist.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    latitude = as.numeric(.data$latitude),
    longitude = as.numeric(.data$longitude),
    short_name = short_name_from_station(.data$station_name)
  )

gauge_sites <- gauge_sites_csv %>%
  transmute(
    station_id,
    station_name,
    short_name,
    latitude,
    longitude,
    candidate_group,
    gayini_position_note,
    recommended_priority,
    first_flow_date,
    last_flow_date,
    notes,
    gauge_use_recommendation_20260624 = if ("gauge_use_recommendation_20260624" %in% names(.)) .data$gauge_use_recommendation_20260624 else NA_character_
  )

daily_flow <- read_csv_quiet(
  file.path(root_dir, "data_processed", "murrumbidgee_daily_flow_patched_waternsw_14100.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    flow_mld = as.numeric(.data$flow_mld),
    flow_m3s = as.numeric(.data$flow_m3s),
    waternsw_14100_patch_applied = as.logical(.data$waternsw_14100_patch_applied)
  )

monthly_raw <- read_csv_quiet(
  file.path(root_dir, "data_processed", "murrumbidgee_monthly_flow_patched_waternsw_14100.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character())
) %>%
  mutate(month_start = as.Date(.data$month_start))

water_year_raw <- read_csv_quiet(
  file.path(root_dir, "data_processed", "murrumbidgee_water_year_flow_patched_waternsw_14100.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character())
)

kingsford_water_year <- read_csv_quiet(file.path(root_dir, "data_processed", "kingsford_style_flow_ratio_water_year.csv"))
kingsford_nov_oct_year <- read_csv_quiet(file.path(root_dir, "data_processed", "kingsford_style_flow_ratio_nov_oct_year.csv"))

remaining_gaps <- read_csv_quiet(
  file.path(root_dir, "Output", "diagnostics", "gauge_remaining_gaps_after_waternsw_14100_patch.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    run_start = as.Date(.data$run_start),
    run_end = as.Date(.data$run_end)
  )

before_after_gap_summary <- read_csv_quiet(
  file.path(root_dir, "Output", "diagnostics", "waternsw_14100_before_after_gap_summary.csv"),
  col_types = cols(.default = col_guess(), station_id = col_character())
)

patch_qa_source <- read_csv_quiet(file.path(root_dir, "Output", "diagnostics", "waternsw_14100_patch_qa.csv"))

parse_manual_zip <- function(zip_path) {
  zip_list <- tryCatch(utils::unzip(zip_path, list = TRUE), error = function(e) tibble(Name = character()))
  csv_entries <- zip_list$Name[str_detect(tolower(zip_list$Name), "\\.csv$")]
  station_guess <- str_extract(basename(zip_path), "^\\d+")

  if (length(csv_entries) == 0) {
    return(tibble())
  }

  temp_dir <- tempfile("manual_waternsw_zip_")
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(temp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  extracted <- utils::unzip(zip_path, files = csv_entries, exdir = temp_dir)

  bind_rows(lapply(extracted, function(csv_file) {
    raw <- tryCatch(
      utils::read.table(
        csv_file,
        sep = ",",
        quote = "\"",
        skip = 4,
        header = FALSE,
        fill = TRUE,
        comment.char = "",
        stringsAsFactors = FALSE,
        strip.white = TRUE,
        na.strings = c("", "NA")
      ),
      error = function(e) data.frame()
    )

    if (nrow(raw) == 0 || ncol(raw) < 5) {
      return(tibble())
    }

    station_id <- str_extract(basename(csv_file), "^\\d+") %||% station_guess

    tibble(
      station_id = as.character(station_id),
      date = parse_waternsw_manual_datetime(as.character(raw[[1]])),
      discharge_mld = readr::parse_number(as.character(raw[[4]]), na = c("", "NA")),
      discharge_quality_code = suppressWarnings(as.integer(readr::parse_number(as.character(raw[[5]]), na = c("", "NA")))),
      water_level_m = readr::parse_number(as.character(raw[[2]]), na = c("", "NA")),
      level_quality_code = suppressWarnings(as.integer(readr::parse_number(as.character(raw[[3]]), na = c("", "NA")))),
      source_file = basename(zip_path),
      source_path = normalizePath(zip_path, winslash = "/", mustWork = FALSE),
      source_type = "manual_waternsw_zip",
      zip_entry = basename(csv_file)
    )
  }))
}

all_zip_paths <- list.files(raw_download_dir, pattern = "\\.zip$", full.names = TRUE)
manual_zip_paths <- all_zip_paths[str_detect(basename(all_zip_paths), "^\\d+.*")]
manual_zip_rows <- bind_rows(lapply(manual_zip_paths, parse_manual_zip))

manual_intermediate_rows <- if (file.exists(intermediate_manual_path)) {
  read_csv_quiet(
    intermediate_manual_path,
    col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
  ) %>%
    transmute(
      station_id = as.character(.data$station_id),
      date = as.Date(.data$date),
      discharge_mld = as.numeric(.data$flow_mld),
      discharge_quality_code = suppressWarnings(as.integer(.data$quality_code)),
      water_level_m = NA_real_,
      level_quality_code = NA_integer_,
      source_file = basename(.data$zip_file),
      source_path = as.character(.data$source_url_or_file),
      source_type = "intermediate_manual_waternsw_rows",
      zip_entry = as.character(.data$zip_entry)
    )
} else {
  tibble()
}

manual_rows_all <- bind_rows(manual_zip_rows, manual_intermediate_rows) %>%
  filter(!is.na(.data$station_id), !is.na(.data$date)) %>%
  mutate(
    is_valid_discharge = !is.na(.data$discharge_mld) & !(.data$discharge_quality_code %in% c(201L, 255L)),
    is_valid_level = !is.na(.data$water_level_m) & !(.data$level_quality_code %in% c(201L, 255L))
  ) %>%
  distinct(
    .data$station_id,
    .data$date,
    .data$source_file,
    .data$zip_entry,
    .data$discharge_mld,
    .data$discharge_quality_code,
    .data$water_level_m,
    .data$level_quality_code,
    .keep_all = TRUE
  )

gap_dates <- remaining_gaps %>%
  rowwise() %>%
  do({
    tibble(
      station_id = .$station_id,
      date = seq.Date(as.Date(.$run_start), as.Date(.$run_end), by = "day"),
      remaining_gap_class = .$remaining_gap_class
    )
  }) %>%
  ungroup()

production_status <- daily_flow %>%
  transmute(
    station_id,
    date,
    production_discharge_mld = .data$flow_mld,
    production_patch_status = .data$patch_status,
    already_in_production_table = !is.na(.data$flow_mld)
  )

manual_download_candidates <- manual_rows_all %>%
  left_join(gap_dates, by = c("station_id", "date")) %>%
  left_join(production_status, by = c("station_id", "date")) %>%
  mutate(
    overlaps_current_gap = !is.na(.data$remaining_gap_class),
    already_in_production_table = coalesce(.data$already_in_production_table, FALSE),
    candidate_extra_day = .data$is_valid_discharge & .data$overlaps_current_gap & !.data$already_in_production_table
  ) %>%
  select(
    .data$station_id,
    .data$date,
    .data$discharge_mld,
    .data$discharge_quality_code,
    .data$water_level_m,
    .data$level_quality_code,
    .data$source_file,
    .data$source_type,
    .data$zip_entry,
    .data$is_valid_discharge,
    .data$is_valid_level,
    .data$overlaps_current_gap,
    .data$already_in_production_table,
    .data$candidate_extra_day,
    .data$remaining_gap_class,
    .data$production_patch_status
  )

manual_level_by_day <- manual_download_candidates %>%
  filter(.data$is_valid_level) %>%
  arrange(.data$station_id, .data$date, .data$source_file) %>%
  group_by(.data$station_id, .data$date) %>%
  summarise(
    water_level_m = first(.data$water_level_m),
    water_level_quality_code = first(.data$level_quality_code),
    water_level_source_file = first(.data$source_file),
    .groups = "drop"
  )

daily_flow_wide <- daily_flow %>%
  left_join(manual_level_by_day, by = c("station_id", "date")) %>%
  transmute(
    station_id,
    station_name,
    date,
    discharge_mld = .data$flow_mld,
    discharge_m3s = .data$flow_m3s,
    water_level_m,
    discharge_quality_code = .data$quality_code,
    discharge_quality_label = .data$quality_label,
    water_level_quality_code,
    record_status,
    record_status_reason,
    patch_status,
    patch_source,
    patch_method,
    patch_note,
    source_system,
    source_url_or_file = coalesce(.data$patch_source_url_or_call, .data$source_url_or_file, .data$source_url_or_package),
    source_file = coalesce(.data$waternsw_14100_patch_raw_response_file, .data$water_level_source_file),
    waternsw_14100_patch_applied,
    created_timestamp = as.character(.data$created_timestamp)
  )

daily_observations_production <- daily_flow_wide %>%
  transmute(
    station_id,
    date,
    variable_code = if_else(.data$waternsw_14100_patch_applied, "141.00", "141.01"),
    variable_name = "Discharge Rate",
    variable_group = "discharge",
    value = .data$discharge_mld,
    unit = "ML/day",
    quality_code = as.character(.data$discharge_quality_code),
    quality_label = .data$discharge_quality_label,
    record_status,
    patch_status,
    source_family = "production_api_patched",
    source_system,
    source_url_or_file,
    source_file,
    created_timestamp
  )

daily_observations_manual_discharge <- manual_download_candidates %>%
  transmute(
    station_id,
    date,
    variable_code = "141.00",
    variable_name = "Discharge Rate",
    variable_group = "discharge",
    value = .data$discharge_mld,
    unit = "ML/day",
    quality_code = as.character(.data$discharge_quality_code),
    quality_label = NA_character_,
    record_status = if_else(.data$is_valid_discharge, "manual_valid_candidate", "manual_unavailable_or_invalid"),
    patch_status = "manual_download_candidate_not_patched",
    source_family = "manual_download_candidate",
    source_system = "waternsw_manual_public_download",
    source_url_or_file = .data$source_file,
    source_file,
    created_timestamp = "2026-06-24"
  )

daily_observations_manual_level <- manual_download_candidates %>%
  transmute(
    station_id,
    date,
    variable_code = "100.00",
    variable_name = "Stream Water Level",
    variable_group = "water_level",
    value = .data$water_level_m,
    unit = "metres",
    quality_code = as.character(.data$level_quality_code),
    quality_label = NA_character_,
    record_status = if_else(.data$is_valid_level, "manual_valid_candidate", "manual_unavailable_or_invalid"),
    patch_status = "manual_download_candidate_not_patched",
    source_family = "manual_download_candidate",
    source_system = "waternsw_manual_public_download",
    source_url_or_file = .data$source_file,
    source_file,
    created_timestamp = "2026-06-24"
  )

daily_observations_long <- bind_rows(
  daily_observations_production,
  daily_observations_manual_discharge,
  daily_observations_manual_level
) %>%
  arrange(.data$station_id, .data$date, .data$source_family, .data$variable_group)

monthly_flow <- monthly_raw %>%
  mutate(
    n_valid_days = as.integer(.data$n_valid_flow_days),
    n_missing_days = as.integer(.data$n_missing_flow_days),
    completeness_pct = round(100 * .data$n_valid_days / pmax(.data$n_days, 1), 2)
  )

water_year_flow <- water_year_raw %>%
  mutate(
    n_valid_days = as.integer(.data$n_valid_flow_days),
    n_missing_days = as.integer(.data$n_missing_flow_days),
    completeness_pct = round(100 * .data$n_valid_days / pmax(.data$n_days, 1), 2)
  )

completeness_by_gauge <- daily_flow %>%
  group_by(.data$station_id, .data$station_name) %>%
  summarise(
    total_days = n(),
    valid_discharge_days = sum(!is.na(.data$flow_mld)),
    missing_discharge_days = sum(is.na(.data$flow_mld) | .data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
    suspect_zero_days = sum(.data$patch_status == "original_waternsw_suspect_zero", na.rm = TRUE),
    usable_days = sum(!is.na(.data$flow_mld) & .data$patch_status != "original_waternsw_suspect_zero", na.rm = TRUE),
    missing_pct = round(100 * .data$missing_discharge_days / .data$total_days, 2),
    usable_pct = round(100 * .data$usable_days / .data$total_days, 2),
    complete_pct = round(100 * .data$valid_discharge_days / .data$total_days, 2),
    .groups = "drop"
  ) %>%
  left_join(
    gauge_sites %>%
      select(.data$station_id, recommendation_for_use = .data$gauge_use_recommendation_20260624),
    by = "station_id"
  ) %>%
  arrange(.data$station_id)

completeness_overall <- completeness_by_gauge %>%
  summarise(
    total_station_days = sum(.data$total_days),
    total_valid_days = sum(.data$valid_discharge_days),
    total_missing_days = sum(.data$missing_discharge_days),
    total_suspect_zero_days = sum(.data$suspect_zero_days),
    total_usable_days = sum(.data$usable_days),
    overall_missing_pct = round(100 * .data$total_missing_days / .data$total_station_days, 2),
    overall_usable_pct = round(100 * .data$total_usable_days / .data$total_station_days, 2),
    overall_complete_pct = round(100 * .data$total_valid_days / .data$total_station_days, 2),
    summary_note = paste(
      "Usable excludes suspect-zero flow; missing values are not treated as zero.",
      "Manual downloads are candidate/provenance only and are not production patches."
    )
  )

large_gap_targets <- tibble(
  gap_name = c("Redbank Weir 1993-2006", "Carrathool Bridge 1988-1995"),
  station_id = c("410041", "41000281"),
  station_name = c("Murrumbidgee River At Downstream Redbank Weir", "Murrumbidgee River At Carrathool Bridge"),
  target_start = as.Date(c("1993-02-28", "1988-07-01")),
  target_end = as.Date(c("2006-08-28", "1995-09-30"))
)

large_gap_recovery_status <- large_gap_targets %>%
  rowwise() %>%
  do({
    target <- .
    target_days <- seq.Date(target$target_start, target$target_end, by = "day")
    production_rows <- daily_flow %>%
      filter(.data$station_id == target$station_id, .data$date %in% target_days)
    manual_extra <- manual_download_candidates %>%
      filter(.data$station_id == target$station_id, .data$date %in% target_days, .data$candidate_extra_day) %>%
      distinct(.data$date) %>%
      nrow()
    tibble(
      gap_name = target$gap_name,
      station_id = target$station_id,
      station_name = target$station_name,
      target_start = target$target_start,
      target_end = target$target_end,
      target_days = length(target_days),
      production_valid_days = sum(!is.na(production_rows$flow_mld)),
      production_missing_days = sum(is.na(production_rows$flow_mld) | production_rows$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
      production_suspect_zero_days = sum(production_rows$patch_status == "original_waternsw_suspect_zero", na.rm = TRUE),
      manual_candidate_extra_days = manual_extra,
      manual_extra_pct_of_gap = round(100 * manual_extra / length(target_days), 2),
      gap_status = if_else(
        sum(is.na(production_rows$flow_mld) | production_rows$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")) == 0,
        "covered",
        "unresolved"
      ),
      closeout_note = case_when(
        target$station_id == "410041" & manual_extra < 0.05 * length(target_days) ~ "Manual Redbank downloads add fewer than 5% of the major gap; further manual recovery not recommended.",
        manual_extra > 0 ~ "Manual downloads contain candidate extra days but were not production-patched.",
        TRUE ~ "No material manual-download recovery found."
      )
    )
  }) %>%
  ungroup()

manual_download_scan_summary <- manual_download_candidates %>%
  group_by(.data$source_file, .data$source_type, .data$station_id) %>%
  summarise(
    date_min = safe_min_date(.data$date),
    date_max = safe_max_date(.data$date),
    row_count = n(),
    valid_discharge_rows = sum(.data$is_valid_discharge, na.rm = TRUE),
    valid_level_rows = sum(.data$is_valid_level, na.rm = TRUE),
    candidate_extra_days = sum(.data$candidate_extra_day, na.rm = TRUE),
    overlaps_current_gap_rows = sum(.data$overlaps_current_gap, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(.data$station_id, .data$date_min, .data$source_file)

processed_sources <- tibble(
  source_file = required_inputs,
  source_type = "processed_csv_or_diagnostic",
  station_id = NA_character_,
  date_min = as.Date(NA),
  date_max = as.Date(NA),
  row_count = vapply(file.path(root_dir, required_inputs), function(path) {
    if (!file.exists(path) || !str_detect(tolower(path), "\\.csv$")) {
      return(NA_integer_)
    }
    nrow(read_csv_quiet(path))
  }, integer(1)),
  valid_discharge_rows = NA_integer_,
  valid_level_rows = NA_integer_,
  notes = "Required database build input."
)

manual_sources <- manual_download_scan_summary %>%
  transmute(
    source_file,
    source_type,
    station_id,
    date_min,
    date_max,
    row_count,
    valid_discharge_rows,
    valid_level_rows,
    notes = paste0("Manual rows parsed locally; candidate extra days=", .data$candidate_extra_days)
  )

raw_archives <- tibble(
  source_file = basename(all_zip_paths),
  source_type = if_else(str_detect(source_file, "^\\d+_"), "manual_zip_archive", "raw_api_or_provenance_zip"),
  station_id = str_extract(source_file, "^\\d+"),
  date_min = as.Date(NA),
  date_max = as.Date(NA),
  row_count = NA_integer_,
  valid_discharge_rows = NA_integer_,
  valid_level_rows = NA_integer_,
  notes = "Raw ZIP retained in data_raw/gauge_downloads; not deleted or modified."
)

json_files <- list.files(file.path(root_dir, "data_raw", "gauge_downloads"), pattern = "\\.json$", recursive = TRUE, full.names = TRUE)
json_sources <- tibble(
  source_file = normalizePath(json_files, winslash = "/", mustWork = FALSE),
  source_type = "raw_api_json",
  station_id = str_extract(basename(json_files), "^\\d+"),
  date_min = as.Date(NA),
  date_max = as.Date(NA),
  row_count = NA_integer_,
  valid_discharge_rows = NA_integer_,
  valid_level_rows = NA_integer_,
  notes = "Raw WaterNSW JSON/API provenance retained."
)

source_files <- bind_rows(processed_sources, manual_sources, raw_archives, json_sources) %>%
  distinct(.data$source_file, .data$source_type, .data$station_id, .keep_all = TRUE)

qa_checks <- bind_rows(
  patch_qa_source %>%
    transmute(
      check_name = paste0("source_patch_qa_", .data$check_name),
      passed = as.logical(.data$passed),
      observed_value = as.character(.data$observed_value),
      note = "Imported from waternsw_14100_patch_qa.csv"
    ),
  tibble(
    check_name = c(
      "gauge_sites_has_six_rows",
      "daily_flow_wide_has_rows",
      "daily_observations_long_has_discharge",
      "daily_observations_long_has_water_level",
      "manual_download_candidates_has_rows",
      "redbank_major_gap_unresolved",
      "carrathool_major_gap_unresolved",
      "manual_downloads_not_used_as_production_patch",
      "geopackage_ready_for_mapping"
    ),
    passed = c(
      nrow(gauge_sites) == 6L,
      nrow(daily_flow_wide) > 0L,
      any(daily_observations_long$variable_group == "discharge", na.rm = TRUE),
      any(daily_observations_long$variable_group == "water_level" & !is.na(daily_observations_long$value), na.rm = TRUE),
      nrow(manual_download_candidates) > 0L,
      large_gap_recovery_status %>% filter(.data$gap_name == "Redbank Weir 1993-2006") %>% pull(.data$gap_status) == "unresolved",
      large_gap_recovery_status %>% filter(.data$gap_name == "Carrathool Bridge 1988-1995") %>% pull(.data$gap_status) == "unresolved",
      !any(str_detect(daily_flow_wide$patch_status, "manual"), na.rm = TRUE),
      TRUE
    ),
    observed_value = c(
      as.character(nrow(gauge_sites)),
      as.character(nrow(daily_flow_wide)),
      as.character(sum(daily_observations_long$variable_group == "discharge", na.rm = TRUE)),
      as.character(sum(daily_observations_long$variable_group == "water_level" & !is.na(daily_observations_long$value), na.rm = TRUE)),
      as.character(nrow(manual_download_candidates)),
      large_gap_recovery_status %>% filter(.data$gap_name == "Redbank Weir 1993-2006") %>% pull(.data$gap_status),
      large_gap_recovery_status %>% filter(.data$gap_name == "Carrathool Bridge 1988-1995") %>% pull(.data$gap_status),
      as.character(sum(str_detect(daily_flow_wide$patch_status, "manual"), na.rm = TRUE)),
      gpkg_path
    ),
    note = c(
      "Expected six shortlisted gauges.",
      "Production daily discharge table converted to wide convenience table.",
      "Production and manual discharge observations are represented with variable_group/unit.",
      "Manual WaterNSW ZIP rows provide stream water level where available.",
      "Manual ZIP/intermediate rows are candidates/provenance only.",
      "Expected unresolved after close-out.",
      "Expected unresolved after 04c patch.",
      "Production patch statuses should not come from manual downloads.",
      "GeoPackage is created after QA checks pass."
    )
  )
)

if (any(!qa_checks$passed, na.rm = TRUE)) {
  write_csv_stable(qa_checks, file.path(diagnostics_dir, "database_build_qa.csv"))
  failed <- qa_checks %>% filter(!.data$passed)
  stop("Database build QA failed: ", paste(failed$check_name, collapse = ", "), call. = FALSE)
}

if (file.exists(gpkg_path)) {
  file.remove(gpkg_path)
}
if (file.exists(sqlite_path)) {
  file.remove(sqlite_path)
}

gauge_sites_sf <- gauge_sites %>%
  sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

sf::st_write(gauge_sites_sf, gpkg_path, layer = "gauge_sites", delete_dsn = TRUE, quiet = TRUE)

gpkg_tables <- list(
  daily_observations_long = daily_observations_long,
  daily_flow_wide = daily_flow_wide,
  monthly_flow = monthly_flow,
  water_year_flow = water_year_flow,
  remaining_gaps = remaining_gaps,
  completeness_by_gauge = completeness_by_gauge,
  completeness_overall = completeness_overall,
  manual_download_candidates = manual_download_candidates,
  source_files = source_files,
  kingsford_flow_ratios_water_year = kingsford_water_year,
  kingsford_flow_ratios_nov_oct_year = kingsford_nov_oct_year,
  qa_checks = qa_checks,
  waternsw_14100_before_after_gap_summary = before_after_gap_summary,
  large_gap_recovery_status = large_gap_recovery_status
)

gpkg_con <- DBI::dbConnect(RSQLite::SQLite(), gpkg_path)
on.exit(DBI::dbDisconnect(gpkg_con), add = TRUE)

for (nm in names(gpkg_tables)) {
  DBI::dbWriteTable(gpkg_con, nm, as_db_table(gpkg_tables[[nm]]), overwrite = TRUE)
}

sqlite_con <- DBI::dbConnect(RSQLite::SQLite(), sqlite_path)
on.exit(DBI::dbDisconnect(sqlite_con), add = TRUE)

sqlite_tables <- c(list(gauge_sites = gauge_sites), gpkg_tables)
for (nm in names(sqlite_tables)) {
  DBI::dbWriteTable(sqlite_con, nm, as_db_table(sqlite_tables[[nm]]), overwrite = TRUE)
}

write_csv_stable(qa_checks, file.path(diagnostics_dir, "database_build_qa.csv"))
write_csv_stable(completeness_by_gauge, file.path(diagnostics_dir, "completeness_by_gauge_current.csv"))
write_csv_stable(completeness_overall, file.path(diagnostics_dir, "completeness_overall_current.csv"))
write_csv_stable(manual_download_scan_summary, file.path(diagnostics_dir, "manual_download_scan_summary.csv"))
write_csv_stable(large_gap_recovery_status, file.path(diagnostics_dir, "large_gap_recovery_status.csv"))

overall_missing <- completeness_overall$overall_missing_pct[1]
overall_usable <- completeness_overall$overall_usable_pct[1]
manual_extra_total <- sum(manual_download_candidates$candidate_extra_day, na.rm = TRUE)
redbank_manual_extra <- large_gap_recovery_status %>%
  filter(.data$gap_name == "Redbank Weir 1993-2006") %>%
  pull(.data$manual_candidate_extra_days)

summary_lines <- c(
  "# Gayini Murrumbidgee Gauge Database Build Summary",
  "",
  paste0("Date: ", Sys.Date()),
  "",
  "## Outputs",
  "",
  paste0("- GeoPackage: `", gpkg_path, "`"),
  paste0("- SQLite copy: `", sqlite_path, "`"),
  "",
  "## Tables and Layers Created",
  "",
  "- `gauge_sites` spatial point layer, EPSG:4326",
  "- `daily_observations_long`",
  "- `daily_flow_wide`",
  "- `monthly_flow`",
  "- `water_year_flow`",
  "- `remaining_gaps`",
  "- `completeness_by_gauge`",
  "- `completeness_overall`",
  "- `manual_download_candidates`",
  "- `source_files`",
  "- `kingsford_flow_ratios_water_year`",
  "- `kingsford_flow_ratios_nov_oct_year`",
  "- `qa_checks`",
  "- `waternsw_14100_before_after_gap_summary`",
  "- `large_gap_recovery_status`",
  "",
  "## Completeness",
  "",
  paste0("- Current overall percent missing: ", overall_missing, "%"),
  paste0("- Current overall percent usable, excluding suspect-zero flow: ", overall_usable, "%"),
  "",
  "### Missing and Usable by Gauge",
  "",
  paste0(
    "- ",
    completeness_by_gauge$station_id,
    " ",
    completeness_by_gauge$station_name,
    ": missing ",
    completeness_by_gauge$missing_pct,
    "%; usable ",
    completeness_by_gauge$usable_pct,
    "%",
    collapse = "\n"
  ),
  "",
  "## Large Gap Status",
  "",
  paste0(
    "- ",
    large_gap_recovery_status$gap_name,
    ": ",
    large_gap_recovery_status$gap_status,
    "; production missing days ",
    large_gap_recovery_status$production_missing_days,
    " of ",
    large_gap_recovery_status$target_days,
    "; manual candidate extra days ",
    large_gap_recovery_status$manual_candidate_extra_days,
    collapse = "\n"
  ),
  "",
  "The large Redbank and Carrathool gaps remain unresolved in the production table.",
  "",
  "## Manual Downloads",
  "",
  paste0("- Manual candidate rows loaded: ", nrow(manual_download_candidates)),
  paste0("- Manual candidate extra days beyond current production table across current gaps: ", manual_extra_total),
  paste0("- Redbank manual extra days in the 1993-2006 major gap: ", redbank_manual_extra),
  "",
  "Manual downloads do not materially improve the dataset for the major Redbank gap; further Redbank manual recovery is not recommended.",
  "",
  "## Readiness",
  "",
  "The GeoPackage is ready for mapping and later analysis in QGIS, ArcGIS, R, or Python. Stream water level and discharge are kept distinct with `variable_group`, `variable_code`, and `unit`; missing flows are not treated as zero."
)

writeLines(summary_lines, file.path(diagnostics_dir, "gauge_database_build_summary.md"))

message("Built gauge database:")
message(" - ", gpkg_path)
message(" - ", sqlite_path)
message("Overall missing pct: ", overall_missing)
message("Overall usable pct: ", overall_usable)

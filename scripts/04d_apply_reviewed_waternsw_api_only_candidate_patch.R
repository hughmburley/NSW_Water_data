#!/usr/bin/env Rscript

## Prepared but intentionally guarded.
## Applies the reviewed WaterNSW API-only 100.00 -> 141.00 candidate patch
## only after the review package has been accepted.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

run_patch <- tolower(Sys.getenv("RUN_REVIEWED_WATERNSW_API_PATCH", unset = "false")) %in% c("true", "1", "yes")
if (!run_patch) {
  stop(
    paste(
      "Prepared script only. No patch has been applied.",
      "To run after review acceptance, set RUN_REVIEWED_WATERNSW_API_PATCH=true and re-run this script."
    ),
    call. = FALSE
  )
}

required_packages <- c("dplyr", "lubridate", "magrittr", "readr", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(magrittr)
  library(readr)
  library(stringr)
  library(tibble)
  library(tidyr)
})

source(file.path(root_dir, "R/gauge_patching_functions.R"))

normalise_waternsw_variable <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    stringr::str_detect(as.character(x), "^\\d+(\\.\\d+)?$") ~ sprintf("%.2f", as.numeric(as.character(x))),
    TRUE ~ as.character(x)
  )
}

review_dir <- file.path(root_dir, "Output", "diagnostics", "waternsw_api_only_gap_patch_review")
candidate_path <- file.path(review_dir, "api_only_candidate_patch_table.csv")
base_daily_path <- file.path(root_dir, "data_processed", "murrumbidgee_daily_flow_patched.csv")

required_paths <- c(candidate_path, base_daily_path)
missing_paths <- required_paths[!file.exists(required_paths)]
if (length(missing_paths) > 0) {
  stop("Missing required patch input(s): ", paste(missing_paths, collapse = "; "))
}

today_stamp <- format(Sys.Date(), "%Y%m%d")

patched_daily_out <- file.path(
  root_dir,
  "data_processed",
  paste0("murrumbidgee_daily_flow_patched_api_only_", today_stamp, ".csv")
)
patched_monthly_out <- file.path(
  root_dir,
  "data_processed",
  paste0("murrumbidgee_monthly_flow_patched_api_only_", today_stamp, ".csv")
)
patched_water_year_out <- file.path(
  root_dir,
  "data_processed",
  paste0("murrumbidgee_water_year_flow_patched_api_only_", today_stamp, ".csv")
)
patch_qa_out <- file.path(
  review_dir,
  paste0("api_only_patch_application_qa_", today_stamp, ".csv")
)
patch_summary_out <- file.path(
  review_dir,
  paste0("api_only_patch_application_summary_", today_stamp, ".csv")
)

candidate <- readr::read_csv(
  candidate_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character(), date = readr::col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    varfrom_variable = normalise_waternsw_variable(.data$varfrom_variable),
    varto_variable = normalise_waternsw_variable(.data$varto_variable),
    alternate_14100_flow_mld = as.numeric(.data$alternate_14100_flow_mld),
    alternate_14100_flow_m3s = as.numeric(.data$alternate_14100_flow_m3s)
  )

base_daily <- readr::read_csv(
  base_daily_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character(), date = readr::col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    month_start = as.Date(.data$month_start),
    flow_mld = as.numeric(.data$flow_mld),
    flow_m3s = as.numeric(.data$flow_m3s)
  )

candidate_duplicates <- candidate %>%
  count(.data$station_id, .data$date, name = "n") %>%
  filter(.data$n > 1)

candidate_qa <- tibble(
  check_name = c(
    "candidate_table_has_4782_rows",
    "all_rows_are_api_only_broad_saved_json",
    "all_rows_have_varfrom_10000",
    "all_rows_have_varto_14100",
    "all_rows_have_varto_units_megalitres_per_day",
    "no_duplicate_candidate_station_date_rows",
    "all_rows_use_direct_api_date_convention",
    "no_candidate_original_14101_value_present"
  ),
  passed = c(
    nrow(candidate) == 4782L,
    all(candidate$source_system == "waternsw_realtime_api_broad_10000_14100_saved_json", na.rm = FALSE),
    all(candidate$varfrom_variable == "100.00", na.rm = FALSE),
    all(candidate$varto_variable == "141.00", na.rm = FALSE),
    all(stringr::str_detect(stringr::str_to_lower(candidate$varto_units), "megalitres/day|ml/day|ml/d"), na.rm = FALSE),
    nrow(candidate_duplicates) == 0L,
    all(candidate$date_convention_for_patch == "direct_api_date", na.rm = FALSE),
    all(is.na(candidate$original_14101_flow_mld))
  ),
  observed_value = c(
    as.character(nrow(candidate)),
    paste(sort(unique(candidate$source_system)), collapse = "; "),
    paste(sort(unique(candidate$varfrom_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_units)), collapse = "; "),
    as.character(nrow(candidate_duplicates)),
    paste(sort(unique(candidate$date_convention_for_patch)), collapse = "; "),
    paste0("non_missing_original_14101_rows=", sum(!is.na(candidate$original_14101_flow_mld)))
  )
)

daily_joined <- base_daily %>%
  left_join(
    candidate %>%
      select(
        .data$station_id,
        .data$date,
        api_only_issue_id = .data$issue_id,
        api_only_flow_mld = .data$alternate_14100_flow_mld,
        api_only_flow_m3s = .data$alternate_14100_flow_m3s,
        api_only_quality_code = .data$alternate_14100_quality_code,
        api_only_quality_label = .data$alternate_14100_quality_label,
        api_only_varfrom_variable = .data$varfrom_variable,
        api_only_varfrom_name = .data$varfrom_name,
        api_only_varfrom_units = .data$varfrom_units,
        api_only_varto_variable = .data$varto_variable,
        api_only_varto_name = .data$varto_name,
        api_only_varto_units = .data$varto_units,
        api_only_date_convention = .data$date_convention_for_patch,
        api_only_source_system = .data$source_system,
        api_only_source_url = .data$source_url,
        api_only_raw_response_file = .data$raw_response_file,
        api_only_candidate_patch_method = .data$candidate_patch_method,
        api_only_candidate_patch_status = .data$candidate_patch_status
      ),
    by = c("station_id", "date")
  ) %>%
  mutate(apply_api_only_patch = !is.na(.data$api_only_flow_mld))

candidate_join_check <- candidate %>%
  anti_join(base_daily %>% select(.data$station_id, .data$date), by = c("station_id", "date"))

would_overwrite_existing_valid <- daily_joined %>%
  filter(.data$apply_api_only_patch, !is.na(.data$flow_mld))

target_status_check <- daily_joined %>%
  filter(.data$apply_api_only_patch) %>%
  mutate(
    target_is_missing_original = is.na(.data$flow_mld) &
      (.data$is_missing %in% TRUE | .data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing"))
  )

patch_application_qa <- tibble(
  check_name = c(
    "every_candidate_has_matching_daily_row",
    "no_candidate_would_overwrite_nonmissing_flow",
    "all_candidate_targets_are_missing_daily_records",
    "candidate_rows_to_apply_equal_4782"
  ),
  passed = c(
    nrow(candidate_join_check) == 0L,
    nrow(would_overwrite_existing_valid) == 0L,
    all(target_status_check$target_is_missing_original, na.rm = FALSE),
    sum(daily_joined$apply_api_only_patch, na.rm = TRUE) == 4782L
  ),
  observed_value = c(
    as.character(nrow(candidate_join_check)),
    as.character(nrow(would_overwrite_existing_valid)),
    paste0("non_missing_or_unexpected_targets=", sum(!target_status_check$target_is_missing_original, na.rm = TRUE)),
    as.character(sum(daily_joined$apply_api_only_patch, na.rm = TRUE))
  )
)

qa_checks <- bind_rows(candidate_qa, patch_application_qa)
readr::write_csv(qa_checks, patch_qa_out, na = "")

failed_checks <- qa_checks %>%
  filter(!.data$passed)

if (nrow(failed_checks) > 0) {
  stop(
    "Reviewed WaterNSW API-only candidate patch QA failed before writing patched products:\n",
    paste0(" - ", failed_checks$check_name, ": ", failed_checks$observed_value, collapse = "\n"),
    call. = FALSE
  )
}

patched_daily <- daily_joined %>%
  mutate(
    original_flow_mld = dplyr::coalesce(.data$original_flow_mld, .data$flow_mld),
    original_flow_m3s = dplyr::coalesce(.data$original_flow_m3s, .data$flow_m3s),
    flow_mld = if_else(.data$apply_api_only_patch, .data$api_only_flow_mld, .data$flow_mld),
    flow_m3s = if_else(.data$apply_api_only_patch, .data$api_only_flow_m3s, .data$flow_m3s),
    value_raw = if_else(.data$apply_api_only_patch, .data$api_only_flow_mld, as.numeric(.data$value_raw)),
    unit_raw = if_else(.data$apply_api_only_patch, "Megalitres/Day", .data$unit_raw),
    quality_code = if_else(.data$apply_api_only_patch, as.character(.data$api_only_quality_code), as.character(.data$quality_code)),
    quality_label = if_else(.data$apply_api_only_patch, .data$api_only_quality_label, .data$quality_label),
    is_missing = if_else(.data$apply_api_only_patch, FALSE, .data$is_missing),
    is_provisional = if_else(.data$apply_api_only_patch, FALSE, .data$is_provisional),
    is_estimated = if_else(.data$apply_api_only_patch, FALSE, .data$is_estimated),
    patch_status = if_else(
      .data$apply_api_only_patch,
      "filled_from_waternsw_api_broad_10000_14100",
      .data$patch_status
    ),
    patch_source = if_else(
      .data$apply_api_only_patch,
      "waternsw_realtime_api_broad_10000_14100_saved_json",
      .data$patch_source
    ),
    patch_source_url_or_call = if_else(
      .data$apply_api_only_patch,
      .data$api_only_source_url,
      .data$patch_source_url_or_call
    ),
    patch_method = if_else(
      .data$apply_api_only_patch,
      "reviewed_api_only_saved_json_candidate_patch_direct_api_date",
      .data$patch_method
    ),
    patch_note = if_else(
      .data$apply_api_only_patch,
      paste(
        "Filled missing original 141.01 daily record from reviewed WaterNSW API-only broad route.",
        "Route provenance: varfrom 100.00 Stream Water Level to varto 141.00 Discharge Rate, ML/day.",
        "Manual WaterNSW downloads were validation-only."
      ),
      .data$patch_note
    ),
    api_only_patch_applied = .data$apply_api_only_patch,
    api_only_patch_issue_id = if_else(.data$apply_api_only_patch, .data$api_only_issue_id, NA_character_),
    api_only_patch_varfrom_variable = if_else(.data$apply_api_only_patch, .data$api_only_varfrom_variable, NA_character_),
    api_only_patch_varfrom_name = if_else(.data$apply_api_only_patch, .data$api_only_varfrom_name, NA_character_),
    api_only_patch_varfrom_units = if_else(.data$apply_api_only_patch, .data$api_only_varfrom_units, NA_character_),
    api_only_patch_varto_variable = if_else(.data$apply_api_only_patch, .data$api_only_varto_variable, NA_character_),
    api_only_patch_varto_name = if_else(.data$apply_api_only_patch, .data$api_only_varto_name, NA_character_),
    api_only_patch_varto_units = if_else(.data$apply_api_only_patch, .data$api_only_varto_units, NA_character_),
    api_only_patch_date_convention = if_else(.data$apply_api_only_patch, .data$api_only_date_convention, NA_character_),
    api_only_patch_raw_response_file = if_else(.data$apply_api_only_patch, .data$api_only_raw_response_file, NA_character_)
  ) %>%
  select(
    -starts_with("api_only_flow_"),
    -starts_with("api_only_quality_"),
    -starts_with("api_only_varfrom_"),
    -starts_with("api_only_varto_"),
    -starts_with("api_only_source_"),
    -starts_with("api_only_candidate_"),
    -starts_with("api_only_raw_response_file"),
    -starts_with("api_only_date_convention"),
    -starts_with("api_only_issue_id"),
    -starts_with("apply_api_only_patch")
  )

post_patch_qa <- tibble(
  check_name = c(
    "patched_daily_has_no_duplicate_station_date_rows",
    "patched_daily_applied_4782_api_only_rows",
    "patched_daily_has_no_negative_flow_values",
    "patched_daily_no_applied_rows_missing_flow",
    "patched_daily_preserves_existing_noncandidate_rows"
  ),
  passed = c(
    patched_daily %>%
      count(.data$station_id, .data$date, name = "n") %>%
      filter(.data$n > 1) %>%
      nrow() == 0L,
    sum(patched_daily$api_only_patch_applied, na.rm = TRUE) == 4782L,
    !any(patched_daily$flow_mld < 0, na.rm = TRUE),
    !any(patched_daily$api_only_patch_applied & is.na(patched_daily$flow_mld), na.rm = TRUE),
    nrow(would_overwrite_existing_valid) == 0L
  ),
  observed_value = c(
    "checked",
    as.character(sum(patched_daily$api_only_patch_applied, na.rm = TRUE)),
    paste0("negative_rows=", sum(patched_daily$flow_mld < 0, na.rm = TRUE)),
    paste0("applied_missing_rows=", sum(patched_daily$api_only_patch_applied & is.na(patched_daily$flow_mld), na.rm = TRUE)),
    paste0("pre_patch_overwrite_rows=", nrow(would_overwrite_existing_valid))
  )
)

all_qa <- bind_rows(qa_checks, post_patch_qa)
readr::write_csv(all_qa, patch_qa_out, na = "")

failed_post_checks <- all_qa %>%
  filter(!.data$passed)

if (nrow(failed_post_checks) > 0) {
  stop(
    "Reviewed WaterNSW API-only patch QA failed after patch construction; no summary products written:\n",
    paste0(" - ", failed_post_checks$check_name, ": ", failed_post_checks$observed_value, collapse = "\n"),
    call. = FALSE
  )
}

patched_monthly <- summarise_patched_monthly(patched_daily)
patched_water_year <- summarise_patched_water_year(patched_daily)

patch_summary <- patched_daily %>%
  group_by(.data$station_id, .data$station_name, .data$patch_status) %>%
  summarise(n_days = dplyr::n(), .groups = "drop") %>%
  arrange(.data$station_id, .data$patch_status)

readr::write_csv(patched_daily, patched_daily_out, na = "")
readr::write_csv(patched_monthly, patched_monthly_out, na = "")
readr::write_csv(patched_water_year, patched_water_year_out, na = "")
readr::write_csv(patch_summary, patch_summary_out, na = "")

message("Wrote reviewed WaterNSW API-only patched products:")
message(" - ", patched_daily_out)
message(" - ", patched_monthly_out)
message(" - ", patched_water_year_out)
message("QA:")
message(" - ", patch_qa_out)

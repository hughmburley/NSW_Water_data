#!/usr/bin/env Rscript

## Finalise the reviewed WaterNSW 141.00 broad reparse patch.
## Source of truth: Task 04c saved-json broad route, varfrom 100.00 -> varto 141.00.
## No API calls, no manual ZIP/CSV production patching, no raw JSON deletion.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "ggplot2", "lubridate", "magrittr", "readr", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(lubridate)
  library(magrittr)
  library(readr)
  library(stringr)
  library(tibble)
  library(tidyr)
})

source(file.path(root_dir, "R", "gauge_summary_functions.R"))
source(file.path(root_dir, "R", "gauge_patching_functions.R"))

diagnostics_dir <- file.path(root_dir, "Output", "diagnostics")
figures_dir <- file.path(root_dir, "Output", "figures")
processed_dir <- file.path(root_dir, "data_processed")
review_dir <- file.path(diagnostics_dir, "waternsw_api_only_gap_patch_review")
false_negative_archive_dir <- file.path(diagnostics_dir, "archive_false_negative_04b")
presentation_dir <- file.path(root_dir, "Output", "presentation_inputs")

dir.create(review_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(false_negative_archive_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(presentation_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

read_csv_quiet <- function(path, ...) {
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE, ...)
}

write_csv_stable <- function(x, path) {
  readr::write_csv(x, path, na = "")
  invisible(path)
}

normalise_waternsw_variable <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    stringr::str_detect(as.character(x), "^\\d+(\\.\\d+)?$") ~ sprintf("%.2f", as.numeric(as.character(x))),
    TRUE ~ as.character(x)
  )
}

copy_if_exists <- function(from, to_dir) {
  if (!file.exists(from)) {
    return(FALSE)
  }
  file.copy(from, file.path(to_dir, basename(from)), overwrite = TRUE)
}

archive_if_exists <- function(from, to_dir) {
  if (!file.exists(from)) {
    return(FALSE)
  }
  to <- file.path(to_dir, basename(from))
  file.copy(from, to, overwrite = TRUE)
  if (file.exists(to)) {
    file.remove(from)
  }
}

remove_empty_dir_if_safe <- function(path) {
  if (!dir.exists(path)) {
    return(tibble(path = path, action = "already_absent", n_children = 0L))
  }
  children <- list.files(path, all.files = TRUE, no.. = TRUE, recursive = FALSE, full.names = TRUE)
  if (length(children) == 0) {
    unlink(path, recursive = FALSE, force = FALSE)
    return(tibble(path = path, action = "removed_empty_directory", n_children = 0L))
  }
  readme_path <- file.path(path, "README.md")
  if (!file.exists(readme_path)) {
    writeLines(
      c(
        "# Folder retained",
        "",
        "This folder was not empty during Task 04d cleanup, so it was retained.",
        "Review contents before removing or repurposing it."
      ),
      readme_path
    )
  }
  tibble(path = path, action = "retained_with_readme", n_children = length(children))
}

## 1-3. Promote successful 04c outputs and archive false-negative 04b outputs.

successful_04c_files <- c(
  "waternsw_14100_broad_candidate_patch_table.csv",
  "waternsw_14100_broad_gap_candidate_summary.csv",
  "waternsw_14100_broad_reparse_valid_days.csv",
  "waternsw_14100_manual_validation_convention_summary.csv",
  "waternsw_14100_manual_validation_direct_vs_shifted.csv",
  "waternsw_14100_broad_reparse_summary.md"
)

successful_04c_manifest <- tibble(
  file_name = successful_04c_files,
  source_path = file.path(diagnostics_dir, successful_04c_files),
  review_path = file.path(review_dir, successful_04c_files),
  copied = vapply(file.path(diagnostics_dir, successful_04c_files), copy_if_exists, logical(1), to_dir = review_dir)
)

missing_04c_files <- successful_04c_manifest %>%
  filter(!.data$copied)

if (nrow(missing_04c_files) > 0) {
  stop(
    "Missing required successful 04c output(s): ",
    paste(missing_04c_files$file_name, collapse = ", "),
    call. = FALSE
  )
}

write_csv_stable(successful_04c_manifest, file.path(review_dir, "successful_04c_review_manifest.csv"))

false_negative_04b_files <- c(
  "waternsw_14100_candidate_patch_table.csv",
  "waternsw_14100_gap_retry_valid_days.csv",
  "waternsw_14100_vs_existing_14101_comparison.csv",
  "waternsw_14100_gap_retry_summary.md",
  "waternsw_14100_gap_retry_attempt_log.csv",
  "waternsw_14100_gap_retry_raw_index.csv"
)

false_negative_manifest <- tibble(
  file_name = false_negative_04b_files,
  original_path = file.path(diagnostics_dir, false_negative_04b_files),
  archive_path = file.path(false_negative_archive_dir, false_negative_04b_files),
  archived = vapply(file.path(diagnostics_dir, false_negative_04b_files), archive_if_exists, logical(1), to_dir = false_negative_archive_dir),
  reason = "False-negative Task 04b exact-route output superseded by successful Task 04c broad 100.00 -> 141.00 reparse."
)

write_csv_stable(false_negative_manifest, file.path(false_negative_archive_dir, "archive_false_negative_04b_manifest.csv"))

writeLines(
  c(
    "# False-negative 04b archive",
    "",
    "These diagnostics are retained only as historical evidence from the earlier WaterNSW 141.00 exact-route retry.",
    "",
    "They are superseded by Task 04c broad saved-json outputs using `varfrom = 100.00` and `varto = 141.00`.",
    "Do not use these archived 04b files as current patch inputs.",
    "",
    "Raw WaterNSW JSON/API provenance under `data_raw/gauge_downloads/` has not been deleted."
  ),
  file.path(false_negative_archive_dir, "README_archive_false_negative_04b.md")
)

## 4. Remove unused empty folders only when safe.

cleanup_manifest <- bind_rows(
  remove_empty_dir_if_safe(file.path(root_dir, "Output", "csv")),
  remove_empty_dir_if_safe(file.path(root_dir, "archive")),
  remove_empty_dir_if_safe(file.path(root_dir, "docs", "methods")),
  remove_empty_dir_if_safe(file.path(root_dir, "docs", "references"))
)

write_csv_stable(cleanup_manifest, file.path(diagnostics_dir, "empty_folder_cleanup_manifest_04d.csv"))

## 5-6. Apply reviewed WaterNSW 141.00 candidate patch.

candidate_path <- file.path(review_dir, "waternsw_14100_broad_candidate_patch_table.csv")
record_status_path <- file.path(processed_dir, "murrumbidgee_daily_flow_record_status.csv")
shortlist_path <- file.path(processed_dir, "candidate_gauge_shortlist.csv")
manual_validation_summary_path <- file.path(review_dir, "waternsw_14100_manual_validation_convention_summary.csv")

required_inputs <- c(candidate_path, record_status_path, shortlist_path, manual_validation_summary_path)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop("Missing required 04d input(s): ", paste(missing_inputs, collapse = "; "), call. = FALSE)
}

candidate <- read_csv_quiet(
  candidate_path,
  col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    varfrom_variable = normalise_waternsw_variable(.data$varfrom_variable),
    varto_variable = normalise_waternsw_variable(.data$varto_variable),
    alternate_14100_flow_mld = as.numeric(.data$alternate_14100_flow_mld),
    alternate_14100_flow_m3s = as.numeric(.data$alternate_14100_flow_m3s),
    original_14101_flow_mld = as.numeric(.data$original_14101_flow_mld)
  )

manual_validation_summary <- read_csv_quiet(manual_validation_summary_path)

direct_matches <- manual_validation_summary %>%
  filter(.data$date_convention == "direct_api_date") %>%
  pull(.data$values_matching_within_0_01_mld) %>%
  as.integer()

shifted_matches <- manual_validation_summary %>%
  filter(.data$date_convention == "api_date_plus_1_day") %>%
  pull(.data$values_matching_within_0_01_mld) %>%
  as.integer()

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
    "no_candidate_original_14101_value_present",
    "manual_validation_supports_direct_api_date"
  ),
  passed = c(
    nrow(candidate) == 4782L,
    all(candidate$source_system == "waternsw_realtime_api_broad_10000_14100_saved_json", na.rm = FALSE),
    all(candidate$varfrom_variable == "100.00", na.rm = FALSE),
    all(candidate$varto_variable == "141.00", na.rm = FALSE),
    all(stringr::str_detect(stringr::str_to_lower(candidate$varto_units), "megalitres/day|ml/day|ml/d"), na.rm = FALSE),
    nrow(candidate_duplicates) == 0L,
    all(candidate$date_convention_for_patch == "direct_api_date", na.rm = FALSE),
    all(is.na(candidate$original_14101_flow_mld)),
    length(direct_matches) == 1L && length(shifted_matches) == 1L && direct_matches > shifted_matches
  ),
  observed_value = c(
    as.character(nrow(candidate)),
    paste(sort(unique(candidate$source_system)), collapse = "; "),
    paste(sort(unique(candidate$varfrom_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_units)), collapse = "; "),
    as.character(nrow(candidate_duplicates)),
    paste(sort(unique(candidate$date_convention_for_patch)), collapse = "; "),
    paste0("non_missing_original_14101_rows=", sum(!is.na(candidate$original_14101_flow_mld))),
    paste0("direct_matches=", direct_matches, "; shifted_matches=", shifted_matches)
  )
)

record_daily <- read_csv_quiet(
  record_status_path,
  col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    month_start = as.Date(.data$month_start),
    flow_mld = as.numeric(.data$flow_mld),
    flow_m3s = as.numeric(.data$flow_m3s)
  )

base_patched <- make_patched_daily(record_daily)

candidate_join_misses <- candidate %>%
  anti_join(base_patched %>% select(.data$station_id, .data$date), by = c("station_id", "date"))

patch_joined <- base_patched %>%
  left_join(
    candidate %>%
      select(
        .data$station_id,
        .data$date,
        waternsw_14100_issue_id = .data$issue_id,
        waternsw_14100_flow_mld = .data$alternate_14100_flow_mld,
        waternsw_14100_flow_m3s = .data$alternate_14100_flow_m3s,
        waternsw_14100_quality_code = .data$alternate_14100_quality_code,
        waternsw_14100_quality_label = .data$alternate_14100_quality_label,
        waternsw_14100_varfrom_variable = .data$varfrom_variable,
        waternsw_14100_varfrom_name = .data$varfrom_name,
        waternsw_14100_varfrom_units = .data$varfrom_units,
        waternsw_14100_varto_variable = .data$varto_variable,
        waternsw_14100_varto_name = .data$varto_name,
        waternsw_14100_varto_units = .data$varto_units,
        waternsw_14100_date_convention = .data$date_convention_for_patch,
        waternsw_14100_source_system = .data$source_system,
        waternsw_14100_source_url = .data$source_url,
        waternsw_14100_raw_response_file = .data$raw_response_file,
        waternsw_14100_candidate_patch_status = .data$candidate_patch_status,
        waternsw_14100_candidate_patch_method = .data$candidate_patch_method,
        waternsw_14100_candidate_patch_note = .data$candidate_patch_note
      ),
    by = c("station_id", "date")
  ) %>%
  mutate(apply_waternsw_14100_patch = !is.na(.data$waternsw_14100_flow_mld))

would_overwrite_valid_14101 <- patch_joined %>%
  filter(.data$apply_waternsw_14100_patch, !is.na(.data$original_flow_mld))

unexpected_patch_targets <- patch_joined %>%
  filter(.data$apply_waternsw_14100_patch) %>%
  filter(!is.na(.data$flow_mld) | !(.data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")))

patch_target_qa <- tibble(
  check_name = c(
    "every_candidate_has_daily_record",
    "no_candidate_overwrites_valid_14101",
    "all_candidates_target_missing_original_records",
    "candidate_rows_to_apply_equal_4782"
  ),
  passed = c(
    nrow(candidate_join_misses) == 0L,
    nrow(would_overwrite_valid_14101) == 0L,
    nrow(unexpected_patch_targets) == 0L,
    sum(patch_joined$apply_waternsw_14100_patch, na.rm = TRUE) == 4782L
  ),
  observed_value = c(
    as.character(nrow(candidate_join_misses)),
    as.character(nrow(would_overwrite_valid_14101)),
    as.character(nrow(unexpected_patch_targets)),
    as.character(sum(patch_joined$apply_waternsw_14100_patch, na.rm = TRUE))
  )
)

pre_patch_qa <- bind_rows(candidate_qa, patch_target_qa)
write_csv_stable(pre_patch_qa, file.path(diagnostics_dir, "waternsw_14100_patch_pre_write_qa.csv"))

failed_pre_patch_qa <- pre_patch_qa %>%
  filter(!.data$passed)

if (nrow(failed_pre_patch_qa) > 0) {
  stop(
    "04d WaterNSW 141.00 patch QA failed before writing final products:\n",
    paste0(" - ", failed_pre_patch_qa$check_name, ": ", failed_pre_patch_qa$observed_value, collapse = "\n"),
    call. = FALSE
  )
}

patched_daily <- patch_joined %>%
  mutate(
    flow_mld = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_flow_mld, .data$flow_mld),
    flow_m3s = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_flow_m3s, .data$flow_m3s),
    value_raw = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_flow_mld, as.numeric(.data$value_raw)),
    unit_raw = if_else(.data$apply_waternsw_14100_patch, "Megalitres/Day", .data$unit_raw),
    quality_code = if_else(.data$apply_waternsw_14100_patch, as.character(.data$waternsw_14100_quality_code), as.character(.data$quality_code)),
    quality_label = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_quality_label, .data$quality_label),
    is_missing = if_else(.data$apply_waternsw_14100_patch, FALSE, .data$is_missing),
    is_provisional = if_else(.data$apply_waternsw_14100_patch, FALSE, .data$is_provisional),
    is_estimated = if_else(.data$apply_waternsw_14100_patch, FALSE, .data$is_estimated),
    patch_status = if_else(.data$apply_waternsw_14100_patch, "filled_from_waternsw_10000_to_14100_api_saved_json", .data$patch_status),
    patch_source = if_else(.data$apply_waternsw_14100_patch, "waternsw_realtime_api_broad_10000_14100_saved_json", .data$patch_source),
    patch_source_url_or_call = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_source_url, .data$patch_source_url_or_call),
    patch_method = if_else(.data$apply_waternsw_14100_patch, "task_04c_reviewed_broad_reparse_direct_api_date", .data$patch_method),
    patch_note = if_else(
      .data$apply_waternsw_14100_patch,
      paste(
        "Filled missing original 141.01 daily record from reviewed WaterNSW saved-json broad reparse.",
        "Route: varfrom 100.00 Stream Water Level to varto 141.00 Discharge Rate, Megalitres/Day.",
        "Manual WaterNSW downloads were validation-only."
      ),
      .data$patch_note
    ),
    waternsw_14100_patch_applied = .data$apply_waternsw_14100_patch,
    waternsw_14100_patch_issue_id = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_issue_id, NA_character_),
    waternsw_14100_patch_varfrom_variable = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varfrom_variable, NA_character_),
    waternsw_14100_patch_varfrom_name = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varfrom_name, NA_character_),
    waternsw_14100_patch_varfrom_units = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varfrom_units, NA_character_),
    waternsw_14100_patch_varto_variable = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varto_variable, NA_character_),
    waternsw_14100_patch_varto_name = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varto_name, NA_character_),
    waternsw_14100_patch_varto_units = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_varto_units, NA_character_),
    waternsw_14100_patch_date_convention = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_date_convention, NA_character_),
    waternsw_14100_patch_raw_response_file = if_else(.data$apply_waternsw_14100_patch, .data$waternsw_14100_raw_response_file, NA_character_)
  ) %>%
  select(
    -starts_with("waternsw_14100_flow_"),
    -starts_with("waternsw_14100_quality_"),
    -starts_with("waternsw_14100_varfrom_"),
    -starts_with("waternsw_14100_varto_"),
    -starts_with("waternsw_14100_source_"),
    -starts_with("waternsw_14100_raw_response_file"),
    -starts_with("waternsw_14100_date_convention"),
    -starts_with("waternsw_14100_candidate_"),
    -starts_with("waternsw_14100_issue_id"),
    -starts_with("apply_waternsw_14100_patch")
  )

post_patch_qa <- tibble(
  check_name = c(
    "patched_daily_has_no_duplicate_station_date_rows",
    "patched_daily_applied_4782_rows",
    "patched_daily_has_no_negative_flow_values",
    "patched_rows_have_nonmissing_flow"
  ),
  passed = c(
    patched_daily %>%
      count(.data$station_id, .data$date, name = "n") %>%
      filter(.data$n > 1) %>%
      nrow() == 0L,
    sum(patched_daily$waternsw_14100_patch_applied, na.rm = TRUE) == 4782L,
    !any(patched_daily$flow_mld < 0, na.rm = TRUE),
    !any(patched_daily$waternsw_14100_patch_applied & is.na(patched_daily$flow_mld), na.rm = TRUE)
  ),
  observed_value = c(
    "checked",
    as.character(sum(patched_daily$waternsw_14100_patch_applied, na.rm = TRUE)),
    paste0("negative_rows=", sum(patched_daily$flow_mld < 0, na.rm = TRUE)),
    paste0("patched_rows_missing_flow=", sum(patched_daily$waternsw_14100_patch_applied & is.na(patched_daily$flow_mld), na.rm = TRUE))
  )
)

all_patch_qa <- bind_rows(pre_patch_qa, post_patch_qa)
write_csv_stable(all_patch_qa, file.path(diagnostics_dir, "waternsw_14100_patch_qa.csv"))

failed_post_patch_qa <- all_patch_qa %>%
  filter(!.data$passed)

if (nrow(failed_post_patch_qa) > 0) {
  stop(
    "04d WaterNSW 141.00 patch QA failed after patch construction:\n",
    paste0(" - ", failed_post_patch_qa$check_name, ": ", failed_post_patch_qa$observed_value, collapse = "\n"),
    call. = FALSE
  )
}

patched_monthly <- summarise_patched_monthly(patched_daily)
patched_water_year <- summarise_patched_water_year(patched_daily)

gap_status_values <- c("original_waternsw_missing", "not_fillable_confirmed_missing", "original_waternsw_suspect_zero")

remaining_gap_table <- patched_daily %>%
  mutate(
    remaining_gap_class = case_when(
      .data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing") ~ "remaining_missing_flow",
      .data$patch_status == "original_waternsw_suspect_zero" ~ "remaining_suspect_zero_flow",
      TRUE ~ "not_gap"
    )
  ) %>%
  arrange(.data$station_id, .data$date) %>%
  group_by(.data$station_id, .data$station_name) %>%
  mutate(run_id = cumsum(.data$remaining_gap_class != lag(.data$remaining_gap_class, default = first(.data$remaining_gap_class)))) %>%
  filter(.data$remaining_gap_class != "not_gap") %>%
  group_by(.data$station_id, .data$station_name, .data$remaining_gap_class, .data$run_id) %>%
  summarise(
    run_start = min(.data$date),
    run_end = max(.data$date),
    run_days = n(),
    drought_context_classes = paste(sort(unique(stats::na.omit(.data$drought_context_class))), collapse = "; "),
    patch_status_values = paste(sort(unique(.data$patch_status)), collapse = "; "),
    .groups = "drop"
  ) %>%
  filter(.data$run_days >= 30) %>%
  arrange(desc(.data$run_days), .data$station_id, .data$run_start)

before_after_gap_summary <- base_patched %>%
  group_by(.data$station_id, .data$station_name) %>%
  summarise(
    before_missing_flow_days = sum(.data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
    before_suspect_zero_days = sum(.data$patch_status == "original_waternsw_suspect_zero"),
    .groups = "drop"
  ) %>%
  full_join(
    patched_daily %>%
      group_by(.data$station_id, .data$station_name) %>%
      summarise(
        api_14100_patch_days = sum(.data$waternsw_14100_patch_applied, na.rm = TRUE),
        after_missing_flow_days = sum(.data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
        after_suspect_zero_days = sum(.data$patch_status == "original_waternsw_suspect_zero"),
        .groups = "drop"
      ),
    by = c("station_id", "station_name")
  ) %>%
  mutate(
    missing_flow_days_recovered = .data$before_missing_flow_days - .data$after_missing_flow_days,
    missing_flow_pct_reduction = round(100 * .data$missing_flow_days_recovered / pmax(.data$before_missing_flow_days, 1), 2)
  ) %>%
  arrange(desc(.data$missing_flow_days_recovered), .data$station_id)

source_method_summary <- tibble(
  source_or_method = c(
    "production_patch_source",
    "request_pattern",
    "source_table",
    "candidate_rows_applied",
    "manual_download_role",
    "accepted_date_convention",
    "false_negative_04b_archive",
    "raw_json_policy"
  ),
  value = c(
    "WaterNSW real-time API saved JSON from Task 04c broad reparse",
    "datasource CP; interval day; data_type mean; varfrom 100.00; varto 141.00",
    "Output/diagnostics/waternsw_api_only_gap_patch_review/waternsw_14100_broad_candidate_patch_table.csv",
    as.character(sum(patched_daily$waternsw_14100_patch_applied, na.rm = TRUE)),
    "validation-only; no manual ZIP/CSV rows used for production patching",
    "direct_api_date",
    "Output/diagnostics/archive_false_negative_04b/",
    "raw JSON/API provenance retained under data_raw/gauge_downloads/"
  )
)

patch_summary <- patched_daily %>%
  group_by(.data$station_id, .data$station_name, .data$patch_status) %>%
  summarise(n_days = n(), .groups = "drop") %>%
  arrange(.data$station_id, .data$patch_status)

write_csv_stable(patched_daily, file.path(processed_dir, "murrumbidgee_daily_flow_patched.csv"))
write_csv_stable(patched_monthly, file.path(processed_dir, "murrumbidgee_monthly_flow_patched.csv"))
write_csv_stable(patched_water_year, file.path(processed_dir, "murrumbidgee_water_year_flow_patched.csv"))

write_csv_stable(patched_daily, file.path(processed_dir, "murrumbidgee_daily_flow_patched_waternsw_14100.csv"))
write_csv_stable(patched_monthly, file.path(processed_dir, "murrumbidgee_monthly_flow_patched_waternsw_14100.csv"))
write_csv_stable(patched_water_year, file.path(processed_dir, "murrumbidgee_water_year_flow_patched_waternsw_14100.csv"))

write_csv_stable(remaining_gap_table, file.path(diagnostics_dir, "gauge_remaining_gaps_after_waternsw_14100_patch.csv"))
write_csv_stable(remaining_gap_table, file.path(diagnostics_dir, "gauge_remaining_gaps_after_patch.csv"))
write_csv_stable(before_after_gap_summary, file.path(diagnostics_dir, "waternsw_14100_before_after_gap_summary.csv"))
write_csv_stable(patch_summary, file.path(diagnostics_dir, "waternsw_14100_patch_summary.csv"))
write_csv_stable(source_method_summary, file.path(diagnostics_dir, "waternsw_14100_source_method_summary.csv"))

write_csv_stable(before_after_gap_summary, file.path(presentation_dir, "before_after_gap_summary_table.csv"))
write_csv_stable(remaining_gap_table, file.path(presentation_dir, "remaining_gap_table.csv"))
write_csv_stable(source_method_summary, file.path(presentation_dir, "source_method_summary.csv"))
write_csv_stable(all_patch_qa, file.path(presentation_dir, "waternsw_14100_patch_qa.csv"))

## 7. PPT-ready figures and figure refresh.

shortlist <- read_csv_quiet(
  shortlist_path,
  col_types = cols(.default = col_guess(), station_id = col_character())
) %>%
  mutate(
    longitude = as.numeric(.data$longitude),
    latitude = as.numeric(.data$latitude),
    station_id = as.character(.data$station_id)
  )

gauge_map <- ggplot(shortlist, aes(x = .data$longitude, y = .data$latitude)) +
  geom_path(aes(group = 1), colour = "#8aa6b8", linewidth = 0.7, alpha = 0.8) +
  geom_point(aes(fill = .data$candidate_group), shape = 21, size = 4.2, colour = "#263238", stroke = 0.4) +
  geom_text(aes(label = paste0(.data$station_id, "\n", .data$candidate_group)), size = 3, nudge_y = 0.055, check_overlap = TRUE) +
  coord_equal() +
  labs(x = "Longitude", y = "Latitude", fill = "Gauge group", title = "Murrumbidgee gauges used for Gayini hydrology context") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

missingness_heatmap <- patched_monthly %>%
  mutate(
    station_label = paste0(.data$station_id, " - ", str_replace(.data$station_name, "Murrumbidgee River At ", "")),
    month_start = as.Date(.data$month_start)
  ) %>%
  ggplot(aes(x = .data$month_start, y = .data$station_label, fill = .data$missing_flow_pct)) +
  geom_tile() +
  scale_fill_gradient(low = "#f7fbff", high = "#b2182b", limits = c(0, 100), na.value = "#d9d9d9") +
  labs(x = "Month", y = NULL, fill = "Missing %", title = "Monthly missingness after reviewed WaterNSW 141.00 patch") +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

key_hydrographs <- patched_daily %>%
  mutate(
    station_label = paste0(.data$station_id, " - ", str_replace(.data$station_name, "Murrumbidgee River At ", "")),
    plot_flow_mld = if_else(.data$patch_status %in% gap_status_values, NA_real_, .data$flow_mld)
  ) %>%
  ggplot(aes(x = .data$date, y = .data$plot_flow_mld)) +
  geom_line(colour = "#1f78b4", linewidth = 0.22, na.rm = TRUE) +
  geom_point(
    data = function(x) x %>% filter(.data$waternsw_14100_patch_applied),
    aes(y = .data$flow_mld),
    colour = "#d95f02",
    size = 0.35,
    alpha = 0.7,
    na.rm = TRUE
  ) +
  facet_wrap(~ station_label, scales = "free_y", ncol = 2) +
  labs(
    x = "Date",
    y = "Flow (ML/day)",
    title = "Daily hydrographs after reviewed WaterNSW 141.00 patch",
    subtitle = "Orange points are fills from saved API JSON using varfrom 100.00 -> varto 141.00"
  ) +
  theme_minimal(base_size = 10)

remaining_gap_plot <- remaining_gap_table %>%
  mutate(
    station_label = paste0(.data$station_id, " - ", str_replace(.data$station_name, "Murrumbidgee River At ", "")),
    run_mid = .data$run_start + (.data$run_end - .data$run_start) / 2
  ) %>%
  ggplot(aes(y = .data$station_label)) +
  geom_segment(aes(x = .data$run_start, xend = .data$run_end, yend = .data$station_label, colour = .data$remaining_gap_class), linewidth = 4) +
  labs(
    x = "Date",
    y = NULL,
    colour = "Remaining issue",
    title = "Remaining >=30 day gaps after reviewed WaterNSW 141.00 patch"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

ggsave(file.path(presentation_dir, "gauge_map.png"), gauge_map, width = 11, height = 6.5, dpi = 220)
ggsave(file.path(figures_dir, "gauge_map_waternsw_14100_patch_context.png"), gauge_map, width = 11, height = 6.5, dpi = 220)

ggsave(file.path(presentation_dir, "missingness_heatmap.png"), missingness_heatmap, width = 12, height = 6.5, dpi = 220)
ggsave(file.path(figures_dir, "missingness_heatmap_after_waternsw_14100_patch.png"), missingness_heatmap, width = 12, height = 6.5, dpi = 220)

ggsave(file.path(presentation_dir, "key_gauge_hydrographs.png"), key_hydrographs, width = 13, height = 8.5, dpi = 220)
ggsave(file.path(figures_dir, "key_gauge_hydrographs_after_waternsw_14100_patch.png"), key_hydrographs, width = 13, height = 8.5, dpi = 220)

ggsave(file.path(presentation_dir, "remaining_gap_plot.png"), remaining_gap_plot, width = 12, height = 6, dpi = 220)
ggsave(file.path(figures_dir, "remaining_gap_plot_after_waternsw_14100_patch.png"), remaining_gap_plot, width = 12, height = 6, dpi = 220)

readme_lines <- c(
  "# Presentation inputs",
  "",
  "PPT-ready inputs from the reviewed WaterNSW 141.00 broad reparse patch.",
  "",
  "Production patch source: saved WaterNSW API JSON from Task 04c, using `varfrom = 100.00` and `varto = 141.00`.",
  "Manual WaterNSW ZIP/CSV downloads were validation-only and were not used as production patch rows.",
  "",
  "Files:",
  "",
  "- `gauge_map.png`",
  "- `before_after_gap_summary_table.csv`",
  "- `missingness_heatmap.png`",
  "- `key_gauge_hydrographs.png`",
  "- `remaining_gap_plot.png`",
  "- `remaining_gap_table.csv`",
  "- `source_method_summary.csv`",
  "- `waternsw_14100_patch_qa.csv`"
)

writeLines(readme_lines, file.path(presentation_dir, "README_presentation_inputs.md"))

review_readme <- c(
  "# WaterNSW API-only gap patch review",
  "",
  "This folder now contains copies of the successful Task 04c source-of-truth outputs using the broad WaterNSW route `varfrom = 100.00` and `varto = 141.00`.",
  "",
  "The earlier empty/false-negative 04b exact-route outputs have been archived to `Output/diagnostics/archive_false_negative_04b/`.",
  "",
  "Manual WaterNSW downloads are validation-only in this workflow unless explicitly promoted in a later reviewed step.",
  "",
  "Patch application QA and final presentation inputs were generated by `scripts/04d_apply_reviewed_waternsw_14100_patch.R`."
)

writeLines(review_readme, file.path(review_dir, "README_waternsw_api_only_gap_patch_review.md"))

message("04d WaterNSW 141.00 patch complete.")
message("Patched rows: ", sum(patched_daily$waternsw_14100_patch_applied, na.rm = TRUE))
message("Remaining >=30 day gaps: ", nrow(remaining_gap_table))
message("Presentation inputs: ", presentation_dir)

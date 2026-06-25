#!/usr/bin/env Rscript

suppressPackageStartupMessages({
  library(dplyr)
  library(magrittr)
  library(readr)
  library(stringr)
  library(tibble)
})

project_dir <- normalizePath(file.path(getwd()), winslash = "/", mustWork = TRUE)
diagnostics_dir <- file.path(project_dir, "Output", "diagnostics")
review_dir <- file.path(diagnostics_dir, "waternsw_api_only_gap_patch_review")
superseded_dir <- file.path(review_dir, "superseded_04b_empty_outputs")
notes_dir <- file.path(project_dir, "docs", "notes")

dir.create(review_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(superseded_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(notes_dir, recursive = TRUE, showWarnings = FALSE)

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

candidate_path <- file.path(diagnostics_dir, "waternsw_14100_broad_candidate_patch_table.csv")
gap_summary_path <- file.path(diagnostics_dir, "waternsw_14100_broad_gap_candidate_summary.csv")
valid_days_path <- file.path(diagnostics_dir, "waternsw_14100_broad_reparse_valid_days.csv")
manual_validation_path <- file.path(diagnostics_dir, "waternsw_14100_manual_validation_convention_summary.csv")
manual_validation_detail_path <- file.path(diagnostics_dir, "waternsw_14100_manual_validation_direct_vs_shifted.csv")

required_inputs <- c(
  candidate_path,
  gap_summary_path,
  valid_days_path,
  manual_validation_path,
  manual_validation_detail_path
)

missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop(
    "Missing required no-download input(s):\n",
    paste0(" - ", missing_inputs, collapse = "\n"),
    call. = FALSE
  )
}

candidate <- read_csv_quiet(
  candidate_path,
  col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
) %>%
  mutate(
    varfrom_variable = normalise_waternsw_variable(.data$varfrom_variable),
    varto_variable = normalise_waternsw_variable(.data$varto_variable)
  )

gap_summary <- read_csv_quiet(
  gap_summary_path,
  col_types = cols(.default = col_guess(), station_id = col_character())
)

valid_days <- read_csv_quiet(
  valid_days_path,
  col_types = cols(.default = col_guess(), station_id = col_character(), api_date = col_date())
) %>%
  mutate(
    varfrom_variable = normalise_waternsw_variable(.data$varfrom_variable),
    varto_variable = normalise_waternsw_variable(.data$varto_variable)
  )

manual_validation_summary <- read_csv_quiet(manual_validation_path)
manual_validation_detail <- read_csv_quiet(
  manual_validation_detail_path,
  col_types = cols(.default = col_guess(), station_id = col_character())
)

direct_summary <- manual_validation_summary %>%
  filter(.data$date_convention == "direct_api_date") %>%
  slice(1)

shifted_summary <- manual_validation_summary %>%
  filter(.data$date_convention == "api_date_plus_1_day") %>%
  slice(1)

direct_matches <- direct_summary %>%
  pull(.data$values_matching_within_0_01_mld) %>%
  as.integer()

shifted_matches <- shifted_summary %>%
  pull(.data$values_matching_within_0_01_mld) %>%
  as.integer()

duplicate_station_dates <- candidate %>%
  count(.data$station_id, .data$date, name = "n") %>%
  filter(.data$n > 1)

qa_checks <- tibble(
  check_name = c(
    "candidate_table_has_4782_rows",
    "all_rows_are_api_only_broad_saved_json",
    "all_rows_have_varfrom_10000",
    "all_rows_have_varto_14100",
    "all_rows_have_varto_units_megalitres_per_day",
    "no_duplicate_station_id_date_rows",
    "no_candidate_row_overwrites_existing_valid_14101",
    "direct_api_date_is_accepted_date_convention",
    "candidate_table_contains_no_manual_only_rows"
  ),
  passed = c(
    nrow(candidate) == 4782L,
    all(candidate$source_system == "waternsw_realtime_api_broad_10000_14100_saved_json", na.rm = FALSE),
    all(candidate$varfrom_variable == "100.00", na.rm = FALSE),
    all(candidate$varto_variable == "141.00", na.rm = FALSE),
    all(str_detect(str_to_lower(candidate$varto_units), "megalitres/day|ml/day|ml/d"), na.rm = FALSE),
    nrow(duplicate_station_dates) == 0L,
    all(is.na(candidate$original_14101_flow_mld)),
    length(direct_matches) == 1L &&
      length(shifted_matches) == 1L &&
      direct_matches > shifted_matches &&
      all(candidate$date_convention_for_patch == "direct_api_date", na.rm = FALSE),
    all(!str_detect(str_to_lower(candidate$source_system), "manual"), na.rm = FALSE)
  ),
  observed_value = c(
    as.character(nrow(candidate)),
    paste(sort(unique(candidate$source_system)), collapse = "; "),
    paste(sort(unique(candidate$varfrom_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_variable)), collapse = "; "),
    paste(sort(unique(candidate$varto_units)), collapse = "; "),
    as.character(nrow(duplicate_station_dates)),
    paste0("non_missing_original_14101_rows=", sum(!is.na(candidate$original_14101_flow_mld))),
    paste0("direct_matches=", direct_matches, "; shifted_matches=", shifted_matches),
    paste(sort(unique(candidate$source_system)), collapse = "; ")
  ),
  expected_value = c(
    "4782",
    "waternsw_realtime_api_broad_10000_14100_saved_json",
    "100.00",
    "141.00",
    "Megalitres/Day or ML/day",
    "0 duplicate station_id + date rows",
    "0 rows with existing valid 141.01 flow",
    "direct_api_date has more validation matches than api_date_plus_1_day",
    "no manual-only production source rows"
  )
)

failed_checks <- qa_checks %>%
  filter(!.data$passed)

if (nrow(failed_checks) > 0) {
  write_csv_stable(qa_checks, file.path(review_dir, "api_only_gap_patch_review_qa_checks.csv"))
  stop(
    "API-only gap patch review QA failed:\n",
    paste0(" - ", failed_checks$check_name, ": ", failed_checks$observed_value, collapse = "\n"),
    call. = FALSE
  )
}

write_csv_stable(candidate, file.path(review_dir, "api_only_candidate_patch_table.csv"))
write_csv_stable(gap_summary, file.path(review_dir, "api_only_gap_candidate_summary.csv"))
write_csv_stable(valid_days, file.path(review_dir, "api_only_valid_14100_discharge_days.csv"))
write_csv_stable(manual_validation_summary, file.path(review_dir, "api_only_manual_validation_summary.csv"))
write_csv_stable(qa_checks, file.path(review_dir, "api_only_gap_patch_review_qa_checks.csv"))

superseded_outputs <- c(
  "waternsw_14100_candidate_patch_table.csv",
  "waternsw_14100_gap_retry_valid_days.csv",
  "waternsw_14100_vs_existing_14101_comparison.csv",
  "waternsw_14100_gap_retry_summary.md"
)

superseded_manifest <- tibble(
  file_name = superseded_outputs,
  original_path = file.path(diagnostics_dir, superseded_outputs),
  archived_copy_path = file.path(superseded_dir, superseded_outputs),
  existed = file.exists(file.path(diagnostics_dir, superseded_outputs)),
  superseded_by = file.path(review_dir, "README_api_only_gap_patch_review.md"),
  reason = paste(
    "Superseded by API-only broad WaterNSW 100.00 -> 141.00 saved-JSON review.",
    "Earlier 04b exact-route outputs were misleadingly empty and are not patch inputs."
  )
)

existing_superseded <- superseded_manifest %>%
  filter(.data$existed)

if (nrow(existing_superseded) > 0) {
  for (i in seq_len(nrow(existing_superseded))) {
    file.copy(existing_superseded$original_path[i], existing_superseded$archived_copy_path[i], overwrite = TRUE)
  }
}

write_csv_stable(superseded_manifest, file.path(superseded_dir, "superseded_04b_empty_outputs_manifest.csv"))

superseded_readme <- c(
  "# Superseded 04b Exact-Route Outputs",
  "",
  "These files are retained only as historical diagnostics.",
  "",
  "They came from the earlier exact WaterNSW retry route and were misleadingly empty for patch preparation.",
  "They must not be used as production patch inputs.",
  "",
  "Use `../api_only_candidate_patch_table.csv` instead. That table is sourced only from saved WaterNSW API JSON generated by the broad Hydstra-style `varfrom = 100.00`, `varto = 141.00` route.",
  "",
  "Manual WaterNSW downloads remain validation-only unless explicitly promoted in a later reviewed step."
)

writeLines(superseded_readme, file.path(superseded_dir, "README_superseded_04b_empty_outputs.md"))

resolved_gap_count <- gap_summary %>%
  filter(.data$gap_outcome == "fully_covered_by_candidate_days") %>%
  nrow()

partial_gap_count <- gap_summary %>%
  filter(.data$gap_outcome == "partly_covered_by_candidate_days") %>%
  nrow()

unresolved_gap_rows <- gap_summary %>%
  mutate(unresolved_days = .data$unresolved_days_after_broad_reparse) %>%
  filter(.data$unresolved_days > 0)

readme_lines <- c(
  "# WaterNSW API-only gap patch review",
  "",
  paste0("Prepared: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  "",
  "## Decision",
  "",
  "This folder is the clean API-only review package for the saved WaterNSW broad fallback outputs.",
  "",
  "The accepted production candidate route is:",
  "",
  "- `varfrom = \"100.00\"`",
  "- `varto = \"141.00\"`",
  "- `datasource = \"CP\"`",
  "- `interval = \"day\"`",
  "- `data_type = \"mean\"`",
  "",
  "This follows the MDBA Gauge Getter NSW flow pattern. The earlier `141.01 -> 141.01` and exact `141.00 -> 141.00` routes were not sufficient for these gaps.",
  "",
  "Manual WaterNSW downloads are validation-only in this pass and are not production patch rows.",
  "",
  "## Outputs",
  "",
  "- `api_only_candidate_patch_table.csv`: production candidate rows from saved WaterNSW API JSON only.",
  "- `api_only_gap_candidate_summary.csv`: gap-level coverage from the API-only candidate rows.",
  "- `api_only_valid_14100_discharge_days.csv`: all valid parsed broad `varto = 141.00` discharge days.",
  "- `api_only_manual_validation_summary.csv`: direct-date versus one-day-shift validation summary.",
  "- `api_only_gap_patch_review_qa_checks.csv`: hard QA checks for this review package.",
  "",
  "## QA result",
  "",
  paste0("- Candidate patch rows: ", nrow(candidate)),
  paste0("- Fully covered gaps: ", resolved_gap_count),
  paste0("- Partly covered gaps: ", partial_gap_count),
  paste0("- Gaps with unresolved days after API-only candidate fills: ", nrow(unresolved_gap_rows)),
  paste0("- Direct API date validation matches within 0.01 ML/day: ", direct_matches),
  paste0("- API date plus one day validation matches within 0.01 ML/day: ", shifted_matches),
  "- Accepted date convention for patch preparation: `direct_api_date`.",
  "- No candidate row has a non-missing existing valid `141.01` value.",
  "- No duplicate `station_id + date` candidate rows were found.",
  "",
  "## Superseded diagnostics",
  "",
  "The earlier empty 04b exact-route outputs are copied into `superseded_04b_empty_outputs/` and marked as historical diagnostics only.",
  "",
  "## Next step",
  "",
  "`scripts/04d_apply_reviewed_waternsw_api_only_candidate_patch.R` has been prepared but should be run only after this review package is accepted. It is designed to patch missing original daily records only, preserve existing valid `141.01` values, add provenance for the WaterNSW `100.00 -> 141.00` route, write a new versioned daily table, and rebuild monthly/water-year products only after patch QA passes."
)

writeLines(readme_lines, file.path(review_dir, "README_api_only_gap_patch_review.md"))

note_lines <- c(
  "# WaterNSW API-only gap patch review note",
  "",
  paste0("Prepared: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
  "",
  "The WaterNSW/Hydstra gap-fill route for these Murrumbidgee daily discharge gaps is now documented as the broad NSW flow pattern used by MDBA Gauge Getter:",
  "",
  "- `varfrom = \"100.00\"`",
  "- `varto = \"141.00\"`",
  "- `datasource = \"CP\"`",
  "- `interval = \"day\"`",
  "- `data_type = \"mean\"`",
  "",
  "The original `141.01 -> 141.01` route and exact `141.00 -> 141.00` retry route were not sufficient for these missing daily records. The saved broad fallback JSON has valid discharge traces where `varto_details$variable == \"141.00\"` and `varto_details$units` is `Megalitres/Day`, while `varfrom_details$variable == \"100.00\"` remains provenance for the WaterNSW request route.",
  "",
  "Manual WaterNSW downloads matched the API values under the direct API date convention and did not support shifting API dates forward by one day. Manual downloads remain validation-only unless explicitly promoted in a later reviewed step.",
  "",
  "The clean review package is `Output/diagnostics/waternsw_api_only_gap_patch_review/`. The formal patch script has been prepared as `scripts/04d_apply_reviewed_waternsw_api_only_candidate_patch.R` but has not been run."
)

writeLines(note_lines, file.path(notes_dir, "waternsw_api_only_gap_patch_review_note.md"))

message("Prepared API-only WaterNSW gap patch review folder:")
message(" - ", file.path(review_dir, "README_api_only_gap_patch_review.md"))
message("Candidate rows: ", nrow(candidate))
message("QA checks passed: ", nrow(qa_checks))

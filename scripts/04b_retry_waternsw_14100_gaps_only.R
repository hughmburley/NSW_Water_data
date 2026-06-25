## 04b_retry_waternsw_14100_gaps_only.R
## Narrow targeted WaterNSW 141.00 retry for current missing-flow gaps only.
## This script creates review diagnostics only. It does not overwrite processed flow tables.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "httr", "jsonlite", "lubridate", "magrittr", "purrr", "readr", "readxl", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

suppressPackageStartupMessages({
  library(magrittr)
})

source(file.path(root_dir, "R/gauge_download_functions.R"))
source(file.path(root_dir, "R/waternsw_14100_retry_functions.R"))

dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_raw/gauge_downloads/waternsw_14100_gap_retry_raw"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_intermediate/waternsw_14100_gap_retry"), recursive = TRUE, showWarnings = FALSE)

current_daily_path <- file.path(root_dir, "data_processed/murrumbidgee_daily_flow_record_status.csv")
if (!file.exists(current_daily_path)) {
  stop("Current daily record-status table not found: ", current_daily_path)
}

current_daily <- readr::read_csv(
  current_daily_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) %>%
  dplyr::mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date)
  )

inventory <- inventory_current_holdings(root_dir)
missing_gaps <- read_missing_gap_workbook(root_dir)
manual_rows <- read_manual_waternsw_downloads(root_dir)

readr::write_csv(inventory, file.path(root_dir, "Output/diagnostics/current_gauge_data_holdings_inventory.csv"))
readr::write_csv(missing_gaps, file.path(root_dir, "Output/diagnostics/current_missing_gap_ranges_from_workbook.csv"))
readr::write_csv(manual_rows, file.path(root_dir, "data_intermediate/waternsw_14100_gap_retry/manual_waternsw_download_parsed_rows.csv"))

retry_results <- run_waternsw_14100_retry(
  gaps = missing_gaps,
  raw_dir = file.path(root_dir, "data_raw/gauge_downloads/waternsw_14100_gap_retry_raw")
)

raw_index <- retry_results$raw_index
parsed_rows <- retry_results$parsed
valid_days <- make_14100_valid_days(parsed_rows)
candidate_patch_table <- make_candidate_patch_table(valid_days, current_daily, missing_gaps)
comparison <- make_14100_vs_14101_comparison(valid_days, current_daily)
manual_validation <- make_manual_validation(manual_rows, valid_days)
attempt_log <- summarise_retry_attempts(missing_gaps, raw_index, valid_days, candidate_patch_table)

readr::write_csv(raw_index, file.path(root_dir, "Output/diagnostics/waternsw_14100_gap_retry_raw_index.csv"))
readr::write_csv(parsed_rows, file.path(root_dir, "data_intermediate/waternsw_14100_gap_retry/waternsw_14100_gap_retry_parsed_rows.csv"))
readr::write_csv(attempt_log, file.path(root_dir, "Output/diagnostics/waternsw_14100_gap_retry_attempt_log.csv"))
readr::write_csv(valid_days, file.path(root_dir, "Output/diagnostics/waternsw_14100_gap_retry_valid_days.csv"))
readr::write_csv(candidate_patch_table, file.path(root_dir, "Output/diagnostics/waternsw_14100_candidate_patch_table.csv"))
readr::write_csv(comparison, file.path(root_dir, "Output/diagnostics/waternsw_14100_vs_existing_14101_comparison.csv"))
readr::write_csv(manual_validation, file.path(root_dir, "Output/diagnostics/manual_waternsw_download_validation.csv"))

gaps_with_candidate_days <- attempt_log %>%
  dplyr::filter(.data$candidate_patch_days > 0)
gaps_still_missing <- attempt_log %>%
  dplyr::filter(.data$candidate_patch_days == 0)

manual_status_summary <- manual_validation %>%
  dplyr::count(.data$validation_status, name = "n_windows") %>%
  dplyr::mutate(line = paste0("- ", .data$validation_status, ": ", .data$n_windows, " validation window(s)")) %>%
  dplyr::pull(.data$line)

candidate_gap_lines <- if (nrow(gaps_with_candidate_days) > 0) {
  gaps_with_candidate_days %>%
    dplyr::transmute(
      line = paste0(
        "- ",
        .data$station_id,
        " ",
        .data$station_name,
        " ",
        .data$run_start,
        " to ",
        .data$run_end,
        ": ",
        .data$candidate_patch_days,
        " candidate day(s)"
      )
    ) %>%
    dplyr::pull(.data$line)
} else {
  "- No current missing gaps returned candidate patch days."
}

still_missing_lines <- gaps_still_missing %>%
  dplyr::arrange(dplyr::desc(.data$run_days), .data$station_id, .data$run_start) %>%
  dplyr::slice_head(n = 12) %>%
  dplyr::transmute(
    line = paste0(
      "- ",
      .data$station_id,
      " ",
      .data$station_name,
      " ",
      .data$run_start,
      " to ",
      .data$run_end,
      " (",
      .data$run_days,
      " days)"
    )
  ) %>%
  dplyr::pull(.data$line)

summary_lines <- c(
  "# WaterNSW 141.00 targeted missing-gap retry summary",
  "",
  paste0("Date: ", Sys.Date()),
  "",
  "This was a narrow review-only retry pass. It did not overwrite the current processed daily table, did not replace `141.01` globally, and did not rebuild monthly or water-year products.",
  "",
  "## 1. Current data files inspected",
  "",
  paste0("- Inventory rows written: ", nrow(inventory), " (`Output/diagnostics/current_gauge_data_holdings_inventory.csv`)."),
  paste0("- Current daily QA table: `", current_daily_path, "`."),
  paste0("- Manual WaterNSW ZIP rows parsed: ", nrow(manual_rows), "."),
  "",
  "## 2. Missing gaps attempted",
  "",
  paste0("- Missing-flow workbook gaps attempted: ", nrow(missing_gaps), "."),
  paste0("- WaterNSW request chunks written to raw index: ", nrow(raw_index), "."),
  "",
  "## 3. Gaps returning valid WaterNSW 141.00 candidate data",
  "",
  candidate_gap_lines,
  "",
  "## 4. Gaps still missing after WaterNSW 141.00 retry",
  "",
  paste0("- Gaps with no candidate patch days: ", nrow(gaps_still_missing), ". Top unresolved gaps:"),
  still_missing_lines,
  "",
  "## 5. Manual download validation",
  "",
  manual_status_summary,
  paste0("- Manual validation output: `Output/diagnostics/manual_waternsw_download_validation.csv`."),
  "",
  "## 6. BoM inspection",
  "",
  "BoM Water Data Online was not inspected in this run. WaterNSW `141.00` is the requested main alternate route; BoM remains a secondary candidate-only cross-check if WaterNSW `141.00` is insufficient and exact BoM station mappings are documented.",
  "",
  "## 7. Safe to proceed to formal patch/rebuild?",
  "",
  "Proceed to a formal patch/rebuild only if reviewed candidate days exist and are accepted. In this run the API candidate table may be empty; the script deliberately does not apply any patch.",
  "",
  "## 8. API quirks and source-code notes",
  "",
  "- The manual WaterNSW CSV places metadata in the same `Comments` column as data rows; parser skips the first four header rows and reads discharge mean/quality from the fourth and fifth data columns.",
  "- Exact `141.00` requests were tried first. Broad `100.00` to `141.00` requests were used only for chunks where exact requests returned no usable `141.00` flow days.",
  "- Some broad fallback requests returned HTTP 200 traces labelled as `100.00` stream level with units `Metres`. These were deliberately not treated as discharge or candidate fills.",
  "- Do not use the WaterNSW page with `Data Interval = Monthly` for daily patching; manual examples must be daily when used as daily validation evidence.",
  "- MDBA Gauge Getter is a useful optional wrapper around WaterNSW-style gauge retrieval, but it was not installed or used as a dependency in this review-only pass."
)

writeLines(summary_lines, file.path(root_dir, "Output/diagnostics/waternsw_14100_gap_retry_summary.md"))
writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/04b_retry_waternsw_14100_gaps_only_session_info.txt"))

message("WaterNSW 141.00 targeted gap retry complete.")
message("Missing gaps attempted: ", nrow(missing_gaps))
message("Candidate patch days: ", nrow(candidate_patch_table))
message("Valid 141.00 days returned: ", nrow(valid_days))

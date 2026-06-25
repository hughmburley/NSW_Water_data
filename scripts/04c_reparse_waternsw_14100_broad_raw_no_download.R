## 04c_reparse_waternsw_14100_broad_raw_no_download.R
## No-download follow-up: reparse saved broad WaterNSW 100.00->141.00 JSON as discharge candidates.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "jsonlite", "lubridate", "magrittr", "purrr", "readr", "readxl", "stringr", "tibble", "tidyr")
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
dir.create(file.path(root_dir, "data_intermediate/waternsw_14100_gap_retry"), recursive = TRUE, showWarnings = FALSE)

raw_index_path <- file.path(root_dir, "Output/diagnostics/waternsw_14100_gap_retry_raw_index.csv")
current_daily_path <- file.path(root_dir, "data_processed/murrumbidgee_daily_flow_record_status.csv")
if (!file.exists(raw_index_path)) {
  stop("Missing prior raw index: ", raw_index_path)
}
if (!file.exists(current_daily_path)) {
  stop("Missing current daily QA table: ", current_daily_path)
}

parse_broad_json_varto_discharge <- function(index_row) {
  if (!file.exists(index_row$raw_response_file)) {
    return(tibble::tibble())
  }

  payload <- tryCatch(
    jsonlite::fromJSON(paste(readLines(index_row$raw_response_file, warn = FALSE), collapse = ""), simplifyVector = FALSE),
    error = function(e) e
  )
  if (inherits(payload, "error") || is.null(payload$return$traces)) {
    return(tibble::tibble())
  }

  traces <- payload$return$traces
  purrr::map_dfr(traces, function(trace_obj) {
    varto <- trace_obj$varto_details %||% list()
    varfrom <- trace_obj$varfrom_details %||% list()
    varto_variable <- as.character(varto$variable %||% NA_character_)
    varto_units <- as.character(varto$units %||% NA_character_)

    if (!identical(varto_variable, "141.00") ||
        !stringr::str_detect(stringr::str_to_lower(varto_units), "megalitres/day|ml/d|ml/day")) {
      return(tibble::tibble())
    }

    trace_values <- trace_obj$trace %||% list()
    if (length(trace_values) == 0) {
      return(tibble::tibble())
    }

    quality_lookup <- trace_obj$quality_codes %||% list()

    purrr::map_dfr(trace_values, function(value_row) {
      quality_code <- stringr::str_trim(as.character(value_row$q %||% NA_character_))
      flow_mld <- suppressWarnings(as.numeric(value_row$v %||% NA_real_))
      api_date <- parse_waternsw_date(value_row$t)

      tibble::tibble(
        issue_id = as.character(index_row$issue_id),
        station_id = as.character(trace_obj$site %||% index_row$station_id),
        station_name = stringr::str_to_title(trace_obj$site_details$name %||% NA_character_),
        chunk_start = as.Date(index_row$chunk_start),
        chunk_end = as.Date(index_row$chunk_end),
        api_date = api_date,
        patch_date_direct = api_date,
        patch_date_shifted_plus1 = api_date + lubridate::days(1),
        flow_mld = flow_mld,
        flow_m3s = flow_mld / 86.4,
        quality_code = quality_code,
        quality_label = as.character(quality_lookup[[quality_code]] %||% NA_character_),
        is_unavailable_quality = quality_code %in% c("201", "255"),
        is_valid_candidate_discharge = !is.na(flow_mld) & !quality_code %in% c("201", "255"),
        varfrom_variable = as.character(varfrom$variable %||% NA_character_),
        varfrom_name = as.character(varfrom$name %||% NA_character_),
        varfrom_units = as.character(varfrom$units %||% NA_character_),
        varto_variable = varto_variable,
        varto_name = as.character(varto$name %||% NA_character_),
        varto_units = varto_units,
        source_system = "waternsw_realtime_api_broad_10000_14100_saved_json",
        source_url = as.character(index_row$source_url),
        raw_response_file = as.character(index_row$raw_response_file)
      )
    })
  })
}

make_manual_direct_shift_validation <- function(manual_rows, broad_valid_days) {
  manual_valid <- manual_rows %>%
    dplyr::filter(.data$is_valid_manual_flow) %>%
    dplyr::distinct(.data$station_id, .data$date, .data$flow_mld, .keep_all = TRUE) %>%
    dplyr::select(
      .data$station_id,
      manual_date = .data$date,
      manual_flow_mld = .data$flow_mld,
      manual_quality_code = .data$quality_code,
      manual_source_file = .data$source_url_or_file
    )

  api_valid <- broad_valid_days %>%
    dplyr::distinct(.data$station_id, .data$api_date, .data$flow_mld, .keep_all = TRUE) %>%
    dplyr::select(
      .data$station_id,
      .data$api_date,
      api_flow_mld = .data$flow_mld,
      api_quality_code = .data$quality_code,
      .data$raw_response_file
    )

  direct <- manual_valid %>%
    dplyr::left_join(
      api_valid,
      by = c("station_id" = "station_id", "manual_date" = "api_date")
    ) %>%
    dplyr::mutate(
      date_convention = "direct_api_date",
      abs_difference_mld = abs(.data$manual_flow_mld - .data$api_flow_mld),
      values_match = !is.na(.data$api_flow_mld) & .data$abs_difference_mld <= 0.01
    )

  shifted <- manual_valid %>%
    dplyr::left_join(
      api_valid %>%
        dplyr::mutate(api_date_shifted_plus1 = .data$api_date + lubridate::days(1)),
      by = c("station_id" = "station_id", "manual_date" = "api_date_shifted_plus1")
    ) %>%
    dplyr::mutate(
      date_convention = "api_date_plus_1_day",
      abs_difference_mld = abs(.data$manual_flow_mld - .data$api_flow_mld),
      values_match = !is.na(.data$api_flow_mld) & .data$abs_difference_mld <= 0.01
    )

  dplyr::bind_rows(direct, shifted) %>%
    dplyr::arrange(.data$manual_source_file, .data$manual_date, .data$date_convention)
}

summarise_validation_conventions <- function(validation) {
  validation %>%
    dplyr::group_by(.data$date_convention) %>%
    dplyr::summarise(
      manual_valid_rows = dplyr::n(),
      api_rows_matched_by_date = sum(!is.na(.data$api_flow_mld)),
      values_matching_within_0_01_mld = sum(.data$values_match, na.rm = TRUE),
      max_abs_difference_mld = ifelse(
        all(is.na(.data$abs_difference_mld)),
        NA_real_,
        max(.data$abs_difference_mld, na.rm = TRUE)
      ),
      mean_abs_difference_mld = ifelse(
        all(is.na(.data$abs_difference_mld)),
        NA_real_,
        mean(.data$abs_difference_mld, na.rm = TRUE)
      ),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(.data$values_matching_within_0_01_mld), .data$mean_abs_difference_mld)
}

make_broad_candidate_patch_table <- function(valid_days, current_daily, missing_gaps, date_convention) {
  dated_candidates <- valid_days %>%
    dplyr::mutate(
      candidate_patch_date = dplyr::case_when(
        date_convention == "api_date_plus_1_day" ~ .data$patch_date_shifted_plus1,
        TRUE ~ .data$patch_date_direct
      ),
      date_convention_for_patch = date_convention
    )

  current_daily %>%
    dplyr::select(
      .data$station_id,
      .data$station_name,
      .data$date,
      original_14101_flow_mld = .data$flow_mld,
      original_record_status = .data$record_status,
      original_quality_code = .data$quality_code,
      original_quality_label = .data$quality_label,
      original_source_system = .data$source_system,
      original_source_url_or_package = .data$source_url_or_package
    ) %>%
    dplyr::inner_join(
      dated_candidates %>%
        dplyr::select(
          .data$issue_id,
          .data$station_id,
          api_date = .data$api_date,
          candidate_patch_date = .data$candidate_patch_date,
          alternate_14100_flow_mld = .data$flow_mld,
          alternate_14100_flow_m3s = .data$flow_m3s,
          alternate_14100_quality_code = .data$quality_code,
          alternate_14100_quality_label = .data$quality_label,
          .data$varfrom_variable,
          .data$varfrom_name,
          .data$varfrom_units,
          .data$varto_variable,
          .data$varto_name,
          .data$varto_units,
          .data$date_convention_for_patch,
          .data$source_system,
          .data$source_url,
          .data$raw_response_file
        ),
      by = c("station_id" = "station_id", "date" = "candidate_patch_date")
    ) %>%
    dplyr::left_join(
      missing_gaps %>%
        dplyr::select(.data$issue_id, .data$run_start, .data$run_end),
      by = "issue_id"
    ) %>%
    dplyr::filter(
      .data$date >= .data$run_start,
      .data$date <= .data$run_end,
      is.na(.data$original_14101_flow_mld),
      .data$original_record_status %in% c("missing_within_active_record", "missing_likely_api_or_quality_gap")
    ) %>%
    dplyr::mutate(
      candidate_patch_status = "candidate_fill_from_waternsw_broad_10000_14100_varto_discharge",
      candidate_patch_method = "no_download_reparse_saved_broad_json",
      candidate_patch_note = "Original 141.01 is missing; saved broad WaterNSW JSON has varto 141.00 discharge in ML/day with usable quality. Review before formal patch."
    ) %>%
    dplyr::arrange(.data$station_id, .data$date, .data$api_date)
}

raw_index <- readr::read_csv(
  raw_index_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) %>%
  dplyr::mutate(
    station_id = as.character(.data$station_id),
    chunk_start = as.Date(.data$chunk_start),
    chunk_end = as.Date(.data$chunk_end)
  )

current_daily <- readr::read_csv(
  current_daily_path,
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) %>%
  dplyr::mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date)
  )

missing_gaps <- read_missing_gap_workbook(root_dir)
manual_rows <- read_manual_waternsw_downloads(root_dir)

broad_index <- raw_index %>%
  dplyr::filter(.data$request_mode == "broad_10000_14100")

broad_reparse_all <- purrr::map_dfr(seq_len(nrow(broad_index)), function(i) {
  parse_broad_json_varto_discharge(broad_index[i, ])
})

broad_valid_days <- broad_reparse_all %>%
  dplyr::filter(.data$is_valid_candidate_discharge) %>%
  dplyr::arrange(.data$station_id, .data$api_date, .data$raw_response_file) %>%
  dplyr::distinct(.data$station_id, .data$api_date, .data$flow_mld, .data$quality_code, .keep_all = TRUE)

validation <- make_manual_direct_shift_validation(manual_rows, broad_valid_days)
validation_summary <- summarise_validation_conventions(validation)
recommended_date_convention <- validation_summary %>%
  dplyr::slice(1) %>%
  dplyr::pull(.data$date_convention)
if (length(recommended_date_convention) == 0 || is.na(recommended_date_convention)) {
  recommended_date_convention <- "direct_api_date"
}

candidate_patch_table <- make_broad_candidate_patch_table(
  valid_days = broad_valid_days,
  current_daily = current_daily,
  missing_gaps = missing_gaps,
  date_convention = recommended_date_convention
)

gap_candidate_summary <- missing_gaps %>%
  dplyr::left_join(
    candidate_patch_table %>%
      dplyr::count(.data$issue_id, name = "candidate_patch_days"),
    by = "issue_id"
  ) %>%
  dplyr::mutate(
    candidate_patch_days = dplyr::coalesce(.data$candidate_patch_days, 0L),
    unresolved_days_after_broad_reparse = pmax(.data$run_days - .data$candidate_patch_days, 0L),
    gap_outcome = dplyr::case_when(
      .data$candidate_patch_days == 0 ~ "unresolved_after_broad_reparse",
      .data$unresolved_days_after_broad_reparse == 0 ~ "fully_covered_by_candidate_days",
      TRUE ~ "partly_covered_by_candidate_days"
    )
  ) %>%
  dplyr::arrange(dplyr::desc(.data$candidate_patch_days), dplyr::desc(.data$run_days))

readr::write_csv(broad_valid_days, file.path(root_dir, "Output/diagnostics/waternsw_14100_broad_reparse_valid_days.csv"))
readr::write_csv(candidate_patch_table, file.path(root_dir, "Output/diagnostics/waternsw_14100_broad_candidate_patch_table.csv"))
readr::write_csv(validation, file.path(root_dir, "Output/diagnostics/waternsw_14100_manual_validation_direct_vs_shifted.csv"))
readr::write_csv(validation_summary, file.path(root_dir, "Output/diagnostics/waternsw_14100_manual_validation_convention_summary.csv"))
readr::write_csv(gap_candidate_summary, file.path(root_dir, "Output/diagnostics/waternsw_14100_broad_gap_candidate_summary.csv"))
readr::write_csv(broad_reparse_all, file.path(root_dir, "data_intermediate/waternsw_14100_gap_retry/waternsw_14100_broad_reparse_all_rows.csv"))

candidate_gap_lines <- gap_candidate_summary %>%
  dplyr::filter(.data$candidate_patch_days > 0) %>%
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
if (length(candidate_gap_lines) == 0) {
  candidate_gap_lines <- "- No gaps have candidate fills after broad reparse."
}

partly_or_unresolved_lines <- gap_candidate_summary %>%
  dplyr::filter(.data$unresolved_days_after_broad_reparse > 0) %>%
  dplyr::arrange(dplyr::desc(.data$run_days)) %>%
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
      " total days; ",
      .data$candidate_patch_days,
      " candidate, ",
      .data$unresolved_days_after_broad_reparse,
      " unresolved)"
    )
  ) %>%
  dplyr::pull(.data$line)
if (length(partly_or_unresolved_lines) == 0) {
  partly_or_unresolved_lines <- "- No unresolved days remain inside the workbook missing-flow gaps."
}

validation_lines <- validation_summary %>%
  dplyr::transmute(
    line = paste0(
      "- ",
      .data$date_convention,
      ": ",
      .data$values_matching_within_0_01_mld,
      "/",
      .data$manual_valid_rows,
      " manual rows match within 0.01 ML/day; matched dates = ",
      .data$api_rows_matched_by_date,
      "; max abs diff = ",
      round(.data$max_abs_difference_mld, 4)
    )
  ) %>%
  dplyr::pull(.data$line)

summary_lines <- c(
  "# WaterNSW 141.00 broad fallback reparse summary",
  "",
  paste0("Date: ", Sys.Date()),
  "",
  "This was a no-download follow-up. It used only existing `*_broad_10000_14100.json` files and did not patch/rebuild official processed tables.",
  "",
  "## 1. Valid candidate discharge rows recovered",
  "",
  paste0("- Existing broad JSON files inspected: ", nrow(broad_index), "."),
  paste0("- Valid `varto=141.00` discharge rows recovered: ", nrow(broad_valid_days), "."),
  paste0("- Candidate patch rows against current missing `141.01` dates: ", nrow(candidate_patch_table), "."),
  "",
  "## 2. Gaps with candidate fills",
  "",
  candidate_gap_lines,
  "",
  "## 3. Gaps remaining unresolved",
  "",
  paste0("- Gaps with zero candidate days: ", sum(gap_candidate_summary$candidate_patch_days == 0), "."),
  paste0("- Gaps still partly unresolved after candidate recovery: ", sum(gap_candidate_summary$unresolved_days_after_broad_reparse > 0), ". Top partly unresolved gaps:"),
  partly_or_unresolved_lines,
  "",
  "## 4. Manual WaterNSW CSV validation",
  "",
  validation_lines,
  "",
  "## 5. One-day date offset",
  "",
  paste0("- Best matching date convention: `", recommended_date_convention, "`."),
  "The candidate patch table uses the best matching date convention above, while retaining both `api_date` and patch date/provenance columns for review.",
  "",
  "## 6. Recommended patching date convention",
  "",
  paste0("Use `", recommended_date_convention, "` for a formal patch step, subject to reviewer approval of the candidate table and manual validation results."),
  "",
  "## 7. Safe to proceed to formal patch/rebuild?",
  "",
  "Do not patch automatically from this script. It is safe to proceed to a formal patch/rebuild step only after reviewing `waternsw_14100_broad_candidate_patch_table.csv`, confirming the date convention, and preserving original `141.01` values/provenance.",
  "",
  "## Notes",
  "",
  "- Candidate discharge traces are accepted based on `varto_details$variable == 141.00` and `varto_details$units == Megalitres/Day`; `varfrom_details` is retained separately and is not required to equal `141.00`.",
  "- Quality codes `201` and `255` remain unavailable and are excluded.",
  "- Missing flow is not treated as dry or zero flow."
)

writeLines(summary_lines, file.path(root_dir, "Output/diagnostics/waternsw_14100_broad_reparse_summary.md"))
writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/04c_reparse_waternsw_14100_broad_raw_no_download_session_info.txt"))

message("WaterNSW 141.00 broad raw reparse complete.")
message("Valid broad discharge rows: ", nrow(broad_valid_days))
message("Candidate patch rows: ", nrow(candidate_patch_table))
message("Recommended date convention: ", recommended_date_convention)

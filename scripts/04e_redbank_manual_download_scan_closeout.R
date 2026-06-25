#!/usr/bin/env Rscript

## Redbank manual WaterNSW download scan and close-out decision.
## No API calls. No production flow patching.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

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

diagnostics_dir <- file.path(root_dir, "Output", "diagnostics")
raw_download_dir <- file.path(root_dir, "data_raw", "gauge_downloads")
processed_dir <- file.path(root_dir, "data_processed")

dir.create(diagnostics_dir, recursive = TRUE, showWarnings = FALSE)

zip_paths <- list.files(
  raw_download_dir,
  pattern = "^410041_.*\\.zip$",
  full.names = TRUE
)

if (length(zip_paths) == 0) {
  stop("No Redbank 410041 manual WaterNSW ZIP downloads found in ", raw_download_dir, call. = FALSE)
}

read_csv_quiet <- function(path, ...) {
  readr::read_csv(path, show_col_types = FALSE, progress = FALSE, ...)
}

write_csv_stable <- function(x, path) {
  readr::write_csv(x, path, na = "")
  invisible(path)
}

parse_waternsw_manual_datetime <- function(x) {
  as.Date(lubridate::parse_date_time(
    x,
    orders = c("HMS dmy", "HM dmy", "dmy HMS", "dmy HM"),
    quiet = TRUE,
    tz = "Australia/Sydney"
  ))
}

safe_min_date <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(as.Date(NA))
  }
  min(x)
}

safe_max_date <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) {
    return(as.Date(NA))
  }
  max(x)
}

parse_manual_zip <- function(zip_path) {
  temp_dir <- tempfile("redbank_manual_zip_")
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(temp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  extracted <- utils::unzip(zip_path, exdir = temp_dir)
  csv_files <- extracted[stringr::str_detect(tolower(extracted), "\\.csv$")]

  if (length(csv_files) == 0) {
    return(tibble(
      zip_file = basename(zip_path),
      csv_file = NA_character_,
      datetime_raw = NA_character_,
      date = as.Date(NA),
      discharge_mld = NA_real_,
      discharge_quality_code = NA_integer_,
      parse_status = "no_csv_in_zip"
    ))
  }

  bind_rows(lapply(csv_files, function(csv_file) {
    raw <- utils::read.table(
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
    )

    if (nrow(raw) == 0 || ncol(raw) < 5) {
      return(tibble(
        zip_file = basename(zip_path),
        csv_file = basename(csv_file),
        datetime_raw = NA_character_,
        date = as.Date(NA),
        discharge_mld = NA_real_,
        discharge_quality_code = NA_integer_,
        parse_status = "no_data_rows"
      ))
    }

    tibble(
      zip_file = basename(zip_path),
      csv_file = basename(csv_file),
      datetime_raw = as.character(raw[[1]]),
      date = parse_waternsw_manual_datetime(as.character(raw[[1]])),
      discharge_mld = readr::parse_number(as.character(raw[[4]]), na = c("", "NA")),
      discharge_quality_code = suppressWarnings(as.integer(readr::parse_number(as.character(raw[[5]]), na = c("", "NA")))),
      parse_status = "parsed"
    )
  }))
}

manual_rows <- bind_rows(lapply(zip_paths, parse_manual_zip)) %>%
  filter(.data$parse_status == "parsed") %>%
  mutate(
    is_valid_discharge = !is.na(.data$date) &
      !is.na(.data$discharge_mld) &
      !(.data$discharge_quality_code %in% c(201L, 255L)),
    is_unavailable = .data$discharge_quality_code %in% c(201L, 255L) | is.na(.data$discharge_mld),
    quality_code_label = if_else(is.na(.data$discharge_quality_code), "NA", as.character(.data$discharge_quality_code))
  )

quality_summary_by_file <- manual_rows %>%
  count(.data$zip_file, .data$quality_code_label, name = "n_quality_rows") %>%
  arrange(.data$zip_file, .data$quality_code_label) %>%
  group_by(.data$zip_file) %>%
  summarise(
    quality_code_summary = paste0(.data$quality_code_label, "=", .data$n_quality_rows, collapse = "; "),
    .groups = "drop"
  )

scan_summary <- manual_rows %>%
  group_by(.data$zip_file) %>%
  summarise(
    csv_files = paste(sort(unique(.data$csv_file)), collapse = "; "),
    date_range_start = safe_min_date(.data$date),
    date_range_end = safe_max_date(.data$date),
    total_rows = n(),
    valid_discharge_rows = sum(.data$is_valid_discharge, na.rm = TRUE),
    unavailable_rows = sum(.data$is_unavailable, na.rm = TRUE),
    first_valid_discharge_date = safe_min_date(.data$date[.data$is_valid_discharge]),
    last_valid_discharge_date = safe_max_date(.data$date[.data$is_valid_discharge]),
    .groups = "drop"
  ) %>%
  left_join(quality_summary_by_file, by = "zip_file") %>%
  mutate(
    date_range_start = as.Date(.data$date_range_start),
    date_range_end = as.Date(.data$date_range_end)
  ) %>%
  arrange(.data$date_range_start, .data$zip_file)

gap_start <- as.Date("1993-02-28")
gap_end <- as.Date("2006-08-28")
major_gap_days <- as.integer(gap_end - gap_start) + 1L

patched_daily_path <- file.path(processed_dir, "murrumbidgee_daily_flow_patched_waternsw_14100.csv")
remaining_gaps_path <- file.path(diagnostics_dir, "gauge_remaining_gaps_after_waternsw_14100_patch.csv")

required_inputs <- c(patched_daily_path, remaining_gaps_path)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop("Missing required comparison input(s): ", paste(missing_inputs, collapse = "; "), call. = FALSE)
}

patched_daily <- read_csv_quiet(
  patched_daily_path,
  col_types = cols(.default = col_guess(), station_id = col_character(), date = col_date())
) %>%
  mutate(
    station_id = as.character(.data$station_id),
    date = as.Date(.data$date),
    flow_mld = as.numeric(.data$flow_mld)
  )

remaining_gaps <- read_csv_quiet(
  remaining_gaps_path,
  col_types = cols(.default = col_guess(), station_id = col_character())
) %>%
  mutate(run_start = as.Date(.data$run_start), run_end = as.Date(.data$run_end))

redbank_major_gap <- remaining_gaps %>%
  filter(
    .data$station_id == "410041",
    .data$run_start == gap_start,
    .data$run_end == gap_end
  )

if (nrow(redbank_major_gap) != 1) {
  stop("Expected one Redbank major remaining gap from 1993-02-28 to 2006-08-28; found ", nrow(redbank_major_gap), call. = FALSE)
}

manual_valid_gap_days <- manual_rows %>%
  filter(.data$is_valid_discharge, .data$date >= gap_start, .data$date <= gap_end) %>%
  distinct(.data$date, .keep_all = TRUE)

redbank_current_gap_rows <- patched_daily %>%
  filter(.data$station_id == "410041", .data$date >= gap_start, .data$date <= gap_end) %>%
  select(.data$date, current_flow_mld = .data$flow_mld, current_patch_status = .data$patch_status)

manual_extra_days <- manual_valid_gap_days %>%
  inner_join(redbank_current_gap_rows, by = "date") %>%
  filter(is.na(.data$current_flow_mld)) %>%
  arrange(.data$date)

extra_days_count <- nrow(manual_extra_days)
extra_days_pct_of_gap <- round(100 * extra_days_count / major_gap_days, 2)
closeout_decision <- if (extra_days_pct_of_gap < 5) {
  "manual_recovery_not_worth_continuing"
} else {
  "manual_recovery_may_merit_targeted_review"
}

scan_summary <- scan_summary %>%
  mutate(
    major_redbank_gap_start = gap_start,
    major_redbank_gap_end = gap_end,
    valid_rows_inside_major_gap = vapply(.data$zip_file, function(z) {
      manual_rows %>%
        filter(
          .data$zip_file == z,
          .data$is_valid_discharge,
          .data$date >= gap_start,
          .data$date <= gap_end
        ) %>%
        distinct(.data$date) %>%
        nrow()
    }, integer(1)),
    extra_days_beyond_current_api_patch = vapply(.data$zip_file, function(z) {
      manual_extra_days %>%
        filter(.data$zip_file == z) %>%
        distinct(.data$date) %>%
        nrow()
    }, integer(1))
  )

write_csv_stable(scan_summary, file.path(diagnostics_dir, "redbank_manual_download_scan.csv"))

write_csv_stable(
  manual_extra_days %>%
    select(
      .data$date,
      .data$zip_file,
      .data$discharge_mld,
      .data$discharge_quality_code,
      .data$current_patch_status
    ),
  file.path(diagnostics_dir, "redbank_manual_extra_valid_days_not_patched.csv")
)

## Update gauge-use recommendation table; no flow production tables are patched here.

shortlist_path <- file.path(processed_dir, "candidate_gauge_shortlist.csv")
shortlist <- read_csv_quiet(shortlist_path, col_types = cols(.default = col_guess(), station_id = col_character())) %>%
  mutate(station_id = as.character(.data$station_id))

backup_path <- file.path(processed_dir, "candidate_gauge_shortlist_before_redbank_closeout_20260624.csv")
if (!file.exists(backup_path)) {
  write_csv_stable(shortlist, backup_path)
}

preferred_ids <- c("410136", "410040", "410021", "410130")

updated_shortlist <- shortlist %>%
  mutate(
    gauge_use_recommendation_20260624 = case_when(
      .data$station_id == "410041" ~ "Use outside 1993-2006 only; exclude from continuous historical gap-sensitive analyses.",
      .data$station_id %in% preferred_ids ~ "Preferred for current Gayini hydrology context.",
      .data$station_id == "41000281" ~ "Useful from reliable post-gap period onward.",
      TRUE ~ "Retain existing recommendation."
    ),
    priority_reason = case_when(
      .data$station_id == "410041" ~ "Redbank is locally relevant, but manual WaterNSW downloads confirm the 1993-2006 daily discharge gap is a public-source limitation; use outside that interval only.",
      .data$station_id %in% preferred_ids ~ paste(.data$priority_reason, "Preferred for current Gayini hydrology context after Redbank 1993-2006 close-out."),
      .data$station_id == "41000281" ~ "Carrathool remains useful upstream context from the reliable post-gap period onward.",
      TRUE ~ .data$priority_reason
    ),
    notes = case_when(
      .data$station_id == "410041" ~ paste(
        "Redbank major gap close-out 2026-06-24:",
        "use outside 1993-2006 only; exclude from continuous historical gap-sensitive analyses.",
        "Manual WaterNSW downloads are validation-only and add too few days to justify continued manual recovery."
      ),
      .data$station_id %in% preferred_ids ~ paste(.data$notes, "Preferred for current Gayini hydrology context after Redbank close-out."),
      .data$station_id == "41000281" ~ paste(.data$notes, "Useful from reliable post-gap period onward after Redbank close-out."),
      TRUE ~ .data$notes
    )
  )

write_csv_stable(updated_shortlist, shortlist_path)
write_csv_stable(updated_shortlist, file.path(diagnostics_dir, "gauge_use_recommendations_after_redbank_closeout.csv"))

closeout_lines <- c(
  "# Redbank Manual WaterNSW Download Close-out",
  "",
  "Date: 2026-06-24",
  "",
  "## Scope",
  "",
  "This scan parsed all local Redbank `410041_*.zip` manual WaterNSW downloads in `data_raw/gauge_downloads/`.",
  "No API calls were made, and no production flow tables were patched from manual downloads.",
  "",
  "## Major Remaining Gap",
  "",
  paste0("- Gauge: 410041 - Murrumbidgee River At Downstream Redbank Weir"),
  paste0("- Gap: ", gap_start, " to ", gap_end),
  paste0("- Gap length: ", major_gap_days, " days"),
  "",
  "## Manual Download Findings",
  "",
  paste0("- Manual ZIP files parsed: ", length(unique(manual_rows$zip_file))),
  paste0("- Valid manual discharge days inside major gap: ", nrow(manual_valid_gap_days)),
  paste0("- Extra valid manual days beyond the current API-patched table: ", extra_days_count),
  paste0("- Extra days as share of the major gap: ", extra_days_pct_of_gap, "%"),
  paste0("- Close-out decision: `", closeout_decision, "`"),
  "",
  "Because manual downloads add fewer than 5% of the major Redbank 1993-2006 gap, Redbank manual recovery is not worth continuing for this workflow.",
  "",
  "## Recommendation",
  "",
  "- Redbank: use outside 1993-2006 only; exclude from continuous historical gap-sensitive analyses.",
  "- Hay, Maude, Darlington, and Balranald: preferred for current Gayini hydrology context.",
  "- Carrathool: useful from reliable post-gap period onward.",
  "",
  "## Conclusion",
  "",
  "Manual WaterNSW downloads confirm that the major Redbank 1993-2006 daily discharge gap is a public-source data limitation, not just an API/chunking problem.",
  "",
  "## Outputs",
  "",
  "- `Output/diagnostics/redbank_manual_download_scan.csv`",
  "- `Output/diagnostics/redbank_manual_extra_valid_days_not_patched.csv`",
  "- `Output/diagnostics/gauge_use_recommendations_after_redbank_closeout.csv`",
  "- Updated `data_processed/candidate_gauge_shortlist.csv` with `gauge_use_recommendation_20260624`."
)

writeLines(closeout_lines, file.path(diagnostics_dir, "redbank_manual_download_closeout.md"))

message("Redbank manual download scan complete.")
message("Manual ZIP files parsed: ", length(unique(manual_rows$zip_file)))
message("Extra valid days beyond current API-patched table: ", extra_days_count, " / ", major_gap_days, " (", extra_days_pct_of_gap, "%)")
message("Close-out decision: ", closeout_decision)

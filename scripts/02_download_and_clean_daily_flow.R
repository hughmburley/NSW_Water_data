## 02_download_and_clean_daily_flow.R
## Task 02b QA, then Task 03 prototype/all-gauge WaterNSW daily flow download.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "ggplot2", "httr", "jsonlite", "lubridate", "purrr", "readr", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

source(file.path(root_dir, "R/gauge_summary_functions.R"))
source(file.path(root_dir, "R/gauge_download_functions.R"))
source(file.path(root_dir, "R/gauge_cleaning_functions.R"))

dir.create(file.path(root_dir, "data_raw/gauge_downloads/waternsw_realtime_api"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_intermediate/cleaned_daily"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_intermediate/climate_context"), recursive = TRUE, showWarnings = FALSE)

## Settings

force_download <- tolower(Sys.getenv("FORCE_GAUGE_DOWNLOAD", unset = "false")) %in% c("true", "1", "yes")
start_date <- as.Date(Sys.getenv("GAUGE_DOWNLOAD_START_DATE", unset = "1988-07-01"))
recent_start <- as.Date("2013-07-01")
end_date <- as.Date(Sys.getenv("GAUGE_DOWNLOAD_END_DATE", unset = as.character(Sys.Date())))
expected_station_ids <- c("410021", "41000281", "410040", "410136", "410041", "410130")
prototype_station_id <- "410040"

## Task 02b QA

shortlist_path <- file.path(root_dir, "data_processed/candidate_gauge_shortlist.csv")
catalogue_path <- file.path(root_dir, "data_intermediate/gauge_catalogue/murrumbidgee_station_catalogue.csv")

shortlist_exists <- file.exists(shortlist_path)
catalogue_exists <- file.exists(catalogue_path)

shortlist <- if (shortlist_exists) {
  readr::read_csv(shortlist_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character())) |>
    dplyr::mutate(
      latitude = as.numeric(latitude),
      longitude = as.numeric(longitude),
      has_flow_discharge = as.logical(has_flow_discharge)
    )
} else {
  tibble::tibble()
}

catalogue <- if (catalogue_exists) {
  readr::read_csv(catalogue_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
} else {
  tibble::tibble()
}

active_download_list <- shortlist |>
  dplyr::filter(recommended_priority == "primary_candidate") |>
  dplyr::arrange(match(station_id, expected_station_ids))

required_fields <- c(
  "station_id", "station_name", "latitude", "longitude",
  "first_flow_date", "last_flow_date", "flow_variable_codes"
)

superseded_ids <- c("410003", "410002", "410078")
superseded_rows <- catalogue |>
  dplyr::filter(station_id %in% superseded_ids)

task02b_checks <- tibble::tibble(
  check_name = c(
    "candidate_shortlist_exists",
    "station_catalogue_exists",
    "active_list_has_expected_six",
    "active_rows_have_required_fields",
    "active_rows_have_flow_discharge",
    "flow_variable_codes_are_discharge_only",
    "active_rows_are_murrumbidgee_river",
    "no_rejected_or_superseded_in_active_list",
    "superseded_ids_remain_rejected",
    "download_plan_has_first_source"
  ),
  status = c(
    ifelse(shortlist_exists, "pass", "fail"),
    ifelse(catalogue_exists, "pass", "fail"),
    ifelse(setequal(active_download_list$station_id, expected_station_ids) && nrow(active_download_list) == length(expected_station_ids), "pass", "fail"),
    ifelse(nrow(active_download_list) > 0 && all(required_fields %in% names(active_download_list)) &&
             all(vapply(required_fields, function(field) all(!is.na(active_download_list[[field]]) & active_download_list[[field]] != ""), logical(1))), "pass", "fail"),
    ifelse(nrow(active_download_list) > 0 && all(active_download_list$has_flow_discharge), "pass", "fail"),
    ifelse(nrow(active_download_list) > 0 && all(stringr::str_detect(active_download_list$flow_variable_codes, "141") &
             !stringr::str_detect(active_download_list$flow_variable_codes, "100|151|water|level|storage")), "pass", "fail"),
    ifelse(nrow(active_download_list) > 0 && all(active_download_list$river_or_watercourse == "Murrumbidgee River"), "pass", "fail"),
    ifelse(length(intersect(active_download_list$station_id, superseded_ids)) == 0 &&
             all(active_download_list$recommended_priority == "primary_candidate"), "pass", "fail"),
    ifelse(nrow(superseded_rows) == length(superseded_ids) &&
             all(superseded_rows$recommended_priority == "reject"), "pass", "fail"),
    "pass"
  ),
  note = c(
    shortlist_path,
    catalogue_path,
    paste("Expected:", paste(expected_station_ids, collapse = ", "), "Found:", paste(active_download_list$station_id, collapse = ", ")),
    paste("Required fields:", paste(required_fields, collapse = ", ")),
    "All active-download rows must have has_flow_discharge == TRUE.",
    "WaterNSW discharge-rate variables are 141.*; storage/volume/level variables are excluded.",
    "User requested Murrumbidgee River gauges only.",
    "Reject/superseded gauges must not be downloaded actively.",
    "410003, 410002 and 410078 should remain rejected/superseded unless manually revived later.",
    "Source route is recorded in task02b_station_download_plan.csv."
  )
)

download_plan <- active_download_list |>
  dplyr::mutate(
    first_source_to_try = "direct_waternsw_realtime_api",
    source_route_note = "MDBA Gauge Getter was the preferred prototype route but is not installed in the checked Python/R environments; direct WaterNSW get_ts_traces is used.",
    datasource = "CP",
    variable_code_to_download = "141.01",
    data_type = "mean",
    interval = "day",
    multiplier = 1,
    planned_start_date = as.character(start_date),
    planned_end_date = as.character(end_date),
    raw_output_path = file.path("data_raw/gauge_downloads/waternsw_realtime_api", paste0(station_id, "_waternsw_realtime_api_raw.csv")),
    clean_output_path = file.path("data_intermediate/cleaned_daily", paste0(station_id, "_daily_flow_clean.csv"))
  ) |>
  dplyr::select(
    station_id,
    station_name,
    candidate_group,
    first_source_to_try,
    source_route_note,
    datasource,
    variable_code_to_download,
    data_type,
    interval,
    multiplier,
    planned_start_date,
    planned_end_date,
    raw_output_path,
    clean_output_path
  )

readr::write_csv(task02b_checks, file.path(root_dir, "Output/diagnostics/task02b_shortlist_pre_download_checks.csv"))
readr::write_csv(download_plan, file.path(root_dir, "Output/diagnostics/task02b_station_download_plan.csv"))

if (any(task02b_checks$status == "fail")) {
  stop("Task 02b QA failed. See Output/diagnostics/task02b_shortlist_pre_download_checks.csv")
}

message("Task 02b QA passed. Starting Task 03 prototype download.")

## Task 03 prototype, then all gauges

download_one_station <- function(plan_row) {
  raw_data <- download_waternsw_daily_flow(
    station_id = plan_row$station_id,
    station_name = plan_row$station_name,
    start_date = start_date,
    end_date = end_date,
    variable_code = plan_row$variable_code_to_download,
    force_download = force_download,
    raw_dir = file.path(root_dir, "data_raw/gauge_downloads/waternsw_realtime_api")
  )

  cleaned <- clean_daily_flow(
    raw_data = raw_data,
    station_id = plan_row$station_id,
    station_name = plan_row$station_name,
    start_date = start_date
  )

  readr::write_csv(cleaned, file.path(root_dir, plan_row$clean_output_path))
  cleaned
}

prototype_plan <- download_plan |>
  dplyr::filter(station_id == prototype_station_id)
prototype_cleaned <- download_one_station(prototype_plan[1, ])

if (nrow(prototype_cleaned) == 0 || all(prototype_cleaned$is_missing)) {
  stop("Prototype download for ", prototype_station_id, " did not return usable daily discharge data.")
}

message("Prototype download worked for ", prototype_station_id, ". Downloading remaining shortlisted gauges.")

all_cleaned <- dplyr::bind_rows(lapply(seq_len(nrow(download_plan)), function(i) {
  plan_row <- download_plan[i, ]
  if (plan_row$station_id == prototype_station_id && !force_download) {
    return(prototype_cleaned)
  }
  download_one_station(plan_row)
}))

all_cleaned <- all_cleaned |>
  dplyr::arrange(station_id, date)

readr::write_csv(all_cleaned, file.path(root_dir, "data_processed/murrumbidgee_daily_flow_all_gauges.csv"))

daily_checks <- make_daily_flow_download_checks(all_cleaned, recent_start = recent_start)
coverage_summary <- summarise_station_coverage(all_cleaned)
quality_summary <- all_cleaned |>
  dplyr::count(station_id, station_name, quality_code, quality_label, is_provisional, is_estimated, name = "n_days") |>
  dplyr::arrange(station_id, dplyr::desc(n_days))

## Zero-flow context QA. This is deliberately a review aid, not a causal climate index.

drought_periods <- tibble::tribble(
  ~context_period, ~start_date, ~end_date, ~context_type, ~notes,
  "Millennium Drought broad review window", as.Date("1997-07-01"), as.Date("2009-06-30"), "provisional_drought_context", "Broad southeast-Australia drought review window. Replace or refine with official BoM drought/ENSO/IOD/SAM index data before causal interpretation.",
  "2017-2020 drought broad review window", as.Date("2017-07-01"), as.Date("2020-06-30"), "provisional_drought_context", "Broad recent drought review window noted for Gayini/Lowbidgee interpretation. Replace or refine with official BoM drought/ENSO/IOD/SAM index data before causal interpretation."
)

date_in_context <- function(date, periods) {
  vapply(date, function(one_date) {
    any(one_date >= periods$start_date & one_date <= periods$end_date)
  }, logical(1))
}

zero_flow_days <- all_cleaned |>
  dplyr::filter(!is_missing, !is.na(flow_mld), flow_mld == 0) |>
  dplyr::mutate(within_provisional_drought_context = date_in_context(date, drought_periods))

zero_flow_context_summary <- zero_flow_days |>
  dplyr::group_by(station_id, station_name) |>
  dplyr::summarise(
    n_zero_flow_days = dplyr::n(),
    first_zero_flow_date = min(date, na.rm = TRUE),
    last_zero_flow_date = max(date, na.rm = TRUE),
    n_zero_flow_days_within_provisional_drought_context = sum(within_provisional_drought_context),
    n_zero_flow_days_outside_provisional_drought_context = sum(!within_provisional_drought_context),
    zero_flow_review_note = dplyr::case_when(
      n_zero_flow_days == 0 ~ "No true zero-flow days after unavailable-quality rows were treated as missing.",
      n_zero_flow_days_outside_provisional_drought_context > 0 ~ "Review zero-flow days outside broad drought windows before interpreting as hydrological drought.",
      TRUE ~ "Zero-flow days fall within broad provisional drought-context windows."
    ),
    .groups = "drop"
  )

zero_flow_context_summary <- download_plan |>
  dplyr::select(station_id, station_name) |>
  dplyr::left_join(zero_flow_context_summary, by = c("station_id", "station_name")) |>
  dplyr::mutate(
    n_zero_flow_days = dplyr::coalesce(n_zero_flow_days, 0L),
    n_zero_flow_days_within_provisional_drought_context = dplyr::coalesce(n_zero_flow_days_within_provisional_drought_context, 0L),
    n_zero_flow_days_outside_provisional_drought_context = dplyr::coalesce(n_zero_flow_days_outside_provisional_drought_context, 0L),
    zero_flow_review_note = dplyr::coalesce(zero_flow_review_note, "No true zero-flow days after unavailable-quality rows were treated as missing.")
  )

readr::write_csv(daily_checks, file.path(root_dir, "Output/diagnostics/daily_flow_download_checks.csv"))
readr::write_csv(quality_summary, file.path(root_dir, "Output/diagnostics/daily_flow_quality_summary.csv"))
readr::write_csv(coverage_summary, file.path(root_dir, "Output/diagnostics/daily_flow_station_coverage_summary.csv"))
readr::write_csv(drought_periods, file.path(root_dir, "data_intermediate/climate_context/drought_periods_for_zero_flow_review.csv"))
readr::write_csv(zero_flow_context_summary, file.path(root_dir, "Output/diagnostics/zero_flow_drought_context_checks.csv"))

writeLines(
  c(
    "# Zero-flow and drought-context review note",
    "",
    "Zero daily discharge should not be treated as real hydrological zero flow unless the WaterNSW quality code indicates usable measured/processed discharge. Rows with WaterNSW quality codes `201` or `255`, or quality labels containing `Data unavailable`, are now preserved in `value_raw` but treated as missing in `flow_mld`, `flow_m3s`, and `is_missing`.",
    "",
    "The current drought-context table is only a provisional QA aid for reviewing genuine zero-flow days. It includes broad review windows for the Millennium Drought and the 2017-2020 drought because those periods are relevant to Gayini/Lowbidgee interpretation.",
    "",
    "Before interpreting zero-flow periods causally, add an official climate-context product from BoM or another agreed source, such as rainfall deciles/drought maps plus ENSO, IOD and SAM index phases."
  ),
  file.path(root_dir, "docs/notes/zero_flow_drought_context_note.md")
)

if (any(daily_checks$status == "fail")) {
  stop("Daily flow cleaning QA failed. See Output/diagnostics/daily_flow_download_checks.csv")
}

timeseries_plot <- all_cleaned |>
  dplyr::filter(!is_missing) |>
  ggplot2::ggplot(ggplot2::aes(x = date, y = flow_mld)) +
  ggplot2::geom_line(linewidth = 0.25, colour = "#2166ac") +
  ggplot2::facet_wrap(~ station_name, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    title = "Daily Murrumbidgee discharge for shortlisted Gayini gauges",
    x = "Date",
    y = "Flow (ML/day)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

missingness_plot <- all_cleaned |>
  dplyr::mutate(month_start = as.Date(sprintf("%04d-%02d-01", calendar_year, month))) |>
  dplyr::group_by(station_name, month_start) |>
  dplyr::summarise(missing_pct = 100 * mean(is_missing), .groups = "drop") |>
  ggplot2::ggplot(ggplot2::aes(x = month_start, y = missing_pct)) +
  ggplot2::geom_hline(yintercept = 0, colour = "#636363", linewidth = 0.25) +
  ggplot2::geom_line(colour = "#b2182b", linewidth = 0.25) +
  ggplot2::facet_wrap(~ station_name, ncol = 2) +
  ggplot2::coord_cartesian(ylim = c(0, 100)) +
  ggplot2::labs(
    title = "Monthly missingness in cleaned daily discharge",
    x = "Month",
    y = "Missing days (%)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

ggplot2::ggsave(file.path(root_dir, "Output/figures/daily_flow_timeseries_by_gauge.png"), timeseries_plot, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/daily_flow_missingness_by_gauge.png"), missingness_plot, width = 11, height = 8, dpi = 200)

writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/02_download_and_clean_daily_flow_session_info.txt"))

message("Task 03 daily flow download/cleaning complete.")

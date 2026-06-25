## 04a_patch_missing_flow_data.R
## Source-audit and conservative patch layer for Murrumbidgee gauge flow data.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "ggplot2", "httr", "jsonlite", "lubridate", "readr", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

source(file.path(root_dir, "R/gauge_summary_functions.R"))
source(file.path(root_dir, "R/gauge_download_functions.R"))
source(file.path(root_dir, "R/gauge_cleaning_functions.R"))
source(file.path(root_dir, "R/gauge_record_qa_functions.R"))
source(file.path(root_dir, "R/gauge_patching_functions.R"))

dir.create(file.path(root_dir, "data_processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)

## Inputs

required_paths <- c(
  "data_processed/murrumbidgee_daily_flow_record_status.csv",
  "Output/diagnostics/gauge_long_missing_runs.csv",
  "Output/diagnostics/gauge_zero_flow_runs.csv",
  "Output/diagnostics/gauge_record_quality_summary.csv",
  "Output/diagnostics/balranald_zero_flow_upstream_check.csv",
  "Output/diagnostics/upstream_downstream_flow_consistency_checks.csv",
  "Output/diagnostics/upstream_downstream_monthly_flow_consistency_checks.csv",
  "Output/diagnostics/redbank_gap_review.csv",
  "Output/diagnostics/task02b_station_download_plan.csv"
)
missing_paths <- required_paths[!file.exists(file.path(root_dir, required_paths))]
if (length(missing_paths) > 0) {
  stop("Task 04a requires existing Task 03c/02b outputs. Missing: ", paste(missing_paths, collapse = ", "))
}

record_daily <- readr::read_csv(
  file.path(root_dir, "data_processed/murrumbidgee_daily_flow_record_status.csv"),
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) |>
  dplyr::mutate(
    date = as.Date(.data$date),
    month_start = as.Date(.data$month_start),
    station_id = as.character(.data$station_id)
  )

long_missing_runs <- readr::read_csv(
  file.path(root_dir, "Output/diagnostics/gauge_long_missing_runs.csv"),
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) |>
  dplyr::mutate(run_start = as.Date(.data$run_start), run_end = as.Date(.data$run_end))

zero_flow_runs <- readr::read_csv(
  file.path(root_dir, "Output/diagnostics/gauge_zero_flow_runs.csv"),
  show_col_types = FALSE,
  col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())
) |>
  dplyr::mutate(run_start = as.Date(.data$run_start), run_end = as.Date(.data$run_end))

review_table <- read_review_gap_table(root_dir)
candidates <- prepare_patch_candidates(review_table, long_missing_runs, zero_flow_runs)
manual_routes <- make_manual_download_routes(candidates)

readr::write_csv(candidates, file.path(root_dir, "Output/diagnostics/gauge_missing_data_patch_candidates.csv"))
readr::write_csv(manual_routes, file.path(root_dir, "Output/diagnostics/gauge_missing_data_manual_download_urls.csv"))

## Targeted official-source audit.
## Missing values are not filled unless a measured alternate observation is found and accepted.

run_online_checks <- tolower(Sys.getenv("RUN_GAUGE_PATCH_SOURCE_AUDIT", unset = "true")) %in% c("true", "1", "yes")
network_available <- if (run_online_checks) probe_waternsw_available(timeout_seconds = 10) else FALSE

waternsw_attempts <- attempt_waternsw_for_candidates(candidates, network_available = network_available)
package_attempt_log <- make_package_attempt_log(candidates)

patch_attempt_log <- dplyr::bind_rows(waternsw_attempts$log, package_attempt_log) |>
  dplyr::left_join(
    candidates |>
      dplyr::select(.data$issue_id, .data$station_id, .data$station_name, .data$issue_type, .data$run_start, .data$run_end, .data$priority),
    by = "issue_id"
  ) |>
  dplyr::select(
    .data$issue_id,
    .data$station_id,
    .data$station_name,
    .data$issue_type,
    .data$run_start,
    .data$run_end,
    .data$priority,
    .data$source,
    .data$attempt_status,
    .data$n_rows_returned,
    .data$n_usable_flow_days,
    .data$source_url_or_call,
    .data$message
  )

source_comparison <- make_patch_source_comparison(candidates, record_daily, waternsw_attempts$observations)

## Conservative patch application.
## Task 04a does not fill from neighbouring gauges, drought context, or interpolation.
## Same-source WaterNSW retries are logged as source evidence but not silently used to overwrite the existing QA record.

patched_daily <- make_patched_daily(record_daily)
patched_monthly <- summarise_patched_monthly(patched_daily)
patched_water_year <- summarise_patched_water_year(patched_daily)

remaining_gap_status_values <- c("original_waternsw_missing", "not_fillable_confirmed_missing")
remaining_gaps <- patched_daily |>
  dplyr::mutate(record_status_for_runs = dplyr::case_when(
    .data$patch_status %in% remaining_gap_status_values ~ "remaining_missing",
    .data$patch_status == "original_waternsw_suspect_zero" ~ "remaining_suspect_zero",
    TRUE ~ "not_gap"
  )) |>
  dplyr::arrange(.data$station_id, .data$date) |>
  dplyr::group_by(.data$station_id, .data$station_name) |>
  dplyr::mutate(
    run_id = cumsum(.data$record_status_for_runs != dplyr::lag(.data$record_status_for_runs, default = dplyr::first(.data$record_status_for_runs)))
  ) |>
  dplyr::filter(.data$record_status_for_runs != "not_gap") |>
  dplyr::group_by(.data$station_id, .data$station_name, .data$record_status_for_runs, .data$run_id) |>
  dplyr::summarise(
    run_start = min(.data$date),
    run_end = max(.data$date),
    run_days = dplyr::n(),
    drought_context_classes = paste(sort(unique(stats::na.omit(.data$drought_context_class))), collapse = "; "),
    .groups = "drop"
  ) |>
  dplyr::filter(.data$run_days >= 30) |>
  dplyr::arrange(
    dplyr::desc(.data$run_days),
    .data$station_id,
    .data$run_start
  )

filled_patch_status_cols <- c(
  "filled_from_bom_wdo",
  "filled_from_waternsw_alternate_variable",
  "filled_from_mdba_gauge_getter"
)

patch_summary <- patched_daily |>
  dplyr::group_by(.data$station_id, .data$station_name, .data$patch_status) |>
  dplyr::summarise(n_days = dplyr::n(), .groups = "drop") |>
  tidyr::pivot_wider(names_from = "patch_status", values_from = "n_days", values_fill = 0) |>
  ensure_count_columns(filled_patch_status_cols) |>
  dplyr::mutate(
    total_days = rowSums(dplyr::pick(where(is.numeric))),
    any_alternate_fills = rowSums(dplyr::pick(dplyr::all_of(filled_patch_status_cols))) > 0,
    patch_summary_note = dplyr::case_when(
      .data$any_alternate_fills ~ "At least one measured alternate-source fill applied.",
      TRUE ~ "No alternate-source fills applied; original QA-labelled WaterNSW record retained."
    )
  )

readr::write_csv(patch_attempt_log, file.path(root_dir, "Output/diagnostics/gauge_patch_attempt_log.csv"))
readr::write_csv(source_comparison, file.path(root_dir, "Output/diagnostics/gauge_patch_source_comparison.csv"))
readr::write_csv(patch_summary, file.path(root_dir, "Output/diagnostics/gauge_patch_summary.csv"))
readr::write_csv(remaining_gaps, file.path(root_dir, "Output/diagnostics/gauge_remaining_gaps_after_patch.csv"))

readr::write_csv(patched_daily, file.path(root_dir, "data_processed/murrumbidgee_daily_flow_patched.csv"))
readr::write_csv(patched_monthly, file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_patched.csv"))
readr::write_csv(patched_water_year, file.path(root_dir, "data_processed/murrumbidgee_water_year_flow_patched.csv"))

## QA checks and figures

fills_without_provenance <- patched_daily |>
  dplyr::filter(stringr::str_starts(.data$patch_status, "filled_from_")) |>
  dplyr::filter(is.na(.data$patch_source) | is.na(.data$patch_source_url_or_call) | is.na(.data$patch_method)) |>
  nrow()

if (fills_without_provenance > 0) {
  stop("A patched fill lacks patch_source, patch_source_url_or_call, or patch_method.")
}
if (any(patched_daily$flow_mld < 0, na.rm = TRUE)) {
  stop("Negative patched flow_mld values found.")
}
if (any(patched_daily$station_id == "410130" &
        patched_daily$date >= as.Date("1990-01-01") &
        patched_daily$date <= as.Date("1991-10-31") &
        patched_daily$patch_status == "original_waternsw_valid_zero", na.rm = TRUE)) {
  stop("Balranald suspect-zero block was reclassified as valid zero without alternate-source evidence.")
}
if (!any(patched_daily$station_id == "410041" &
         patched_daily$date >= as.Date("1993-02-01") &
         patched_daily$date <= as.Date("2006-08-31") &
         is.na(patched_daily$flow_mld), na.rm = TRUE)) {
  stop("Redbank 1993-2006 gap no longer contains missing flow; review before treating as continuous.")
}
if (!any(stringr::str_starts(patched_daily$patch_status, "filled_from_"), na.rm = TRUE)) {
  warning("No alternate-source fills were applied in this Task 04a run.")
}
if (any(source_comparison$comparison_status == "source_disagreement_needs_review", na.rm = TRUE)) {
  warning("At least one source comparison needs manual review before any fill/reclassification.")
}

plot_daily <- patched_daily |>
  dplyr::mutate(plot_flow_mld = dplyr::if_else(
    .data$patch_status %in% c(
      "original_waternsw_valid_positive",
      "original_waternsw_valid_zero",
      "original_waternsw_suspect_zero",
      "filled_from_bom_wdo",
      "filled_from_waternsw_alternate_variable",
      "filled_from_mdba_gauge_getter"
    ),
    .data$flow_mld,
    NA_real_
  )) |>
  ggplot2::ggplot(ggplot2::aes(x = .data$date, y = .data$plot_flow_mld)) +
  ggplot2::geom_line(colour = "#2166ac", linewidth = 0.25, na.rm = TRUE) +
  ggplot2::facet_wrap(~ station_name, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    title = "Patched Murrumbidgee daily flow with missing gaps retained",
    subtitle = "No interpolation or neighbouring-gauge filling; lines break across remaining gaps",
    x = "Date",
    y = "Flow (ML/day)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

plot_missing <- patched_monthly |>
  ggplot2::ggplot(ggplot2::aes(x = .data$month_start, y = .data$missing_flow_pct)) +
  ggplot2::geom_line(colour = "#b2182b", linewidth = 0.3, na.rm = TRUE) +
  ggplot2::facet_wrap(~ station_name, ncol = 2) +
  ggplot2::coord_cartesian(ylim = c(0, 100)) +
  ggplot2::labs(
    title = "Remaining monthly missingness after patch audit",
    x = "Month",
    y = "Missing daily flow (%)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

balranald_plot <- patched_daily |>
  dplyr::filter(
    .data$station_id %in% c("410021", "410136", "410040", "410130"),
    .data$date >= as.Date("1989-01-01"),
    .data$date <= as.Date("1992-12-31")
  ) |>
  dplyr::mutate(
    gauge_label = dplyr::case_when(
      .data$station_id == "410021" ~ "Darlington Point",
      .data$station_id == "410136" ~ "Hay Weir",
      .data$station_id == "410040" ~ "Maude Weir",
      .data$station_id == "410130" ~ "Balranald Weir",
      TRUE ~ .data$station_name
    ),
    plot_flow_mld = dplyr::if_else(
      .data$patch_status %in% c("original_waternsw_valid_positive", "original_waternsw_valid_zero", "original_waternsw_suspect_zero"),
      .data$flow_mld,
      NA_real_
    )
  ) |>
  ggplot2::ggplot(ggplot2::aes(x = .data$date, y = .data$plot_flow_mld, colour = .data$gauge_label)) +
  ggplot2::annotate("rect", xmin = as.Date("1990-01-01"), xmax = as.Date("1991-10-31"), ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "#b2182b") +
  ggplot2::geom_line(linewidth = 0.35, na.rm = TRUE) +
  ggplot2::labs(
    title = "Balranald zero-flow review after patch audit",
    subtitle = "Shaded source zero-flow block remains suspect unless alternate official evidence confirms it",
    x = "Date",
    y = "Flow (ML/day)",
    colour = "Gauge"
  ) +
  ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1, byrow = TRUE)) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave(file.path(root_dir, "Output/figures/daily_flow_timeseries_patched_with_gaps.png"), plot_daily, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/gauge_remaining_missingness_after_patch.png"), plot_missing, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/balranald_zero_flow_review_after_patch.png"), balranald_plot, width = 10, height = 6, dpi = 200)

writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/04a_patch_missing_flow_data_session_info.txt"))

message("Task 04a patch/source audit complete.")
message("Patch candidates: ", nrow(candidates))
message("Automated-audit candidates: ", sum(candidates$automated_audit_scope))
message("Alternate-source fill days applied: ", sum(stringr::str_starts(patched_daily$patch_status, "filled_from_"), na.rm = TRUE))
message("Patched daily rows: ", nrow(patched_daily))

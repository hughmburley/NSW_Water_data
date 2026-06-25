## 03c_gauge_record_quality_and_consistency.R
## QA/consistency layer after BOM drought-context join.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "ggplot2", "lubridate", "readr", "rlang", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

source(file.path(root_dir, "R/gauge_summary_functions.R"))
source(file.path(root_dir, "R/gauge_record_qa_functions.R"))

ensure_count_columns <- function(data, columns) {
  for (column in columns) {
    if (!column %in% names(data)) {
      data[[column]] <- 0L
    }
  }
  data
}

dir.create(file.path(root_dir, "data_processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "docs/notes"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)

## Inputs

daily_path <- file.path(root_dir, "data_processed/murrumbidgee_daily_flow_with_drought_context.csv")
monthly_path <- file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_with_drought_context.csv")
water_year_path <- file.path(root_dir, "data_processed/murrumbidgee_water_year_flow_with_drought_context.csv")

if (!file.exists(daily_path) || !file.exists(monthly_path) || !file.exists(water_year_path)) {
  stop("Task 03c requires drought-joined flow outputs from Task 03b.")
}

daily_flow <- readr::read_csv(daily_path, show_col_types = FALSE) |>
  dplyr::mutate(date = as.Date(.data$date), month_start = as.Date(.data$month_start))

required_flow_cols <- c("station_id", "station_name", "date", "flow_mld", "flow_m3s", "is_missing", "quality_code", "quality_label")
required_drought_cols <- c(
  "drought_context_class",
  "serious_deficiency_12mo",
  "severe_deficiency_12mo",
  "serious_deficiency_24mo",
  "severe_deficiency_24mo",
  "serious_deficiency_36mo",
  "severe_deficiency_36mo"
)

missing_required_cols <- setdiff(c(required_flow_cols, required_drought_cols), names(daily_flow))
if (length(missing_required_cols) > 0) {
  stop("Missing required Task 03c columns: ", paste(missing_required_cols, collapse = ", "))
}

if (daily_flow |>
    dplyr::count(.data$station_id, .data$date) |>
    dplyr::filter(.data$n > 1) |>
    nrow() > 0) {
  stop("Duplicate station_id x date rows in input daily table.")
}

if (any(daily_flow$flow_mld < 0, na.rm = TRUE)) {
  stop("Negative discharge remains in flow_mld.")
}

## Daily record classification and cross-gauge consistency

record_daily_prelim <- complete_daily_station_grid(daily_flow)
pairwise_daily_prelim <- make_pairwise_daily_checks(record_daily_prelim, positive_threshold_mld = 100)
record_daily <- apply_zero_flow_suspect_flags(record_daily_prelim, pairwise_daily_prelim)
pairwise_daily <- make_pairwise_daily_checks(record_daily, positive_threshold_mld = 100)

readr::write_csv(record_daily, file.path(root_dir, "data_processed/murrumbidgee_daily_flow_record_status.csv"))

monthly_record_status_summary <- make_monthly_record_status_summary(record_daily)
readr::write_csv(monthly_record_status_summary, file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_record_status_summary.csv"))

pairwise_monthly <- pairwise_daily |>
  dplyr::mutate(month_start = as.Date(sprintf("%04d-%02d-01", lubridate::year(.data$date), lubridate::month(.data$date)))) |>
  dplyr::group_by(.data$pair_id, .data$upstream_station_id, .data$upstream_station_name, .data$downstream_station_id, .data$downstream_station_name, .data$month_start) |>
  dplyr::summarise(
    n_days = dplyr::n(),
    upstream_valid_days = sum(!is.na(.data$upstream_flow_mld)),
    downstream_valid_days = sum(!is.na(.data$downstream_flow_mld)),
    overlapping_valid_days = sum(!is.na(.data$upstream_flow_mld) & !is.na(.data$downstream_flow_mld)),
    upstream_mean_flow_mld = ifelse(all(is.na(.data$upstream_flow_mld)), NA_real_, mean(.data$upstream_flow_mld, na.rm = TRUE)),
    downstream_mean_flow_mld = ifelse(all(is.na(.data$downstream_flow_mld)), NA_real_, mean(.data$downstream_flow_mld, na.rm = TRUE)),
    flow_ratio_downstream_over_upstream = ifelse(
      !is.na(.data$upstream_mean_flow_mld) & .data$upstream_mean_flow_mld > 0 & !is.na(.data$downstream_mean_flow_mld),
      .data$downstream_mean_flow_mld / .data$upstream_mean_flow_mld,
      NA_real_
    ),
    zero_downstream_upstream_positive_days = sum(.data$zero_downstream_upstream_positive_flag, na.rm = TRUE),
    missing_downstream_upstream_available_days = sum(.data$missing_downstream_upstream_available_flag, na.rm = TRUE),
    .groups = "drop"
  )

readr::write_csv(pairwise_daily, file.path(root_dir, "Output/diagnostics/upstream_downstream_flow_consistency_checks.csv"))
readr::write_csv(pairwise_monthly, file.path(root_dir, "Output/diagnostics/upstream_downstream_monthly_flow_consistency_checks.csv"))

## Runs and station summaries

record_status_count_cols <- c(
  "valid_positive_flow",
  "valid_zero_flow",
  "suspect_zero_flow_upstream_positive",
  "missing_within_active_record",
  "missing_likely_api_or_quality_gap",
  "outside_active_record"
)

gauge_record_quality_summary <- record_daily |>
  dplyr::count(.data$station_id, .data$station_name, .data$record_status, name = "n_days") |>
  tidyr::pivot_wider(names_from = "record_status", values_from = "n_days", values_fill = 0) |>
  ensure_count_columns(record_status_count_cols) |>
  dplyr::mutate(
    total_days = rowSums(dplyr::pick(dplyr::all_of(record_status_count_cols))),
    missing_days = dplyr::coalesce(.data$missing_within_active_record, 0L) + dplyr::coalesce(.data$missing_likely_api_or_quality_gap, 0L),
    missing_pct = round(100 * .data$missing_days / .data$total_days, 2),
    warn_missing_over_20_pct = .data$missing_pct > 20
  )

long_missing_runs <- find_status_runs(record_daily, c("missing_within_active_record", "missing_likely_api_or_quality_gap")) |>
  dplyr::filter(.data$run_days >= 30) |>
  dplyr::mutate(warn_run_over_180_days = .data$run_days > 180)

zero_flow_runs <- find_status_runs(record_daily, c("valid_zero_flow", "suspect_zero_flow_upstream_positive")) |>
  dplyr::mutate(warn_suspect_zero = stringr::str_detect(.data$record_status_values, "suspect_zero_flow"))

balranald_zero_flow_upstream_check <- pairwise_daily |>
  dplyr::filter(
    .data$downstream_station_id == "410130",
    .data$date >= as.Date("1989-01-01"),
    .data$date <= as.Date("1992-12-31"),
    !is.na(.data$downstream_flow_mld),
    .data$downstream_flow_mld == 0
  ) |>
  dplyr::left_join(
    record_daily |>
      dplyr::filter(.data$station_id == "410130") |>
      dplyr::select(
        "date",
        balranald_record_status = "record_status",
        "drought_context_class",
        "serious_deficiency_12mo",
        "severe_deficiency_12mo",
        "serious_deficiency_24mo",
        "severe_deficiency_24mo",
        "serious_deficiency_36mo",
        "severe_deficiency_36mo"
      ),
    by = "date"
  )

redbank_gap_review <- long_missing_runs |>
  dplyr::filter(.data$station_id == "410041") |>
  dplyr::arrange(dplyr::desc(.data$run_days))

readr::write_csv(gauge_record_quality_summary, file.path(root_dir, "Output/diagnostics/gauge_record_quality_summary.csv"))
readr::write_csv(long_missing_runs, file.path(root_dir, "Output/diagnostics/gauge_long_missing_runs.csv"))
readr::write_csv(zero_flow_runs, file.path(root_dir, "Output/diagnostics/gauge_zero_flow_runs.csv"))
readr::write_csv(balranald_zero_flow_upstream_check, file.path(root_dir, "Output/diagnostics/balranald_zero_flow_upstream_check.csv"))
readr::write_csv(redbank_gap_review, file.path(root_dir, "Output/diagnostics/redbank_gap_review.csv"))

## Kingsford-style flow-ratio summaries

water_year_ratios <- make_pairwise_period_ratios(record_daily, "water_year", min_overlap_days = 180)
nov_oct_ratios <- make_pairwise_period_ratios(record_daily, "nov_oct_year", min_overlap_days = 180)

readr::write_csv(water_year_ratios, file.path(root_dir, "data_processed/kingsford_style_flow_ratio_water_year.csv"))
readr::write_csv(nov_oct_ratios, file.path(root_dir, "data_processed/kingsford_style_flow_ratio_nov_oct_year.csv"))

## Warn diagnostics

if (any(gauge_record_quality_summary$warn_missing_over_20_pct, na.rm = TRUE)) {
  warning("One or more gauges have >20% missingness over completed analysis window.")
}
if (any(long_missing_runs$warn_run_over_180_days, na.rm = TRUE)) {
  warning("One or more missing-flow runs exceed 180 days.")
}
if (any(pairwise_daily$zero_downstream_upstream_positive_flag, na.rm = TRUE)) {
  warning("Zero-flow days occur while upstream/nearby gauges have >100 ML/day.")
}
if (any(water_year_ratios$insufficient_overlap_flag, na.rm = TRUE) || any(nov_oct_ratios$insufficient_overlap_flag, na.rm = TRUE)) {
  warning("Some ratio periods have insufficient overlapping valid days and ratio was left NA.")
}

## Figures

plot_daily <- record_daily |>
  dplyr::mutate(plot_flow_mld = dplyr::if_else(
    .data$record_status %in% c("valid_positive_flow", "valid_zero_flow", "suspect_zero_flow_upstream_positive"),
    .data$flow_mld,
    NA_real_
  )) |>
  ggplot2::ggplot(ggplot2::aes(x = .data$date, y = .data$plot_flow_mld)) +
  ggplot2::geom_line(colour = "#2166ac", linewidth = 0.25, na.rm = TRUE) +
  ggplot2::facet_wrap(~ station_name, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    title = "Daily Murrumbidgee flow with missing gaps retained",
    subtitle = "Lines break across missing/API-quality gaps and outside-record dates",
    x = "Date",
    y = "Flow (ML/day)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

plot_monthly <- monthly_record_status_summary |>
  dplyr::mutate(plot_mean_flow_mld = dplyr::if_else(
    .data$valid_positive_flow_days + .data$valid_zero_flow_days + .data$suspect_zero_flow_days > 0,
    .data$mean_flow_mld,
    NA_real_
  )) |>
  ggplot2::ggplot(ggplot2::aes(x = .data$month_start, y = .data$plot_mean_flow_mld)) +
  ggplot2::geom_line(colour = "#2166ac", linewidth = 0.3, na.rm = TRUE) +
  ggplot2::facet_wrap(~ station_name, scales = "free_y", ncol = 2) +
  ggplot2::labs(
    title = "Monthly Murrumbidgee flow with missing gaps retained",
    x = "Month",
    y = "Mean flow (ML/day)"
  ) +
  ggplot2::theme_minimal(base_size = 10)

balranald_plot_data <- record_daily |>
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
      .data$record_status %in% c("valid_positive_flow", "valid_zero_flow", "suspect_zero_flow_upstream_positive"),
      .data$flow_mld,
      NA_real_
    )
  )

balranald_plot <- ggplot2::ggplot(balranald_plot_data, ggplot2::aes(x = .data$date, y = .data$plot_flow_mld, colour = .data$gauge_label)) +
  ggplot2::annotate("rect", xmin = as.Date("1990-01-01"), xmax = as.Date("1991-10-31"), ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "#b2182b") +
  ggplot2::geom_line(linewidth = 0.35, na.rm = TRUE) +
  ggplot2::labs(
    title = "Balranald zero-flow period with upstream context",
    subtitle = "Shaded period: source zero-flow run at Balranald later flagged suspect, 1990-01-01 to 1991-10-31",
    x = "Date",
    y = "Flow (ML/day)",
    colour = "Gauge"
  ) +
  ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1, byrow = TRUE)) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(
    legend.position = "bottom",
    plot.margin = ggplot2::margin(8, 16, 14, 8)
  )

ratio_plot <- water_year_ratios |>
  dplyr::mutate(plot_ratio = dplyr::if_else(.data$insufficient_overlap_flag, NA_real_, .data$ratio_downstream_over_upstream)) |>
  ggplot2::ggplot(ggplot2::aes(x = .data$water_year, y = .data$plot_ratio, colour = .data$pair_id)) +
  ggplot2::geom_line(linewidth = 0.35, na.rm = TRUE) +
  ggplot2::geom_point(data = dplyr::filter(water_year_ratios, .data$insufficient_overlap_flag), ggplot2::aes(y = 0), shape = 4, alpha = 0.6) +
  ggplot2::labs(
    title = "Kingsford-style downstream/upstream annual flow ratios",
    subtitle = "X marks years with insufficient overlapping valid days",
    x = "Water year",
    y = "Downstream / upstream total flow ratio",
    colour = "Gauge pair"
  ) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave(file.path(root_dir, "Output/figures/daily_flow_timeseries_with_missing_gaps.png"), plot_daily, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/monthly_flow_timeseries_with_missing_gaps.png"), plot_monthly, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/balranald_zero_flow_upstream_context.png"), balranald_plot, width = 10, height = 6, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/kingsford_style_flow_ratios.png"), ratio_plot, width = 10, height = 5.5, dpi = 200)

## Interpretation note

redbank_major_gap <- redbank_gap_review |>
  dplyr::arrange(dplyr::desc(.data$run_days)) |>
  dplyr::slice(1)

note_lines <- c(
  "# Gauge record QA and consistency note",
  "",
  "Date: 2026-06-22",
  "",
  "The BOM drought context used here is a Balranald RSL station-rainfall proxy, not an official gridded AGCD drought extraction.",
  "",
  "Missing gauge data should not be interpreted as drought-driven zero flow. WaterNSW unavailable-quality rows remain missing.",
  "",
  paste0(
    "Redbank (`410041`) is spatially important but should not be used as a continuous 1988-2023 series. The largest missing run is ",
    redbank_major_gap$run_days,
    " days from ",
    redbank_major_gap$run_start,
    " to ",
    redbank_major_gap$run_end,
    "."
  ),
  "",
  "Balranald (`410130`) has 669 source zero-flow observations from 1990-01-01 to 1991-10-31. Task 03c reclassifies those rows as `suspect_zero_flow_upstream_positive` because upstream checks show positive flow during the zero-flow block. The Task 03b BOM station-rainfall proxy also places those dates outside serious/severe rainfall-deficiency context, so this requires site/gauge review before ecological or hydrological interpretation.",
  "",
  "Darlington Point, Hay and Maude appear to be the strongest current hydrological context gauges, subject to late-period missing-data checks.",
  "",
  "Kingsford-style ratios are calculated only where sufficient overlapping valid days are available; insufficient years are left as missing rather than forced."
)
writeLines(note_lines, file.path(root_dir, "docs/notes/gauge_record_qa_and_consistency_note.md"))

writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/03c_gauge_record_quality_and_consistency_session_info.txt"))

message("Task 03c gauge record QA and consistency complete.")
message("Daily record-status rows: ", nrow(record_daily))
message("Monthly record-status rows: ", nrow(monthly_record_status_summary))
message("Balranald zero-flow upstream-check rows: ", nrow(balranald_zero_flow_upstream_check))
message("Key QA file: Output/diagnostics/gauge_record_quality_summary.csv")

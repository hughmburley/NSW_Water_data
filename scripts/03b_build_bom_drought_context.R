## 03b_build_bom_drought_context.R
## BOM rainfall-deficiency context for existing Murrumbidgee gauge-flow QA.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "ggplot2", "httr", "lubridate", "purrr", "readr", "rvest", "sf", "stringr", "tibble", "tidyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

source(file.path(root_dir, "R/gauge_summary_functions.R"))
source(file.path(root_dir, "R/drought_index_functions.R"))

dir.create(file.path(root_dir, "data_raw/bom_drought"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_intermediate/climate_context"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "docs/source_audit"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "docs/notes"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)

## Inputs

daily_path <- file.path(root_dir, "data_processed/murrumbidgee_daily_flow_all_gauges.csv")
monthly_path <- file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_all_gauges.csv")
water_year_path <- file.path(root_dir, "data_processed/murrumbidgee_water_year_flow_all_gauges.csv")

if (!file.exists(daily_path) || !file.exists(monthly_path) || !file.exists(water_year_path)) {
  stop("Missing one or more core gauge-flow tables. Do not run Task 03b until Task 03 outputs exist.")
}

daily_flow <- readr::read_csv(daily_path, show_col_types = FALSE) |>
  dplyr::mutate(
    date = as.Date(.data$date),
    is_missing = as.logical(.data$is_missing),
    month_start = as.Date(sprintf("%04d-%02d-01", .data$calendar_year, .data$month))
  )
monthly_flow <- readr::read_csv(monthly_path, show_col_types = FALSE) |>
  dplyr::mutate(month_start = as.Date(.data$month_start))
water_year_flow <- readr::read_csv(water_year_path, show_col_types = FALSE)

flow_months <- seq(
  as.Date(sprintf("%04d-%02d-01", min(daily_flow$calendar_year), min(daily_flow$month[daily_flow$calendar_year == min(daily_flow$calendar_year)]))),
  as.Date(sprintf("%04d-%02d-01", max(daily_flow$calendar_year), max(daily_flow$month[daily_flow$calendar_year == max(daily_flow$calendar_year)]))),
  by = "1 month"
)

## Source audit

source_audit_path <- file.path(root_dir, "docs/source_audit/bom_drought_index_source_audit.md")
source_audit <- c(
  "# BOM drought / rainfall-deficiency source audit",
  "",
  "Date: 2026-06-22",
  "",
  "## Decision",
  "",
  "This task uses a `bom_station_rainfall_proxy`: Bureau of Meteorology Climate Data Online monthly rainfall for station `049002` Balranald (RSL). It is a local lower-Murrumbidgee rainfall proxy for Gayini/Lowbidgee QA, not a gridded AGCD extraction.",
  "",
  "## Primary BOM source family reviewed",
  "",
  "- BOM drought pages: https://www.bom.gov.au/climate/drought/",
  "- BOM climate maps: https://www.bom.gov.au/climate/maps/",
  "- AGCD map notes: https://www.bom.gov.au/climate/austmaps/about-agcd-maps.shtml",
  "- Drought percentages map notes: https://www.bom.gov.au/climate/rainfall/about/drought-percentages-maps.html",
  "",
  "BOM drought products are rainfall-deficiency and water-availability context products. BOM drought statements commonly describe serious and severe rainfall deficiencies using the lowest 10% and lowest 5% of comparable historical rainfall totals. BOM rainfall maps include rainfall totals, percentages, deciles, drought and anomalies. AGCD is BOM's official monthly gridded rainfall analysis and has replaced AWAP for monthly gridded rainfall maps.",
  "",
  "The public map pages are suitable for visual/reference use, but a simple documented point-extraction URL for AGCD monthly rainfall/deficiency grids was not available in this run. To avoid inventing data or silently switching to non-BOM sources, the implementation falls back to BOM Climate Data Online station rainfall.",
  "",
  "## Fallback source used",
  "",
  "Source URL pattern: `http://www.bom.gov.au/jsp/ncc/cdio/weatherData/av?p_nccObsCode=139&p_display_type=dataFile&p_stn_num=<station_id>`.",
  "",
  "Candidate station probes found long monthly rainfall records for Balranald (RSL) `049002`, Hay (Miller Street) `075031`, Hay Airport AWS `075019`, Griffith Airport AWS `075041`, Wakool (Calimo) `075012`, Goolgowi (Moira St) `075025`, and Thelangerin East `075063`. Balranald (RSL) was selected because it has a long current record (1879-2026 in the accessed page) and is locally relevant to the lower Murrumbidgee downstream/Gayini context.",
  "",
  "## Variables not created",
  "",
  "No AGCD gridded point or boundary-average rainfall variables are created in this run. No official BOM gridded drought-map pixel values are extracted. Percentiles and deciles are locally calculated from station rainfall history by ending calendar month and rolling window.",
  "",
  "## Interpretation caution",
  "",
  "This context is for QA and interpretation only. It does not fill missing gauge-flow data, and it does not convert WaterNSW unavailable-quality placeholders to drought-related zero flow."
)
writeLines(source_audit, source_audit_path)

## Download / parse BOM station rainfall proxy

force_download <- tolower(Sys.getenv("FORCE_BOM_DROUGHT_DOWNLOAD", unset = "false")) %in% c("true", "1", "yes")
bom_station_id <- "049002"
bom_download <- download_bom_monthly_rainfall_html(
  station_id = bom_station_id,
  raw_dir = file.path(root_dir, "data_raw/bom_drought"),
  force_download = force_download
)

rainfall_monthly <- parse_bom_monthly_rainfall_html(bom_download$path, station_id = bom_station_id)
readr::write_csv(rainfall_monthly, file.path(root_dir, "data_intermediate/climate_context/bom_station_049002_monthly_rainfall_long.csv"))

monthly_context <- build_bom_station_drought_context(
  rainfall_monthly = rainfall_monthly,
  flow_months = flow_months,
  source_url_or_file = bom_download$url
)
water_year_context <- summarise_drought_to_water_year(monthly_context)

readr::write_csv(monthly_context, file.path(root_dir, "data_processed/bom_drought_monthly_context.csv"))
readr::write_csv(water_year_context, file.path(root_dir, "data_processed/bom_drought_water_year_context.csv"))

## Timing-aligned joins

daily_with_context <- daily_flow |>
  dplyr::left_join(monthly_context, by = c("month_start", "calendar_year", "month", "water_year"))
monthly_with_context <- monthly_flow |>
  dplyr::left_join(monthly_context, by = c("month_start", "calendar_year", "month"))
water_year_with_context <- water_year_flow |>
  dplyr::left_join(water_year_context, by = "water_year")

readr::write_csv(daily_with_context, file.path(root_dir, "data_processed/murrumbidgee_daily_flow_with_drought_context.csv"))
readr::write_csv(monthly_with_context, file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_with_drought_context.csv"))
readr::write_csv(water_year_with_context, file.path(root_dir, "data_processed/murrumbidgee_water_year_flow_with_drought_context.csv"))

## QA outputs

flow_missingness_drought_checks <- make_flow_missingness_drought_checks(daily_with_context)
readr::write_csv(flow_missingness_drought_checks, file.path(root_dir, "Output/diagnostics/flow_missingness_drought_context_checks.csv"))

drought_source_access_checks <- tibble::tribble(
  ~source_name, ~source_url, ~access_status, ~source_family_used, ~notes,
  "BOM drought page", "https://www.bom.gov.au/climate/drought/", "reviewed", FALSE, "Used for source audit and rainfall-deficiency interpretation.",
  "BOM climate maps", "https://www.bom.gov.au/climate/maps/", "reviewed", FALSE, "Map products reviewed; no simple point-extraction source used in this script.",
  "BOM AGCD map notes", "https://www.bom.gov.au/climate/austmaps/about-agcd-maps.shtml", "reviewed", FALSE, "AGCD identified as official monthly gridded rainfall analysis.",
  "BOM drought percentages map notes", "https://www.bom.gov.au/climate/rainfall/about/drought-percentages-maps.html", "reviewed", FALSE, "Serious/severe rainfall deficiency thresholds recorded in audit.",
  "BOM CDO monthly rainfall station 049002", bom_download$url, "downloaded", TRUE, "Used as BOM station-rainfall proxy."
)
readr::write_csv(drought_source_access_checks, file.path(root_dir, "Output/diagnostics/drought_source_access_checks.csv"))

percentile_values <- monthly_context |>
  dplyr::select(dplyr::ends_with("_percentile")) |>
  unlist(use.names = FALSE)
decile_values <- monthly_context |>
  dplyr::select(dplyr::ends_with("_decile")) |>
  unlist(use.names = FALSE)

bom_drought_index_checks <- tibble::tibble(
  check_name = c(
    "source_access_audit_written",
    "monthly_context_created",
    "water_year_context_created",
    "daily_flow_join_created",
    "monthly_flow_join_created",
    "water_year_flow_join_created",
    "no_duplicate_month_spatial_target_rows",
    "no_duplicate_daily_station_date_rows_after_join",
    "monthly_context_covers_flow_date_range",
    "water_year_context_covers_flow_water_year_range",
    "percentiles_within_0_100_if_present",
    "deciles_within_1_10_if_present",
    "serious_severe_flags_are_logical",
    "missing_flow_not_reclassified_as_zero_flow",
    "balranald_zero_flow_review_completed",
    "bom_gridded_data_not_used"
  ),
  status = c(
    ifelse(file.exists(source_audit_path), "pass", "fail"),
    ifelse(nrow(monthly_context) > 0, "pass", "fail"),
    ifelse(nrow(water_year_context) > 0, "pass", "fail"),
    ifelse(nrow(daily_with_context) == nrow(daily_flow), "pass", "fail"),
    ifelse(nrow(monthly_with_context) == nrow(monthly_flow), "pass", "fail"),
    ifelse(nrow(water_year_with_context) == nrow(water_year_flow), "pass", "fail"),
    ifelse(monthly_context |> dplyr::count(.data$month_start, .data$spatial_target) |> dplyr::filter(.data$n > 1) |> nrow() == 0, "pass", "fail"),
    ifelse(daily_with_context |> dplyr::count(.data$station_id, .data$date) |> dplyr::filter(.data$n > 1) |> nrow() == 0, "pass", "fail"),
    ifelse(min(monthly_context$month_start) <= min(daily_flow$month_start) && max(monthly_context$month_start) >= max(daily_flow$month_start), "pass", "fail"),
    ifelse(min(water_year_context$water_year) <= min(water_year_flow$water_year) && max(water_year_context$water_year) >= max(water_year_flow$water_year), "pass", "fail"),
    ifelse(all(is.na(percentile_values) | (percentile_values >= 0 & percentile_values <= 100)), "pass", "fail"),
    ifelse(all(is.na(decile_values) | (decile_values >= 1 & decile_values <= 10)), "pass", "fail"),
    ifelse(all(vapply(monthly_context |> dplyr::select(dplyr::starts_with("serious_deficiency"), dplyr::starts_with("severe_deficiency")), is.logical, logical(1))), "pass", "fail"),
    ifelse(all(daily_with_context$is_missing | is.na(daily_with_context$flow_mld) | daily_with_context$flow_mld != 0 | !daily_with_context$quality_code %in% c("201", "255")), "pass", "fail"),
    ifelse(any(flow_missingness_drought_checks$station_id == "410130"), "pass", "fail"),
    "warn"
  ),
  note = c(
    source_audit_path,
    "Wrote data_processed/bom_drought_monthly_context.csv.",
    "Wrote data_processed/bom_drought_water_year_context.csv.",
    "Daily rows should be unchanged after join.",
    "Monthly rows should be unchanged after join.",
    "Water-year rows should be unchanged after join.",
    "One row per month/spatial target.",
    "No duplicate station_id x date rows after monthly context join.",
    "Monthly drought context covers gauge-flow month range.",
    "Water-year drought context covers gauge-flow water-year range.",
    "All locally calculated percentiles must be 0-100.",
    "All locally calculated deciles must be 1-10.",
    "Serious/severe deficiency fields are logical.",
    "Missing flow remains missing; unavailable-quality rows are not converted to zero flow.",
    "Balranald true zero-flow days are reviewed against serious/severe drought context.",
    "Used BOM station rainfall proxy because AGCD/grid point extraction was not available as a simple programmatic source in this run."
  )
)
readr::write_csv(bom_drought_index_checks, file.path(root_dir, "Output/diagnostics/bom_drought_index_checks.csv"))

if (any(bom_drought_index_checks$status == "fail")) {
  stop("Task 03b structural QA failed. See Output/diagnostics/bom_drought_index_checks.csv")
}

## Notes

writeLines(
  c(
    "# BOM drought context note",
    "",
    "This workflow adds BOM rainfall-deficiency context as `bom_station_rainfall_proxy`, using Climate Data Online monthly rainfall for Balranald (RSL), station `049002`.",
    "",
    "Monthly rainfall totals are converted into rolling 1-, 3-, 6-, 12-, 24- and 36-month rainfall sums. Percentiles and deciles are calculated locally by comparing each rolling sum with the station's historical rolling sums ending in the same calendar month.",
    "",
    "Serious rainfall deficiency is flagged at percentile <= 10. Severe rainfall deficiency is flagged at percentile <= 5. These are station-proxy flags for QA, not official gridded AGCD drought-map pixel classifications.",
    "",
    "Missing gauge-flow values remain missing. WaterNSW `Data unavailable` quality codes are not interpreted as zero flow. True zero flow requires usable quality and `flow_mld == 0`.",
    "",
    "Balranald zero-flow periods should be reviewed carefully because regulated/weir operations can create site-specific zero or no-flow behaviour that is not explained by rainfall deficiency alone."
  ),
  file.path(root_dir, "docs/notes/bom_drought_context_note.md")
)

## Figures

drought_timeseries <- monthly_context |>
  ggplot2::ggplot(ggplot2::aes(x = .data$month_start, y = .data$rainfall_12mo_percentile)) +
  ggplot2::geom_hline(yintercept = c(5, 10), colour = c("#b2182b", "#ef8a62"), linetype = "dashed") +
  ggplot2::geom_line(colour = "#2166ac", linewidth = 0.35) +
  ggplot2::labs(
    title = "BOM station-rainfall drought context proxy",
    subtitle = "Balranald (RSL) station 049002; 12-month rainfall percentile by ending month",
    x = "Month",
    y = "12-month rainfall percentile"
  ) +
  ggplot2::coord_cartesian(ylim = c(0, 100)) +
  ggplot2::theme_minimal(base_size = 10)

missing_vs_drought <- daily_with_context |>
  dplyr::group_by(.data$station_name, .data$month_start, .data$drought_context_class) |>
  dplyr::summarise(missing_pct = 100 * mean(.data$is_missing), .groups = "drop") |>
  ggplot2::ggplot(ggplot2::aes(x = .data$month_start, y = .data$missing_pct, colour = .data$drought_context_class)) +
  ggplot2::geom_col(ggplot2::aes(fill = .data$drought_context_class), width = 25, alpha = 0.75, colour = NA) +
  ggplot2::facet_wrap(~ station_name, ncol = 2) +
  ggplot2::labs(
    title = "Gauge-flow missingness versus BOM rainfall-deficiency context",
    x = "Month",
    y = "Missing flow days (%)",
    fill = "Drought context"
  ) +
  ggplot2::coord_cartesian(ylim = c(0, 100)) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")

zero_vs_drought <- daily_with_context |>
  dplyr::mutate(is_true_zero_flow = !.data$is_missing & !is.na(.data$flow_mld) & .data$flow_mld == 0) |>
  dplyr::group_by(.data$station_name, .data$month_start, .data$drought_context_class) |>
  dplyr::summarise(n_true_zero_flow_days = sum(.data$is_true_zero_flow), .groups = "drop") |>
  ggplot2::ggplot(ggplot2::aes(x = .data$month_start, y = .data$n_true_zero_flow_days, fill = .data$drought_context_class)) +
  ggplot2::geom_col(width = 25) +
  ggplot2::facet_wrap(~ station_name, ncol = 2) +
  ggplot2::labs(
    title = "True zero-flow days versus BOM rainfall-deficiency context",
    x = "Month",
    y = "True zero-flow days",
    fill = "Drought context"
  ) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom")

ggplot2::ggsave(file.path(root_dir, "Output/figures/bom_drought_context_timeseries.png"), drought_timeseries, width = 10, height = 5, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/flow_missingness_vs_drought_context.png"), missing_vs_drought, width = 11, height = 8, dpi = 200)
ggplot2::ggsave(file.path(root_dir, "Output/figures/zero_flow_vs_drought_context.png"), zero_vs_drought, width = 11, height = 8, dpi = 200)

writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/03b_build_bom_drought_context_session_info.txt"))

message("Task 03b BOM drought context complete.")
message("Source family used: bom_station_rainfall_proxy")
message("Monthly context rows: ", nrow(monthly_context))
message("Water-year context rows: ", nrow(water_year_context))
message("Daily flow rows after join: ", nrow(daily_with_context))
message("True zero-flow days reviewed: ", sum(!daily_with_context$is_missing & !is.na(daily_with_context$flow_mld) & daily_with_context$flow_mld == 0))
message("Missing flow days reviewed: ", sum(daily_with_context$is_missing))
message("Key QA file: Output/diagnostics/bom_drought_index_checks.csv")

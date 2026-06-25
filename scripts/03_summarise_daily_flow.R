## 03_summarise_daily_flow.R
## First-pass monthly and July-June water-year summaries for cleaned daily flow.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())
setwd(root_dir)

required_packages <- c("dplyr", "lubridate", "readr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

source(file.path(root_dir, "R/gauge_summary_functions.R"))

daily_path <- file.path(root_dir, "data_processed/murrumbidgee_daily_flow_all_gauges.csv")
if (!file.exists(daily_path)) {
  stop("Missing cleaned daily flow table: ", daily_path)
}

daily_flow <- readr::read_csv(daily_path, show_col_types = FALSE) |>
  dplyr::mutate(
    date = as.Date(date),
    is_missing = as.logical(is_missing)
  )

monthly_summary <- summarise_daily_flow_to_month(daily_flow)
water_year_summary <- summarise_daily_flow_to_water_year(daily_flow)

readr::write_csv(monthly_summary, file.path(root_dir, "data_processed/murrumbidgee_monthly_flow_all_gauges.csv"))
readr::write_csv(water_year_summary, file.path(root_dir, "data_processed/murrumbidgee_water_year_flow_all_gauges.csv"))

export_contract <- c(
  "# Export contract to Gayini remote-sensing repo",
  "",
  "Date: 2026-06-22",
  "",
  "The Gayini remote-sensing repo should import only the clean hydrology products from this repository. It should not download, clean or call WaterNSW/BoM gauge APIs itself.",
  "",
  "Approved import products:",
  "",
  "- `data_processed/murrumbidgee_daily_flow_all_gauges.csv`",
  "- `data_processed/murrumbidgee_monthly_flow_all_gauges.csv`",
  "- `data_processed/murrumbidgee_water_year_flow_all_gauges.csv`",
  "- `data_processed/candidate_gauge_shortlist.csv`",
  "",
  "The daily table preserves raw values and units and also provides standardised `flow_mld` and `flow_m3s` fields. The monthly and water-year tables are derived summaries for July-June hydrological years. The station shortlist remains the source of gauge identity and upstream/local/downstream interpretation.",
  "",
  "Review before joining to remote-sensing outputs:",
  "",
  "- Confirm the six-gauge shortlist remains the desired scope.",
  "- Check `Output/diagnostics/daily_flow_station_coverage_summary.csv` for coverage and missingness.",
  "- Check `Output/diagnostics/daily_flow_download_checks.csv` for warnings before interpreting recent RS periods.",
  "- Keep unit handling explicit: WaterNSW raw discharge is ML/day and `flow_m3s` is converted using 1 ML/day = 1 / 86.4 m3/s."
)

writeLines(export_contract, file.path(root_dir, "docs/export_contract_to_gayini.md"))

message("Wrote monthly/water-year flow summaries and Gayini export contract.")

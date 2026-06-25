## gauge_summary_functions.R
## Helper functions for hydrology summaries.

make_water_year <- function(date, start_month = 7) {
  date <- as.Date(date)
  year <- lubridate::year(date)
  month <- lubridate::month(date)

  dplyr::if_else(
    month >= start_month,
    year + 1L,
    year
  )
}

safe_mean <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

safe_median <- function(x) {
  if (all(is.na(x))) NA_real_ else stats::median(x, na.rm = TRUE)
}

safe_max <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

safe_sum <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}

safe_quantile <- function(x, probs) {
  if (all(is.na(x))) NA_real_ else stats::quantile(x, probs = probs, na.rm = TRUE, names = FALSE)
}

summarise_daily_flow_to_water_year <- function(data,
                                               date_col = "date",
                                               flow_col = "flow_mld",
                                               start_month = 7) {
  station_thresholds <- data |>
    dplyr::group_by(.data$station_id) |>
    dplyr::summarise(
      station_p75_flow_mld = safe_quantile(.data[[flow_col]], probs = 0.75),
      station_p90_flow_mld = safe_quantile(.data[[flow_col]], probs = 0.90),
      .groups = "drop"
    )

  data |>
    dplyr::mutate(
      water_year = make_water_year(.data[[date_col]], start_month = start_month)
    ) |>
    dplyr::left_join(station_thresholds, by = "station_id") |>
    dplyr::group_by(.data$station_id, .data$station_name, .data$water_year) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      n_flow_days = sum(!is.na(.data[[flow_col]])),
      missing_days = n_days - n_flow_days,
      missing_pct = round(100 * missing_days / n_days, 2),
      mean_flow_mld = safe_mean(.data[[flow_col]]),
      median_flow_mld = safe_median(.data[[flow_col]]),
      max_flow_mld = safe_max(.data[[flow_col]]),
      total_flow_ml = safe_sum(.data[[flow_col]]),
      p90_flow_mld = safe_quantile(.data[[flow_col]], probs = 0.90),
      n_days_above_station_p75 = sum(.data[[flow_col]] > .data$station_p75_flow_mld, na.rm = TRUE),
      n_days_above_station_p90 = sum(.data[[flow_col]] > .data$station_p90_flow_mld, na.rm = TRUE),
      .groups = "drop"
    )
}

summarise_daily_flow_to_month <- function(data) {
  data |>
    dplyr::mutate(month_start = as.Date(sprintf("%04d-%02d-01", calendar_year, month))) |>
    dplyr::group_by(station_id, station_name, calendar_year, month, month_start) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      n_flow_days = sum(!is_missing),
      missing_days = sum(is_missing),
      missing_pct = round(100 * missing_days / n_days, 2),
      mean_flow_mld = safe_mean(flow_mld),
      median_flow_mld = safe_median(flow_mld),
      max_flow_mld = safe_max(flow_mld),
      total_flow_ml = safe_sum(flow_mld),
      .groups = "drop"
    )
}

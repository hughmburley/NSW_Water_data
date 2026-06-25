## gauge_cleaning_functions.R
## Cleaning and QA helpers for daily flow/discharge tables.

convert_flow_units <- function(value_raw, unit_raw) {
  unit_lower <- stringr::str_to_lower(unit_raw)

  flow_mld <- dplyr::case_when(
    is.na(value_raw) ~ NA_real_,
    stringr::str_detect(unit_lower, "megalitres/day|ml/day|ml/d|megalitres per day") ~ value_raw,
    stringr::str_detect(unit_lower, "m3/s|cubic metres per second|cumecs") ~ value_raw * 86.4,
    TRUE ~ NA_real_
  )

  flow_m3s <- dplyr::case_when(
    is.na(flow_mld) ~ NA_real_,
    TRUE ~ flow_mld / 86.4
  )

  tibble::tibble(flow_mld = flow_mld, flow_m3s = flow_m3s)
}

clean_daily_flow <- function(raw_data,
                             station_id,
                             station_name,
                             start_date = as.Date("1988-07-01")) {
  if (nrow(raw_data) == 0) {
    return(tibble::tibble())
  }

  latest_date <- max(as.Date(raw_data$date), na.rm = TRUE)
  date_grid <- tibble::tibble(date = seq(as.Date(start_date), latest_date, by = "1 day"))

  cleaned <- date_grid |>
    dplyr::left_join(raw_data, by = "date") |>
    dplyr::mutate(
      station_id = dplyr::coalesce(as.character(.data$station_id), .env$station_id),
      station_name = dplyr::coalesce(.data$station_name, .env$station_name),
      calendar_year = lubridate::year(date),
      month = lubridate::month(date),
      water_year = make_water_year(date),
      source_system = dplyr::coalesce(source_system, "waternsw_realtime_api"),
      value_raw = suppressWarnings(as.numeric(value_raw)),
      unit_raw = dplyr::coalesce(unit_raw, "Megalitres/Day"),
      quality_code = as.character(quality_code),
      quality_label = as.character(quality_label),
      is_quality_unavailable = quality_code %in% c("201", "255") |
        stringr::str_detect(stringr::str_to_lower(quality_label), "data unavailable"),
      is_missing = is.na(value_raw) | is_quality_unavailable,
      is_provisional = dplyr::coalesce(
        stringr::str_detect(stringr::str_to_lower(quality_label), "subject to change|provisional"),
        FALSE
      ) | quality_code %in% c("140"),
      is_estimated = dplyr::coalesce(
        stringr::str_detect(stringr::str_to_lower(quality_label), "estimat"),
        FALSE
      ),
      download_timestamp = dplyr::coalesce(as.character(.data$download_timestamp), NA_character_),
      source_url_or_package = dplyr::coalesce(as.character(.data$source_url_or_package), "WaterNSW direct get_ts_traces API")
    )

  converted <- convert_flow_units(cleaned$value_raw, cleaned$unit_raw)

  dplyr::bind_cols(cleaned, converted) |>
    dplyr::mutate(
      flow_mld = dplyr::if_else(is_missing, NA_real_, flow_mld),
      flow_m3s = dplyr::if_else(is_missing, NA_real_, flow_m3s)
    ) |>
    dplyr::select(
      station_id,
      station_name,
      date,
      calendar_year,
      month,
      water_year,
      source_system,
      value_raw,
      unit_raw,
      flow_mld,
      flow_m3s,
      quality_code,
      quality_label,
      is_missing,
      is_provisional,
      is_estimated,
      download_timestamp,
      source_url_or_package
    )
}

make_daily_flow_download_checks <- function(cleaned_data, recent_start = as.Date("2013-07-01")) {
  duplicate_count <- cleaned_data |>
    dplyr::count(station_id, date) |>
    dplyr::filter(n > 1) |>
    nrow()

  missing_station_id <- sum(is.na(cleaned_data$station_id) | cleaned_data$station_id == "")
  negative_flow <- sum(cleaned_data$flow_mld < 0, na.rm = TRUE)
  unknown_units <- sum(!cleaned_data$is_missing & !is.na(cleaned_data$value_raw) & is.na(cleaned_data$flow_mld))

  recent_missing <- cleaned_data |>
    dplyr::filter(date >= recent_start) |>
    dplyr::group_by(station_id, station_name) |>
    dplyr::summarise(
      recent_days = dplyr::n(),
      recent_missing_days = sum(is_missing),
      recent_missing_pct = round(100 * recent_missing_days / recent_days, 2),
      .groups = "drop"
    )

  dplyr::bind_rows(
    tibble::tibble(check_name = "no_duplicate_station_date_rows", status = ifelse(duplicate_count == 0, "pass", "fail"), check_value = duplicate_count, note = "Duplicate station_id x date rows after cleaning."),
    tibble::tibble(check_name = "no_missing_station_id", status = ifelse(missing_station_id == 0, "pass", "fail"), check_value = missing_station_id, note = "Rows with missing station_id."),
    tibble::tibble(check_name = "no_negative_flow_values", status = ifelse(negative_flow == 0, "pass", "fail"), check_value = negative_flow, note = "Negative flow_mld values."),
    tibble::tibble(check_name = "units_known_for_nonmissing_values", status = ifelse(unknown_units == 0, "pass", "warn"), check_value = unknown_units, note = "Non-missing raw values with unknown/unsupported unit."),
    recent_missing |>
      dplyr::transmute(
        check_name = paste0("recent_missing_pct_", station_id),
        status = ifelse(recent_missing_pct > 20, "warn", "pass"),
        check_value = recent_missing_pct,
        note = paste0(station_name, ": missing days from ", recent_start, " onward.")
      )
  )
}

summarise_station_coverage <- function(cleaned_data) {
  cleaned_data |>
    dplyr::group_by(station_id, station_name, source_system) |>
    dplyr::summarise(
      first_date = min(date, na.rm = TRUE),
      last_date = max(date, na.rm = TRUE),
      n_days = dplyr::n(),
      n_flow_days = sum(!is_missing),
      n_missing = sum(is_missing),
      missing_pct = round(100 * n_missing / n_days, 2),
      unit_summary = paste(sort(unique(unit_raw[!is.na(unit_raw)])), collapse = "; "),
      first_nonmissing_date = min(date[!is_missing], na.rm = TRUE),
      last_nonmissing_date = max(date[!is_missing], na.rm = TRUE),
      .groups = "drop"
    )
}

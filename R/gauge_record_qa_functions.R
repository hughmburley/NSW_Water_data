## gauge_record_qa_functions.R
## Record-status and cross-gauge consistency helpers for Task 03c.

make_nov_oct_year <- function(date) {
  date <- as.Date(date)
  year <- lubridate::year(date)
  month <- lubridate::month(date)
  dplyr::if_else(month >= 11, year + 1L, year)
}

as_logical_col <- function(x) {
  if (is.logical(x)) {
    return(x)
  }
  tolower(as.character(x)) %in% c("true", "1", "yes")
}

complete_daily_station_grid <- function(daily_flow) {
  daily_flow <- daily_flow |>
    dplyr::mutate(
      date = as.Date(.data$date),
      month_start = as.Date(.data$month_start),
      station_id = as.character(.data$station_id),
      is_missing = as_logical_col(.data$is_missing),
      dplyr::across(
        c(
          "serious_deficiency_12mo",
          "severe_deficiency_12mo",
          "serious_deficiency_24mo",
          "severe_deficiency_24mo",
          "serious_deficiency_36mo",
          "severe_deficiency_36mo"
        ),
        as_logical_col
      )
    )

  station_meta <- daily_flow |>
    dplyr::group_by(.data$station_id, .data$station_name) |>
    dplyr::summarise(
      source_first_date = min(.data$date),
      source_last_date = max(.data$date),
      .groups = "drop"
    )

  drought_months <- daily_flow |>
    dplyr::select(
      "month_start",
      "calendar_year",
      "month",
      "water_year",
      "drought_context_class",
      "serious_deficiency_12mo",
      "severe_deficiency_12mo",
      "serious_deficiency_24mo",
      "severe_deficiency_24mo",
      "serious_deficiency_36mo",
      "severe_deficiency_36mo"
    ) |>
    dplyr::distinct()

  date_grid <- tidyr::expand_grid(
    station_meta,
    date = seq(min(daily_flow$date), max(daily_flow$date), by = "day")
  ) |>
    dplyr::mutate(
      calendar_year = lubridate::year(.data$date),
      month = lubridate::month(.data$date),
      water_year = make_water_year(.data$date),
      nov_oct_year = make_nov_oct_year(.data$date),
      month_start = as.Date(sprintf("%04d-%02d-01", .data$calendar_year, .data$month))
    )

  daily_payload <- daily_flow |>
    dplyr::select(-dplyr::any_of(c("calendar_year", "month", "water_year", "month_start")))

  date_grid |>
    dplyr::left_join(daily_payload, by = c("station_id", "station_name", "date")) |>
    dplyr::left_join(
      drought_months,
      by = c("month_start", "calendar_year", "month", "water_year"),
      suffix = c("", "_context")
    ) |>
    dplyr::mutate(
      drought_context_class = dplyr::coalesce(.data$drought_context_class, .data$drought_context_class_context),
      serious_deficiency_12mo = dplyr::coalesce(.data$serious_deficiency_12mo, .data$serious_deficiency_12mo_context),
      severe_deficiency_12mo = dplyr::coalesce(.data$severe_deficiency_12mo, .data$severe_deficiency_12mo_context),
      serious_deficiency_24mo = dplyr::coalesce(.data$serious_deficiency_24mo, .data$serious_deficiency_24mo_context),
      severe_deficiency_24mo = dplyr::coalesce(.data$severe_deficiency_24mo, .data$severe_deficiency_24mo_context),
      serious_deficiency_36mo = dplyr::coalesce(.data$serious_deficiency_36mo, .data$serious_deficiency_36mo_context),
      severe_deficiency_36mo = dplyr::coalesce(.data$severe_deficiency_36mo, .data$severe_deficiency_36mo_context)
    ) |>
    dplyr::select(-dplyr::ends_with("_context")) |>
    dplyr::mutate(
      quality_code = as.character(.data$quality_code),
      quality_label = as.character(.data$quality_label),
      is_unavailable_quality = .data$quality_code %in% c("201", "255") |
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$quality_label, "")), "data unavailable"),
      is_missing = dplyr::if_else(
        .data$date < .data$source_first_date | .data$date > .data$source_last_date,
        TRUE,
        dplyr::coalesce(.data$is_missing, TRUE)
      ),
      flow_mld = dplyr::if_else(.data$is_missing, NA_real_, .data$flow_mld),
      flow_m3s = dplyr::if_else(.data$is_missing, NA_real_, .data$flow_m3s),
      record_status = dplyr::case_when(
        .data$date < .data$source_first_date | .data$date > .data$source_last_date ~ "outside_active_record",
        .data$is_missing & .data$is_unavailable_quality ~ "missing_likely_api_or_quality_gap",
        .data$is_missing ~ "missing_within_active_record",
        .data$flow_mld > 0 ~ "valid_positive_flow",
        .data$flow_mld == 0 ~ "valid_zero_flow",
        TRUE ~ "missing_within_active_record"
      ),
      record_status_reason = dplyr::case_when(
        .data$record_status == "outside_active_record" ~ "Date is outside the source-returned daily record span for this station.",
        .data$record_status == "missing_likely_api_or_quality_gap" ~ "WaterNSW unavailable-quality code or label; keep as missing, not zero flow.",
        .data$record_status == "missing_within_active_record" ~ "Missing daily flow inside the station record span.",
        .data$record_status == "valid_positive_flow" ~ "Usable non-missing positive discharge.",
        .data$record_status == "valid_zero_flow" ~ "Usable non-missing zero discharge before upstream consistency checks.",
        TRUE ~ "Unclassified record status."
      )
    )
}

gauge_pairs <- function() {
  tibble::tribble(
    ~pair_id, ~upstream_station_id, ~upstream_station_name, ~downstream_station_id, ~downstream_station_name,
    "darlington_to_hay", "410021", "Darlington Point", "410136", "Hay Weir",
    "hay_to_maude", "410136", "Hay Weir", "410040", "Maude Weir",
    "maude_to_redbank", "410040", "Maude Weir", "410041", "Redbank Weir",
    "maude_to_balranald", "410040", "Maude Weir", "410130", "Balranald Weir",
    "redbank_to_balranald", "410041", "Redbank Weir", "410130", "Balranald Weir"
  )
}

make_pairwise_daily_checks <- function(record_daily, positive_threshold_mld = 100) {
  pairs <- gauge_pairs()
  upstream <- record_daily |>
    dplyr::select(
      upstream_station_id = "station_id",
      date = "date",
      upstream_flow_mld = "flow_mld",
      upstream_record_status = "record_status"
    )
  downstream <- record_daily |>
    dplyr::select(
      downstream_station_id = "station_id",
      date = "date",
      downstream_flow_mld = "flow_mld",
      downstream_record_status = "record_status"
    )

  pairs |>
    dplyr::left_join(upstream, by = "upstream_station_id", relationship = "many-to-many") |>
    dplyr::left_join(downstream, by = c("downstream_station_id", "date")) |>
    dplyr::mutate(
      flow_ratio_downstream_over_upstream = dplyr::if_else(
        !is.na(.data$upstream_flow_mld) & .data$upstream_flow_mld > 0 & !is.na(.data$downstream_flow_mld),
        .data$downstream_flow_mld / .data$upstream_flow_mld,
        NA_real_
      ),
      absolute_difference_mld = dplyr::if_else(
        !is.na(.data$upstream_flow_mld) & !is.na(.data$downstream_flow_mld),
        .data$downstream_flow_mld - .data$upstream_flow_mld,
        NA_real_
      ),
      zero_downstream_upstream_positive_flag = !is.na(.data$downstream_flow_mld) &
        .data$downstream_flow_mld == 0 &
        !is.na(.data$upstream_flow_mld) &
        .data$upstream_flow_mld > positive_threshold_mld,
      missing_downstream_upstream_available_flag = .data$downstream_record_status %in% c("missing_within_active_record", "missing_likely_api_or_quality_gap") &
        !is.na(.data$upstream_flow_mld) &
        .data$upstream_flow_mld > positive_threshold_mld
    )
}

apply_zero_flow_suspect_flags <- function(record_daily, pairwise_checks) {
  suspect_downstream <- pairwise_checks |>
    dplyr::filter(.data$zero_downstream_upstream_positive_flag) |>
    dplyr::distinct(station_id = .data$downstream_station_id, .data$date) |>
    dplyr::mutate(suspect_zero_flag = TRUE)

  record_daily |>
    dplyr::left_join(suspect_downstream, by = c("station_id", "date")) |>
    dplyr::mutate(
      suspect_zero_flag = dplyr::coalesce(.data$suspect_zero_flag, FALSE),
      record_status = dplyr::if_else(
        .data$record_status == "valid_zero_flow" & .data$suspect_zero_flag,
        "suspect_zero_flow_upstream_positive",
        .data$record_status
      ),
      record_status_reason = dplyr::if_else(
        .data$record_status == "suspect_zero_flow_upstream_positive",
        "Zero flow occurs while an upstream/nearby gauge has >100 ML/day on the same date; site/gauge review required.",
        .data$record_status_reason
      )
    ) |>
    dplyr::select(-"suspect_zero_flag")
}

find_status_runs <- function(record_daily, status_values) {
  record_daily |>
    dplyr::arrange(.data$station_id, .data$date) |>
    dplyr::group_by(.data$station_id, .data$station_name) |>
    dplyr::mutate(
      in_run = .data$record_status %in% status_values,
      run_id = cumsum(.data$in_run != dplyr::lag(.data$in_run, default = dplyr::first(.data$in_run)))
    ) |>
    dplyr::filter(.data$in_run) |>
    dplyr::group_by(.data$station_id, .data$station_name, .data$run_id) |>
    dplyr::summarise(
      run_start = min(.data$date),
      run_end = max(.data$date),
      run_days = dplyr::n(),
      record_status_values = paste(sort(unique(.data$record_status)), collapse = "; "),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$station_id, .data$run_start)
}

make_monthly_record_status_summary <- function(record_daily) {
  record_daily |>
    dplyr::group_by(.data$station_id, .data$station_name, .data$month_start, .data$calendar_year, .data$month, .data$water_year, .data$drought_context_class) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      valid_positive_flow_days = sum(.data$record_status == "valid_positive_flow"),
      valid_zero_flow_days = sum(.data$record_status == "valid_zero_flow"),
      suspect_zero_flow_days = sum(.data$record_status == "suspect_zero_flow_upstream_positive"),
      missing_within_active_record_days = sum(.data$record_status == "missing_within_active_record"),
      missing_likely_api_or_quality_gap_days = sum(.data$record_status == "missing_likely_api_or_quality_gap"),
      outside_active_record_days = sum(.data$record_status == "outside_active_record"),
      mean_flow_mld = ifelse(all(is.na(.data$flow_mld)), NA_real_, mean(.data$flow_mld, na.rm = TRUE)),
      total_flow_ml = ifelse(all(is.na(.data$flow_mld)), NA_real_, sum(.data$flow_mld, na.rm = TRUE)),
      .groups = "drop"
    )
}

make_pairwise_period_ratios <- function(record_daily, period_col, min_overlap_days = 180) {
  pairs <- gauge_pairs()
  period_sym <- rlang::sym(period_col)

  valid_daily <- record_daily |>
    dplyr::filter(.data$record_status %in% c("valid_positive_flow", "valid_zero_flow", "suspect_zero_flow_upstream_positive")) |>
    dplyr::select("station_id", "date", period = !!period_sym, "flow_mld")

  upstream <- valid_daily |>
    dplyr::select(upstream_station_id = "station_id", "date", "period", upstream_flow_mld = "flow_mld")
  downstream <- valid_daily |>
    dplyr::select(downstream_station_id = "station_id", "date", "period", downstream_flow_mld = "flow_mld")

  pairs |>
    dplyr::left_join(upstream, by = "upstream_station_id", relationship = "many-to-many") |>
    dplyr::left_join(downstream, by = c("downstream_station_id", "date", "period")) |>
    dplyr::group_by(.data$pair_id, .data$upstream_station_id, .data$upstream_station_name, .data$downstream_station_id, .data$downstream_station_name, .data$period) |>
    dplyr::summarise(
      upstream_valid_days = sum(!is.na(.data$upstream_flow_mld)),
      downstream_valid_days = sum(!is.na(.data$downstream_flow_mld)),
      overlapping_valid_days = sum(!is.na(.data$upstream_flow_mld) & !is.na(.data$downstream_flow_mld)),
      upstream_total_ml = sum(.data$upstream_flow_mld[!is.na(.data$upstream_flow_mld) & !is.na(.data$downstream_flow_mld)], na.rm = TRUE),
      downstream_total_ml = sum(.data$downstream_flow_mld[!is.na(.data$upstream_flow_mld) & !is.na(.data$downstream_flow_mld)], na.rm = TRUE),
      ratio_downstream_over_upstream = dplyr::if_else(
        .data$overlapping_valid_days >= min_overlap_days & .data$upstream_total_ml > 0,
        .data$downstream_total_ml / .data$upstream_total_ml,
        NA_real_
      ),
      insufficient_overlap_flag = .data$overlapping_valid_days < min_overlap_days,
      .groups = "drop"
    ) |>
    dplyr::rename(!!period_col := period)
}

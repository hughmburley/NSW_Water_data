## drought_index_functions.R
## BOM rainfall-deficiency context helpers.

download_bom_monthly_rainfall_html <- function(station_id,
                                               raw_dir = "data_raw/bom_drought",
                                               force_download = FALSE) {
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  url <- paste0(
    "http://www.bom.gov.au/jsp/ncc/cdio/weatherData/av?",
    "p_nccObsCode=139&p_display_type=dataFile&p_stn_num=",
    station_id
  )
  raw_path <- file.path(raw_dir, paste0("bom_cdo_monthly_rainfall_", station_id, ".html"))

  if (!file.exists(raw_path) || force_download) {
    response <- httr::GET(url, httr::user_agent("MurrumbidgeeGaugeWorkflow/0.1"), httr::timeout(60))
    httr::stop_for_status(response)
    writeLines(httr::content(response, "text", encoding = "UTF-8"), raw_path, useBytes = TRUE)
  }

  list(path = raw_path, url = url)
}

parse_bom_monthly_rainfall_html <- function(raw_path, station_id) {
  page <- rvest::read_html(raw_path)
  station_name <- rvest::html_text2(rvest::html_element(page, "h2"))
  tables <- rvest::html_table(page, fill = TRUE)

  if (length(tables) < 1) {
    stop("No rainfall table found in BOM CDO monthly rainfall page: ", raw_path)
  }

  monthly_wide <- tables[[1]]
  month_cols <- month.abb

  monthly_wide |>
    dplyr::filter(.data$Year != "Graph") |>
    dplyr::mutate(calendar_year = suppressWarnings(as.integer(.data$Year))) |>
    tidyr::pivot_longer(
      dplyr::all_of(month_cols),
      names_to = "month_abbrev",
      values_to = "rainfall_month_mm"
    ) |>
    dplyr::mutate(
      station_id = station_id,
      station_name = station_name,
      month = match(.data$month_abbrev, month.abb),
      month_start = as.Date(sprintf("%04d-%02d-01", .data$calendar_year, .data$month)),
      rainfall_month_mm = suppressWarnings(as.numeric(.data$rainfall_month_mm)),
      water_year = make_water_year(.data$month_start)
    ) |>
    dplyr::select(station_id, station_name, month_start, calendar_year, month, water_year, rainfall_month_mm) |>
    dplyr::arrange(.data$month_start)
}

rolling_rainfall <- function(data, window_months) {
  stats::filter(data$rainfall_month_mm, rep(1, window_months), sides = 1) |>
    as.numeric()
}

percent_rank_leq <- function(value, reference_values) {
  reference_values <- reference_values[!is.na(reference_values)]
  if (is.na(value) || length(reference_values) < 20) {
    return(NA_real_)
  }
  100 * mean(reference_values <= value)
}

rainfall_decile <- function(percentile) {
  dplyr::case_when(
    is.na(percentile) ~ NA_integer_,
    percentile <= 0 ~ 1L,
    percentile >= 100 ~ 10L,
    TRUE ~ pmax(1L, pmin(10L, ceiling(percentile / 10)))
  )
}

classify_drought_context <- function(percentile_12mo) {
  dplyr::case_when(
    is.na(percentile_12mo) ~ "unknown",
    percentile_12mo <= 5 ~ "severe_rainfall_deficiency",
    percentile_12mo <= 10 ~ "serious_rainfall_deficiency",
    percentile_12mo <= 30 ~ "below_average",
    percentile_12mo < 70 ~ "near_average",
    TRUE ~ "above_average"
  )
}

build_bom_station_drought_context <- function(rainfall_monthly,
                                              flow_months,
                                              source_url_or_file,
                                              spatial_target = "balranald_rsl_station_proxy_for_gayini_lowbidgee") {
  windows <- c(1, 3, 6, 12, 24, 36)
  out <- rainfall_monthly

  for (window in windows) {
    value_col <- paste0("rainfall_", ifelse(window == 1, "month", paste0(window, "mo")), "_mm")
    if (window == 1) {
      out[[value_col]] <- out$rainfall_month_mm
    } else {
      out[[value_col]] <- rolling_rainfall(out, window)
    }
  }

  for (window in windows) {
    prefix <- ifelse(window == 1, "rainfall_month", paste0("rainfall_", window, "mo"))
    value_col <- paste0(prefix, "_mm")
    mean_col <- paste0(prefix, "_mean_mm")
    pom_col <- paste0(prefix, "_percent_of_mean")
    percentile_col <- paste0(prefix, "_percentile")
    decile_col <- paste0(prefix, "_decile")

    out <- out |>
      dplyr::group_by(.data$month) |>
      dplyr::mutate(
        "{mean_col}" := mean(.data[[value_col]], na.rm = TRUE),
        "{pom_col}" := dplyr::if_else(!is.na(.data[[value_col]]) & .data[[mean_col]] > 0, 100 * .data[[value_col]] / .data[[mean_col]], NA_real_),
        "{percentile_col}" := vapply(.data[[value_col]], percent_rank_leq, numeric(1), reference_values = .data[[value_col]]),
        "{decile_col}" := rainfall_decile(.data[[percentile_col]])
      ) |>
      dplyr::ungroup()
  }

  out |>
    dplyr::filter(.data$month_start %in% flow_months) |>
    dplyr::mutate(
      source_family = "bom_station_rainfall_proxy",
      spatial_target = spatial_target,
      serious_deficiency_12mo = .data$rainfall_12mo_percentile <= 10,
      severe_deficiency_12mo = .data$rainfall_12mo_percentile <= 5,
      serious_deficiency_24mo = .data$rainfall_24mo_percentile <= 10,
      severe_deficiency_24mo = .data$rainfall_24mo_percentile <= 5,
      serious_deficiency_36mo = .data$rainfall_36mo_percentile <= 10,
      severe_deficiency_36mo = .data$rainfall_36mo_percentile <= 5,
      drought_context_class = classify_drought_context(.data$rainfall_12mo_percentile),
      data_quality_note = "BOM Climate Data Online station-rainfall proxy. Percentiles/deciles are calculated locally from station monthly rainfall history by ending calendar month.",
      source_url_or_file = source_url_or_file,
      created_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    ) |>
    dplyr::select(
      month_start,
      calendar_year,
      month,
      water_year,
      source_family,
      spatial_target,
      rainfall_month_mm,
      rainfall_3mo_mm,
      rainfall_6mo_mm,
      rainfall_12mo_mm,
      rainfall_24mo_mm,
      rainfall_36mo_mm,
      rainfall_month_percent_of_mean,
      rainfall_3mo_percent_of_mean,
      rainfall_6mo_percent_of_mean,
      rainfall_12mo_percent_of_mean,
      rainfall_24mo_percent_of_mean,
      rainfall_36mo_percent_of_mean,
      rainfall_month_percentile,
      rainfall_3mo_percentile,
      rainfall_6mo_percentile,
      rainfall_12mo_percentile,
      rainfall_24mo_percentile,
      rainfall_36mo_percentile,
      rainfall_month_decile,
      rainfall_3mo_decile,
      rainfall_6mo_decile,
      rainfall_12mo_decile,
      rainfall_24mo_decile,
      rainfall_36mo_decile,
      serious_deficiency_12mo,
      severe_deficiency_12mo,
      serious_deficiency_24mo,
      severe_deficiency_24mo,
      serious_deficiency_36mo,
      severe_deficiency_36mo,
      drought_context_class,
      data_quality_note,
      source_url_or_file,
      created_timestamp
    )
}

summarise_drought_to_water_year <- function(monthly_context) {
  monthly_context |>
    dplyr::group_by(.data$water_year, .data$source_family, .data$spatial_target) |>
    dplyr::summarise(
      n_months = dplyr::n(),
      n_months_with_context = sum(!is.na(.data$rainfall_12mo_percentile)),
      min_rainfall_12mo_percentile = min(.data$rainfall_12mo_percentile, na.rm = TRUE),
      mean_rainfall_12mo_percentile = mean(.data$rainfall_12mo_percentile, na.rm = TRUE),
      min_rainfall_24mo_percentile = min(.data$rainfall_24mo_percentile, na.rm = TRUE),
      mean_rainfall_24mo_percentile = mean(.data$rainfall_24mo_percentile, na.rm = TRUE),
      min_rainfall_36mo_percentile = min(.data$rainfall_36mo_percentile, na.rm = TRUE),
      mean_rainfall_36mo_percentile = mean(.data$rainfall_36mo_percentile, na.rm = TRUE),
      n_serious_deficiency_12mo_months = sum(.data$serious_deficiency_12mo, na.rm = TRUE),
      n_severe_deficiency_12mo_months = sum(.data$severe_deficiency_12mo, na.rm = TRUE),
      n_serious_deficiency_24mo_months = sum(.data$serious_deficiency_24mo, na.rm = TRUE),
      n_severe_deficiency_24mo_months = sum(.data$severe_deficiency_24mo, na.rm = TRUE),
      n_serious_deficiency_36mo_months = sum(.data$serious_deficiency_36mo, na.rm = TRUE),
      n_severe_deficiency_36mo_months = sum(.data$severe_deficiency_36mo, na.rm = TRUE),
      drought_context_class_water_year = dplyr::case_when(
        n_severe_deficiency_12mo_months > 0 | n_severe_deficiency_24mo_months > 0 | n_severe_deficiency_36mo_months > 0 ~ "severe_rainfall_deficiency",
        n_serious_deficiency_12mo_months > 0 | n_serious_deficiency_24mo_months > 0 | n_serious_deficiency_36mo_months > 0 ~ "serious_rainfall_deficiency",
        mean_rainfall_12mo_percentile <= 30 ~ "below_average",
        mean_rainfall_12mo_percentile < 70 ~ "near_average",
        mean_rainfall_12mo_percentile >= 70 ~ "above_average",
        TRUE ~ "unknown"
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      dplyr::across(
        c(
          min_rainfall_12mo_percentile,
          mean_rainfall_12mo_percentile,
          min_rainfall_24mo_percentile,
          mean_rainfall_24mo_percentile,
          min_rainfall_36mo_percentile,
          mean_rainfall_36mo_percentile
        ),
        ~ dplyr::if_else(is.infinite(.x) | is.nan(.x), NA_real_, .x)
      )
    )
}

largest_missing_run <- function(data) {
  data <- data |>
    dplyr::arrange(.data$date) |>
    dplyr::mutate(run_id = cumsum(.data$is_missing != dplyr::lag(.data$is_missing, default = dplyr::first(.data$is_missing))))

  runs <- data |>
    dplyr::filter(.data$is_missing) |>
    dplyr::group_by(.data$run_id) |>
    dplyr::summarise(
      largest_missing_run_days = dplyr::n(),
      largest_missing_run_start = min(.data$date),
      largest_missing_run_end = max(.data$date),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$largest_missing_run_days))

  if (nrow(runs) == 0) {
    tibble::tibble(largest_missing_run_days = 0L, largest_missing_run_start = as.Date(NA), largest_missing_run_end = as.Date(NA))
  } else {
    dplyr::slice(runs, 1) |>
      dplyr::select("largest_missing_run_days", "largest_missing_run_start", "largest_missing_run_end")
  }
}

make_flow_missingness_drought_checks <- function(daily_with_context) {
  serious_or_severe <- daily_with_context$serious_deficiency_12mo %in% TRUE |
    daily_with_context$severe_deficiency_12mo %in% TRUE |
    daily_with_context$serious_deficiency_24mo %in% TRUE |
    daily_with_context$severe_deficiency_24mo %in% TRUE |
    daily_with_context$serious_deficiency_36mo %in% TRUE |
    daily_with_context$severe_deficiency_36mo %in% TRUE

  daily_with_context <- daily_with_context |>
    dplyr::mutate(
      in_serious_or_severe_drought_context = serious_or_severe,
      is_true_zero_flow = !.data$is_missing & !is.na(.data$flow_mld) & .data$flow_mld == 0
    )

  station_summary <- daily_with_context |>
    dplyr::group_by(.data$station_id, .data$station_name) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      n_missing_flow_days = sum(.data$is_missing),
      missing_flow_pct = round(100 * .data$n_missing_flow_days / .data$n_days, 2),
      n_true_zero_flow_days = sum(.data$is_true_zero_flow),
      first_true_zero_flow_date = ifelse(any(.data$is_true_zero_flow), as.character(min(.data$date[.data$is_true_zero_flow])), NA_character_),
      last_true_zero_flow_date = ifelse(any(.data$is_true_zero_flow), as.character(max(.data$date[.data$is_true_zero_flow])), NA_character_),
      n_true_zero_flow_days_in_serious_or_severe_drought_context = sum(.data$is_true_zero_flow & .data$in_serious_or_severe_drought_context, na.rm = TRUE),
      n_true_zero_flow_days_outside_serious_or_severe_drought_context = sum(.data$is_true_zero_flow & !.data$in_serious_or_severe_drought_context, na.rm = TRUE),
      n_missing_days_in_serious_or_severe_drought_context = sum(.data$is_missing & .data$in_serious_or_severe_drought_context, na.rm = TRUE),
      n_missing_days_outside_serious_or_severe_drought_context = sum(.data$is_missing & !.data$in_serious_or_severe_drought_context, na.rm = TRUE),
      n_days_without_drought_context = sum(is.na(.data$rainfall_12mo_percentile)),
      .groups = "drop"
    )

  runs <- daily_with_context |>
    dplyr::group_by(.data$station_id, .data$station_name) |>
    dplyr::group_modify(~ largest_missing_run(.x)) |>
    dplyr::ungroup()

  station_summary |>
    dplyr::left_join(runs, by = c("station_id", "station_name")) |>
    dplyr::mutate(
      missing_run_interpretation = dplyr::case_when(
        .data$n_days_without_drought_context == .data$n_days ~ "insufficient_drought_context",
        .data$n_true_zero_flow_days > 0 & .data$n_true_zero_flow_days_outside_serious_or_severe_drought_context > 0 ~ "zero_flow_needs_site_or_gauge_review",
        .data$n_true_zero_flow_days > 0 & .data$n_true_zero_flow_days_in_serious_or_severe_drought_context > 0 ~ "hydrologically_plausible_low_or_zero_flow",
        .data$n_missing_flow_days > 0 ~ "likely_api_or_quality_gap",
        TRUE ~ "no_missing_or_zero_flow_issue_detected"
      )
    )
}

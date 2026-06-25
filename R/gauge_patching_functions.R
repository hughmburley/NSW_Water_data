## gauge_patching_functions.R
## Conservative source-audit and patch helpers for Task 04a.

normalise_station_id <- function(x) {
  as.character(suppressWarnings(as.integer(as.character(x))))
}

ensure_count_columns <- function(data, columns) {
  for (column in columns) {
    if (!column %in% names(data)) {
      data[[column]] <- 0L
    }
  }
  data
}

read_review_gap_table <- function(root_dir) {
  csv_path <- file.path(root_dir, "Input/review/Murrumbidgee_gauge_missing_and_suspect_zero_table_20260622.csv")
  xlsx_path <- Sys.getenv(
    "GAUGE_MISSING_REVIEW_WORKBOOK",
    unset = file.path(root_dir, "Input/review/Murrumbidgee_gauge_missing_data_review_20260622.xlsx")
  )

  if (file.exists(csv_path)) {
    return(readr::read_csv(csv_path, show_col_types = FALSE))
  }

  if (file.exists(xlsx_path) && requireNamespace("readxl", quietly = TRUE)) {
    return(readxl::read_excel(xlsx_path, sheet = "Missing_and_zero_runs"))
  }

  tibble::tibble()
}

rebuild_gap_candidates <- function(long_missing_runs, zero_flow_runs) {
  missing_candidates <- long_missing_runs |>
    dplyr::transmute(
      issue_type = "missing_flow_data",
      station_id = as.character(.data$station_id),
      station_name = .data$station_name,
      run_start = as.Date(.data$run_start),
      run_end = as.Date(.data$run_end),
      run_days = as.integer(.data$run_days),
      current_record_status = .data$record_status_values,
      missing_vs_dry_interpretation = "genuine_missing_api_or_quality_gap_not_dry"
    )

  zero_candidates <- zero_flow_runs |>
    dplyr::filter(stringr::str_detect(.data$record_status_values, "suspect_zero_flow")) |>
    dplyr::transmute(
      issue_type = "suspect_zero_flow",
      station_id = as.character(.data$station_id),
      station_name = .data$station_name,
      run_start = as.Date(.data$run_start),
      run_end = as.Date(.data$run_end),
      run_days = as.integer(.data$run_days),
      current_record_status = .data$record_status_values,
      missing_vs_dry_interpretation = "source_zero_flow_needs_alternate_source_review"
    )

  dplyr::bind_rows(missing_candidates, zero_candidates)
}

prepare_patch_candidates <- function(review_table, long_missing_runs, zero_flow_runs) {
  candidates <- if (nrow(review_table) > 0) {
    review_table |>
      dplyr::transmute(
        issue_type = as.character(.data$issue_type),
        station_id = normalise_station_id(.data$station_id),
        station_name = as.character(.data$station_name),
        run_start = as.Date(.data$run_start),
        run_end = as.Date(.data$run_end),
        run_days = as.integer(.data$run_days),
        current_record_status = as.character(.data$current_record_status),
        missing_vs_dry_interpretation = as.character(.data$missing_vs_dry_interpretation),
        drought_context_classes = as.character(.data$drought_context_classes)
      )
  } else {
    rebuild_gap_candidates(long_missing_runs, zero_flow_runs) |>
      dplyr::mutate(drought_context_classes = NA_character_)
  }

  candidates |>
    dplyr::mutate(
      issue_id = sprintf(
        "%s_%s_%s_%s",
        .data$station_id,
        .data$issue_type,
        format(.data$run_start, "%Y%m%d"),
        format(.data$run_end, "%Y%m%d")
      ),
      priority = dplyr::case_when(
        .data$station_id == "410041" & .data$run_start == as.Date("1993-02-01") ~ "very_high",
        .data$station_id == "410130" & .data$issue_type == "suspect_zero_flow" ~ "very_high",
        .data$run_start >= as.Date("2020-01-01") & .data$run_days >= 180 ~ "high",
        .data$station_id == "410136" & .data$run_start == as.Date("2016-05-01") ~ "medium",
        .data$run_days >= 180 ~ "medium",
        TRUE ~ "lower"
      ),
      automated_audit_scope = .data$priority %in% c("very_high", "high", "medium"),
      source_audit_note = dplyr::case_when(
        .data$issue_type == "suspect_zero_flow" ~ "Do not treat as dry flow unless an alternate official source confirms the zero-flow block.",
        TRUE ~ "Missing/API/quality gap; remain missing unless measured alternate observations are found."
      )
    ) |>
    dplyr::arrange(
      factor(.data$priority, levels = c("very_high", "high", "medium", "lower")),
      dplyr::desc(.data$run_days),
      .data$station_id,
      .data$run_start
    )
}

build_waternsw_trace_url <- function(station_id, start_date, end_date, variable_code = "141.01") {
  params <- list(
    site_list = as.character(station_id),
    datasource = "CP",
    data_type = "mean",
    varfrom = as.character(variable_code),
    varto = as.character(variable_code),
    interval = "day",
    multiplier = 1,
    start_time = format_waternsw_datetime(start_date),
    end_time = format_waternsw_datetime(end_date)
  )
  waternsw_build_url("get_ts_traces", 2, params)
}

make_manual_download_routes <- function(candidates) {
  dplyr::bind_rows(lapply(seq_len(nrow(candidates)), function(i) {
    row <- candidates[i, ]
    bom_call <- paste0(
      "bomWater::get_daily(parameter_type = 'Water Course Discharge', station_number = '",
      row$station_id,
      "', start_date = '",
      row$run_start,
      "', end_date = '",
      row$run_end,
      "', var = 'mean')"
    )

    tibble::tibble(
      issue_id = row$issue_id,
      station_id = row$station_id,
      station_name = row$station_name,
      issue_type = row$issue_type,
      run_start = row$run_start,
      run_end = row$run_end,
      route = c("waternsw_realtime_141_01", "bom_water_data_online", "mdba_gauge_getter"),
      source_url_or_call = c(
        build_waternsw_trace_url(row$station_id, row$run_start, row$run_end, "141.01"),
        bom_call,
        paste0("mdba_gauge_getter daily flow request for gauge ", row$station_id, " from ", row$run_start, " to ", row$run_end)
      ),
      route_note = c(
        "Exact WaterNSW get_ts_traces retry for current variable 141.01.",
        "BoM WDO fallback; if m3/s is returned, convert to ML/day by multiplying by 86.4.",
        "Optional package route only; not a hard dependency."
      )
    )
  }))
}

probe_waternsw_available <- function(timeout_seconds = 10) {
  response <- tryCatch(
    httr::GET("https://realtimedata.waternsw.com.au/water.stm", httr::timeout(timeout_seconds)),
    error = function(e) e
  )
  is.list(response) && inherits(response, "response") && httr::status_code(response) < 500
}

request_waternsw_trace_once <- function(station_id, station_name, start_date, end_date, variable_code = "141.01", timeout_seconds = 25) {
  url <- build_waternsw_trace_url(station_id, start_date, end_date, variable_code)
  response <- tryCatch(
    httr::GET(url, httr::user_agent("MurrumbidgeeGaugeWorkflow/0.1 Task04a"), httr::timeout(timeout_seconds)),
    error = function(e) e
  )

  if (!inherits(response, "response")) {
    return(list(
      data = tibble::tibble(),
      status = "request_error",
      message = conditionMessage(response),
      source_url = url
    ))
  }

  text <- httr::content(response, "text", encoding = "UTF-8")
  payload <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) e)
  if (inherits(payload, "error")) {
    return(list(
      data = tibble::tibble(),
      status = "parse_error",
      message = conditionMessage(payload),
      source_url = url
    ))
  }

  raw <- trace_to_tibble(
    payload,
    station_id = station_id,
    download_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    source_url = url
  )

  if (nrow(raw) == 0) {
    return(list(
      data = tibble::tibble(),
      status = "no_rows_returned",
      message = paste(payload$error_msg %||% "No trace rows returned"),
      source_url = url
    ))
  }

  cleaned <- clean_daily_flow(raw, station_id = station_id, station_name = station_name, start_date = start_date) |>
    dplyr::filter(.data$date >= as.Date(start_date), .data$date <= as.Date(end_date))

  list(
    data = cleaned,
    status = "returned_rows",
    message = paste0("HTTP ", httr::status_code(response)),
    source_url = url
  )
}

attempt_waternsw_for_candidates <- function(candidates, network_available) {
  audit_candidates <- candidates |>
    dplyr::filter(.data$automated_audit_scope)

  if (nrow(audit_candidates) == 0) {
    return(list(log = tibble::tibble(), observations = tibble::tibble()))
  }

  logs <- list()
  observations <- list()

  for (i in seq_len(nrow(audit_candidates))) {
    row <- audit_candidates[i, ]
    if (!network_available) {
      logs[[length(logs) + 1]] <- tibble::tibble(
        issue_id = row$issue_id,
        source = "waternsw_realtime_141_01",
        attempt_status = "not_attempted_network_unavailable",
        n_rows_returned = 0L,
        n_usable_flow_days = 0L,
        source_url_or_call = build_waternsw_trace_url(row$station_id, row$run_start, row$run_end, "141.01"),
        message = "Network probe to WaterNSW failed or was unavailable in this run."
      )
      next
    }

    chunks <- make_annual_chunks(row$run_start, row$run_end)
    chunk_data <- list()
    chunk_status <- character()
    chunk_messages <- character()
    chunk_urls <- character()

    for (j in seq_len(nrow(chunks))) {
      result <- request_waternsw_trace_once(
        station_id = row$station_id,
        station_name = row$station_name,
        start_date = chunks$chunk_start[j],
        end_date = chunks$chunk_end[j],
        variable_code = "141.01"
      )
      chunk_data[[j]] <- result$data
      chunk_status[j] <- result$status
      chunk_messages[j] <- result$message
      chunk_urls[j] <- result$source_url
      Sys.sleep(0.25)
    }

    returned <- dplyr::bind_rows(chunk_data)
    if (nrow(returned) > 0 && all(c("station_id", "date") %in% names(returned))) {
      returned <- returned |>
        dplyr::distinct(.data$station_id, .data$date, .keep_all = TRUE)
    }
    if (nrow(returned) > 0) {
      observations[[length(observations) + 1]] <- returned |>
        dplyr::mutate(issue_id = row$issue_id, audit_source = "waternsw_realtime_141_01")
    }

    logs[[length(logs) + 1]] <- tibble::tibble(
      issue_id = row$issue_id,
      source = "waternsw_realtime_141_01",
      attempt_status = paste(sort(unique(chunk_status)), collapse = "; "),
      n_rows_returned = nrow(returned),
      n_usable_flow_days = sum(!returned$is_missing, na.rm = TRUE),
      source_url_or_call = paste(chunk_urls, collapse = " | "),
      message = paste(unique(chunk_messages), collapse = " | ")
    )
  }

  list(
    log = dplyr::bind_rows(logs),
    observations = dplyr::bind_rows(observations)
  )
}

make_package_attempt_log <- function(candidates) {
  bom_available <- requireNamespace("bomWater", quietly = TRUE)
  mdba_available <- requireNamespace("MDBA_Gauge_Getter", quietly = TRUE) ||
    requireNamespace("mdba.gauge.getter", quietly = TRUE)

  dplyr::bind_rows(
    candidates |>
      dplyr::filter(.data$automated_audit_scope) |>
      dplyr::transmute(
        issue_id,
        source = "bom_water_data_online",
        attempt_status = ifelse(bom_available, "package_available_not_auto_called", "not_attempted_package_unavailable"),
        n_rows_returned = 0L,
        n_usable_flow_days = 0L,
        source_url_or_call = paste0(
          "bomWater::get_daily(parameter_type='Water Course Discharge', station_number='",
          station_id,
          "', start_date='",
          run_start,
          "', end_date='",
          run_end,
          "', var='mean')"
        ),
        message = ifelse(
          bom_available,
          "bomWater is installed; manual/interactive BoM WDO check is available. Not auto-called here to avoid uncontrolled fallback downloads.",
          "bomWater is not installed in this R environment."
        )
      ),
    candidates |>
      dplyr::filter(.data$automated_audit_scope) |>
      dplyr::transmute(
        issue_id,
        source = "mdba_gauge_getter",
        attempt_status = ifelse(mdba_available, "package_available_not_auto_called", "not_attempted_package_unavailable"),
        n_rows_returned = 0L,
        n_usable_flow_days = 0L,
        source_url_or_call = paste0("MDBA Gauge Getter check for gauge ", station_id, " ", run_start, " to ", run_end),
        message = ifelse(
          mdba_available,
          "MDBA Gauge Getter package appears available; use as optional manual check, not hard dependency.",
          "MDBA Gauge Getter package is not installed in this R environment."
        )
      ),
    candidates |>
      dplyr::filter(!.data$automated_audit_scope) |>
      dplyr::transmute(
        issue_id,
        source = "manual_followup",
        attempt_status = "not_attempted_lower_priority",
        n_rows_returned = 0L,
        n_usable_flow_days = 0L,
        source_url_or_call = NA_character_,
        message = "Lower-priority shorter historical run logged as candidate; not auto-audited in Task 04a run."
      )
  )
}

classify_original_patch_status <- function(record_status) {
  dplyr::case_when(
    record_status == "valid_positive_flow" ~ "original_waternsw_valid_positive",
    record_status == "valid_zero_flow" ~ "original_waternsw_valid_zero",
    record_status == "suspect_zero_flow_upstream_positive" ~ "original_waternsw_suspect_zero",
    record_status %in% c("missing_within_active_record", "missing_likely_api_or_quality_gap") ~ "original_waternsw_missing",
    record_status == "outside_active_record" ~ "outside_active_record",
    TRUE ~ "original_waternsw_missing"
  )
}

make_patch_source_comparison <- function(candidates, original_daily, audit_observations) {
  original_summary <- original_daily |>
    dplyr::inner_join(
      candidates |> dplyr::select(.data$issue_id, .data$station_id, .data$run_start, .data$run_end),
      by = "station_id",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(.data$date >= .data$run_start, .data$date <= .data$run_end) |>
    dplyr::group_by(.data$issue_id) |>
    dplyr::summarise(
      original_days = dplyr::n(),
      original_usable_days = sum(.data$record_status %in% c("valid_positive_flow", "valid_zero_flow", "suspect_zero_flow_upstream_positive")),
      original_missing_days = sum(.data$record_status %in% c("missing_within_active_record", "missing_likely_api_or_quality_gap")),
      original_suspect_zero_days = sum(.data$record_status == "suspect_zero_flow_upstream_positive"),
      .groups = "drop"
    )

  audit_summary <- if (nrow(audit_observations) > 0) {
    audit_observations |>
      dplyr::group_by(.data$issue_id, .data$audit_source) |>
      dplyr::summarise(
        audit_rows = dplyr::n(),
        audit_usable_days = sum(!.data$is_missing, na.rm = TRUE),
        audit_positive_days = sum(!.data$is_missing & .data$flow_mld > 0, na.rm = TRUE),
        audit_zero_days = sum(!.data$is_missing & .data$flow_mld == 0, na.rm = TRUE),
        .groups = "drop"
      )
  } else {
    tibble::tibble(issue_id = character(), audit_source = character(), audit_rows = integer(), audit_usable_days = integer(), audit_positive_days = integer(), audit_zero_days = integer())
  }

  candidates |>
    dplyr::select(.data$issue_id, .data$station_id, .data$station_name, .data$issue_type, .data$run_start, .data$run_end, .data$priority) |>
    dplyr::left_join(original_summary, by = "issue_id") |>
    dplyr::left_join(audit_summary, by = "issue_id") |>
    dplyr::mutate(
      audit_source = dplyr::coalesce(.data$audit_source, "none"),
      audit_rows = dplyr::coalesce(.data$audit_rows, 0L),
      audit_usable_days = dplyr::coalesce(.data$audit_usable_days, 0L),
      audit_positive_days = dplyr::coalesce(.data$audit_positive_days, 0L),
      audit_zero_days = dplyr::coalesce(.data$audit_zero_days, 0L),
      comparison_status = dplyr::case_when(
        .data$audit_usable_days == 0 ~ "no_alternate_usable_observations_found",
        .data$issue_type == "suspect_zero_flow" & .data$audit_positive_days > 0 ~ "source_disagreement_needs_review",
        .data$issue_type == "suspect_zero_flow" & .data$audit_zero_days == .data$original_suspect_zero_days ~ "same_source_zero_not_independent_confirmation",
        .data$issue_type == "missing_flow_data" & .data$audit_usable_days > 0 ~ "targeted_source_returned_usable_observations_review_before_fill",
        TRUE ~ "review_required"
      )
    )
}

make_patched_daily <- function(original_daily) {
  original_daily |>
    dplyr::mutate(
      original_flow_mld = .data$flow_mld,
      original_flow_m3s = .data$flow_m3s,
      original_record_status = .data$record_status,
      patch_status = classify_original_patch_status(.data$record_status),
      patch_source = dplyr::case_when(
        .data$patch_status == "outside_active_record" ~ "outside_station_record",
        TRUE ~ "waternsw_realtime_api_original"
      ),
      patch_source_url_or_call = .data$source_url_or_package,
      patch_method = "no_alternate_fill_applied",
      patch_note = dplyr::case_when(
        .data$patch_status == "original_waternsw_suspect_zero" ~ "Retained as suspect zero; not treated as dry flow without alternate source evidence.",
        .data$patch_status == "original_waternsw_missing" ~ "Retained as missing; no measured alternate observation applied.",
        .data$patch_status == "outside_active_record" ~ "Date is outside the station active record window.",
        TRUE ~ "Original WaterNSW observation retained."
      )
    )
}

summarise_patched_monthly <- function(patched_daily) {
  patched_daily |>
    dplyr::group_by(.data$station_id, .data$station_name, .data$calendar_year, .data$month, .data$water_year, .data$month_start, .data$drought_context_class) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      n_valid_flow_days = sum(!is.na(.data$flow_mld)),
      n_missing_flow_days = sum(.data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
      n_suspect_zero_days = sum(.data$patch_status == "original_waternsw_suspect_zero"),
      missing_flow_pct = round(100 * .data$n_missing_flow_days / .data$n_days, 2),
      mean_flow_mld = safe_mean(.data$flow_mld),
      median_flow_mld = safe_median(.data$flow_mld),
      max_daily_flow_mld = safe_max(.data$flow_mld),
      total_flow_ml = safe_sum(.data$flow_mld),
      record_status_summary = paste(sort(unique(.data$record_status)), collapse = "; "),
      patch_status_summary = paste(sort(unique(.data$patch_status)), collapse = "; "),
      .groups = "drop"
    )
}

summarise_patched_water_year <- function(patched_daily) {
  patched_daily |>
    dplyr::group_by(.data$station_id, .data$station_name, .data$water_year) |>
    dplyr::summarise(
      n_days = dplyr::n(),
      n_valid_flow_days = sum(!is.na(.data$flow_mld)),
      n_missing_flow_days = sum(.data$patch_status %in% c("original_waternsw_missing", "not_fillable_confirmed_missing")),
      n_suspect_zero_days = sum(.data$patch_status == "original_waternsw_suspect_zero"),
      missing_flow_pct = round(100 * .data$n_missing_flow_days / .data$n_days, 2),
      mean_flow_mld = safe_mean(.data$flow_mld),
      median_flow_mld = safe_median(.data$flow_mld),
      max_daily_flow_mld = safe_max(.data$flow_mld),
      total_flow_ml = safe_sum(.data$flow_mld),
      record_status_summary = paste(sort(unique(.data$record_status)), collapse = "; "),
      patch_status_summary = paste(sort(unique(.data$patch_status)), collapse = "; "),
      drought_context_class = paste(sort(unique(stats::na.omit(.data$drought_context_class))), collapse = "; "),
      .groups = "drop"
    )
}

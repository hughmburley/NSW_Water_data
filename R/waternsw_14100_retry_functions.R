## waternsw_14100_retry_functions.R
## Narrow WaterNSW 141.00 retry helpers for current missing-flow gaps.

make_retry_issue_id <- function(station_id, run_start, run_end) {
  paste(
    as.character(station_id),
    format(as.Date(run_start), "%Y%m%d"),
    format(as.Date(run_end), "%Y%m%d"),
    sep = "_"
  )
}

safe_file_label <- function(x) {
  stringr::str_replace_all(as.character(x), "[^A-Za-z0-9_]+", "_")
}

read_missing_gap_workbook <- function(root_dir) {
  xlsx_path <- Sys.getenv(
    "GAUGE_MISSING_REVIEW_WORKBOOK",
    unset = file.path(root_dir, "Input/review/Murrumbidgee_gauge_missing_data_review_20260622.xlsx")
  )
  if (!file.exists(xlsx_path)) {
    xlsx_path <- "C:/Users/hughb/Downloads/Murrumbidgee_gauge_missing_data_review_20260622.xlsx"
  }
  if (!file.exists(xlsx_path)) {
    stop("Missing gap workbook not found. Set GAUGE_MISSING_REVIEW_WORKBOOK or copy it to Input/review.")
  }
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Package readxl is required to read the reviewed missing-gap workbook.")
  }

  readxl::read_excel(xlsx_path, sheet = "Missing_and_zero_runs") %>%
    dplyr::mutate(
      station_id = as.character(suppressWarnings(as.integer(as.character(.data$station_id)))),
      run_start = as.Date(.data$run_start),
      run_end = as.Date(.data$run_end),
      run_days = as.integer(.data$run_days)
    ) %>%
    dplyr::filter(.data$issue_type == "missing_flow_data") %>%
    dplyr::mutate(
      issue_id = make_retry_issue_id(.data$station_id, .data$run_start, .data$run_end),
      workbook_source = xlsx_path
    ) %>%
    dplyr::select(
      .data$issue_id,
      .data$issue_type,
      .data$station_id,
      .data$station_name,
      .data$gauge_role,
      .data$distance_km_from_gayini,
      .data$run_start,
      .data$run_end,
      .data$run_days,
      .data$current_record_status,
      .data$missing_vs_dry_interpretation,
      .data$drought_context_classes,
      .data$workbook_source
    )
}

inventory_current_holdings <- function(root_dir) {
  candidate_paths <- c(
    "Codex_water_instructions.txt",
    "Input/review/Murrumbidgee_gauge_missing_data_review_20260622.xlsx",
    "data_processed/murrumbidgee_daily_flow_record_status.csv",
    "data_processed/murrumbidgee_daily_flow_patched.csv",
    "data_processed/murrumbidgee_daily_flow_with_drought_context.csv",
    "Output/diagnostics/gauge_remaining_gaps_after_patch.csv",
    "Output/diagnostics/gauge_missing_data_patch_candidates.csv",
    "Output/diagnostics/gauge_patch_summary.csv",
    "Output/diagnostics/gauge_record_quality_summary.csv"
  )

  zip_paths <- list.files(
    file.path(root_dir, "data_raw/gauge_downloads"),
    pattern = "\\.zip$",
    full.names = TRUE
  )

  explicit <- tibble::tibble(path = file.path(root_dir, candidate_paths))
  zip_tbl <- tibble::tibble(path = zip_paths)

  dplyr::bind_rows(explicit, zip_tbl) %>%
    dplyr::distinct(.data$path) %>%
    dplyr::mutate(
      relative_path = stringr::str_replace(.data$path, paste0("^", stringr::fixed(root_dir), "[/\\\\]?"), ""),
      exists = file.exists(.data$path),
      file_size_bytes = dplyr::if_else(.data$exists, as.numeric(file.info(.data$path)$size), NA_real_),
      modified_time = dplyr::if_else(.data$exists, as.character(file.info(.data$path)$mtime), NA_character_),
      holding_type = dplyr::case_when(
        stringr::str_detect(.data$relative_path, "\\.zip$") ~ "manual_waternsw_zip",
        stringr::str_detect(.data$relative_path, "data_processed") ~ "processed_data",
        stringr::str_detect(.data$relative_path, "Output/diagnostics") ~ "diagnostic",
        stringr::str_detect(.data$relative_path, "Input/review") ~ "review_workbook",
        TRUE ~ "instruction_or_other"
      )
    )
}

parse_manual_waternsw_zip <- function(zip_path) {
  listing <- utils::unzip(zip_path, list = TRUE)
  csv_entries <- listing %>%
    dplyr::filter(stringr::str_detect(.data$Name, "\\.csv$"))
  if (nrow(csv_entries) == 0) {
    return(tibble::tibble())
  }

  temp_dir <- file.path(tempdir(), paste0("waternsw_manual_", safe_file_label(basename(zip_path))))
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)

  purrr::map_dfr(csv_entries$Name, function(entry_name) {
    extracted <- utils::unzip(zip_path, files = entry_name, exdir = temp_dir, overwrite = TRUE)
    header_rows <- readLines(extracted, n = 4, warn = FALSE)
    station_id <- stringr::str_match(header_rows[1], "\"([0-9]+)\"")[, 2]
    variable_code <- "141.00"

    readr::read_csv(
      extracted,
      skip = 4,
      col_names = c("datetime_text", "level_mean", "level_quality", "discharge_mean", "discharge_quality", "comments"),
      col_types = readr::cols(.default = readr::col_character()),
      na = c("", "NA"),
      show_col_types = FALSE,
      trim_ws = TRUE
    ) %>%
      dplyr::mutate(
        zip_file = zip_path,
        zip_entry = entry_name,
        station_id = as.character(station_id),
        variable_code = variable_code,
        datetime = lubridate::parse_date_time(.data$datetime_text, orders = c("HMS dmy"), tz = "Australia/Sydney"),
        date = as.Date(.data$datetime),
        flow_mld = suppressWarnings(as.numeric(.data$discharge_mean)),
        quality_code = stringr::str_trim(as.character(.data$discharge_quality)),
        quality_label = dplyr::case_when(
          .data$quality_code == "201" ~ "Data unavailable",
          .data$quality_code == "255" ~ "No data exists / Data unavailable",
          .data$quality_code == "38" ~ "Pre 1 Nov 1996 good record",
          .data$quality_code == "40" ~ "Pre 21 Aug 2004 fair measured data",
          .data$quality_code == "41" ~ "Pre 21 Aug 2004 fair measured discharge",
          .data$quality_code == "62" ~ "Pre 21 Aug 2004 high segment rating",
          TRUE ~ NA_character_
        ),
        is_unavailable_quality = .data$quality_code %in% c("201", "255"),
        is_valid_manual_flow = !is.na(.data$flow_mld) & !.data$is_unavailable_quality,
        source_system = "waternsw_manual_public_download",
        source_url_or_file = zip_path
      ) %>%
      dplyr::filter(!is.na(.data$date)) %>%
      dplyr::select(
        .data$zip_file,
        .data$zip_entry,
        .data$station_id,
        .data$variable_code,
        .data$date,
        .data$flow_mld,
        .data$quality_code,
        .data$quality_label,
        .data$is_unavailable_quality,
        .data$is_valid_manual_flow,
        .data$source_system,
        .data$source_url_or_file
      )
  })
}

read_manual_waternsw_downloads <- function(root_dir) {
  zip_paths <- list.files(
    file.path(root_dir, "data_raw/gauge_downloads"),
    pattern = "\\.zip$",
    full.names = TRUE
  )
  if (length(zip_paths) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(zip_paths, parse_manual_waternsw_zip)
}

make_retry_chunks <- function(gaps) {
  purrr::pmap_dfr(gaps, function(issue_id, issue_type, station_id, station_name, gauge_role, distance_km_from_gayini, run_start, run_end, run_days, current_record_status, missing_vs_dry_interpretation, drought_context_classes, workbook_source, ...) {
    starts <- seq(as.Date(run_start), as.Date(run_end), by = "1 year")
    tibble::tibble(
      issue_id = issue_id,
      station_id = station_id,
      station_name = station_name,
      run_start = as.Date(run_start),
      run_end = as.Date(run_end),
      chunk_start = starts,
      chunk_end = pmin(lubridate::add_with_rollback(starts, lubridate::years(1)) - lubridate::days(1), as.Date(run_end))
    )
  })
}

build_waternsw_retry_url <- function(station_id, start_date, end_date, varfrom = "141.00", varto = "141.00") {
  params <- list(
    site_list = as.character(station_id),
    datasource = "CP",
    data_type = "mean",
    varfrom = as.character(varfrom),
    varto = as.character(varto),
    interval = "day",
    multiplier = 1,
    start_time = format_waternsw_datetime(start_date),
    end_time = format_waternsw_datetime(end_date)
  )
  waternsw_build_url("get_ts_traces", 2, params)
}

request_waternsw_retry_chunk <- function(chunk_row, raw_dir, request_mode = "exact_14100") {
  varfrom <- ifelse(request_mode == "broad_10000_14100", "100.00", "141.00")
  varto <- "141.00"
  url <- build_waternsw_retry_url(chunk_row$station_id, chunk_row$chunk_start, chunk_row$chunk_end, varfrom, varto)
  raw_file <- file.path(
    raw_dir,
    paste0(
      safe_file_label(chunk_row$issue_id),
      "_",
      format(chunk_row$chunk_start, "%Y%m%d"),
      "_",
      format(chunk_row$chunk_end, "%Y%m%d"),
      "_",
      request_mode,
      ".json"
    )
  )

  response <- tryCatch(
    httr::GET(url, httr::user_agent("MurrumbidgeeGaugeWorkflow/0.1 waternsw-14100-gap-retry"), httr::timeout(90)),
    error = function(e) e
  )

  if (!inherits(response, "response")) {
    return(list(
      index = tibble::tibble(
        issue_id = chunk_row$issue_id,
        station_id = chunk_row$station_id,
        chunk_start = chunk_row$chunk_start,
        chunk_end = chunk_row$chunk_end,
        request_mode = request_mode,
        http_status = NA_integer_,
        api_error_num = NA_character_,
        api_error_msg = conditionMessage(response),
        raw_response_file = raw_file,
        source_url = url,
        parsed_rows = 0L,
        valid_flow_days = 0L
      ),
      parsed = tibble::tibble()
    ))
  }

  text <- httr::content(response, "text", encoding = "UTF-8")
  writeLines(text, raw_file, useBytes = TRUE)

  payload <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) e)
  if (inherits(payload, "error")) {
    return(list(
      index = tibble::tibble(
        issue_id = chunk_row$issue_id,
        station_id = chunk_row$station_id,
        chunk_start = chunk_row$chunk_start,
        chunk_end = chunk_row$chunk_end,
        request_mode = request_mode,
        http_status = httr::status_code(response),
        api_error_num = NA_character_,
        api_error_msg = conditionMessage(payload),
        raw_response_file = raw_file,
        source_url = url,
        parsed_rows = 0L,
        valid_flow_days = 0L
      ),
      parsed = tibble::tibble()
    ))
  }

  raw_rows <- trace_to_tibble(
    payload,
    station_id = chunk_row$station_id,
    download_timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    source_url = url
  )

  if (nrow(raw_rows) == 0) {
    return(list(
      index = tibble::tibble(
        issue_id = chunk_row$issue_id,
        station_id = chunk_row$station_id,
        chunk_start = chunk_row$chunk_start,
        chunk_end = chunk_row$chunk_end,
        request_mode = request_mode,
        http_status = httr::status_code(response),
        api_error_num = as.character(payload$error_num %||% NA_character_),
        api_error_msg = as.character(payload$error_msg %||% "No trace rows returned"),
        raw_response_file = raw_file,
        source_url = url,
        parsed_rows = 0L,
        valid_flow_days = 0L
      ),
      parsed = tibble::tibble()
    ))
  }

  if (!"variable_code" %in% names(raw_rows)) {
    raw_rows$variable_code <- NA_character_
  }
  if (!"unit_raw" %in% names(raw_rows)) {
    raw_rows$unit_raw <- NA_character_
  }

  parsed <- raw_rows %>%
    dplyr::mutate(
      variable_code = dplyr::coalesce(as.character(.data$variable_code), "141.00"),
      unit_raw = dplyr::coalesce(as.character(.data$unit_raw), "Megalitres/Day")
    ) %>%
    dplyr::filter(
      stringr::str_detect(dplyr::coalesce(.data$variable_code, ""), "^141") |
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$unit_raw, "")), "megalitres|ml/")
    ) %>%
    dplyr::mutate(
      issue_id = chunk_row$issue_id,
      request_mode = request_mode,
      date = as.Date(.data$date),
      value_raw = suppressWarnings(as.numeric(.data$value_raw)),
      unit_raw = dplyr::coalesce(.data$unit_raw, "Megalitres/Day"),
      flow_mld = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(.data$unit_raw), "megalitres/day|ml/day|ml/d|megalitres per day") ~ .data$value_raw,
        stringr::str_detect(stringr::str_to_lower(.data$unit_raw), "m3/s|cubic metres per second|cumecs") ~ .data$value_raw * 86.4,
        TRUE ~ NA_real_
      ),
      quality_code = stringr::str_trim(as.character(.data$quality_code)),
      is_unavailable_quality = .data$quality_code %in% c("201", "255") |
        stringr::str_detect(stringr::str_to_lower(dplyr::coalesce(.data$quality_label, "")), "data unavailable|no data"),
      is_valid_14100_flow = !is.na(.data$flow_mld) & !.data$is_unavailable_quality,
      source_url = url,
      raw_response_file = raw_file
    ) %>%
    dplyr::filter(.data$date >= as.Date(chunk_row$chunk_start), .data$date <= as.Date(chunk_row$chunk_end)) %>%
    dplyr::select(
      .data$issue_id,
      .data$station_id,
      .data$station_name,
      .data$date,
      .data$request_mode,
      .data$variable_code,
      .data$value_raw,
      .data$unit_raw,
      .data$flow_mld,
      .data$quality_code,
      .data$quality_label,
      .data$is_unavailable_quality,
      .data$is_valid_14100_flow,
      .data$source_url,
      .data$raw_response_file
    )

  list(
    index = tibble::tibble(
      issue_id = chunk_row$issue_id,
      station_id = chunk_row$station_id,
      chunk_start = chunk_row$chunk_start,
      chunk_end = chunk_row$chunk_end,
      request_mode = request_mode,
      http_status = httr::status_code(response),
      api_error_num = as.character(payload$error_num %||% NA_character_),
      api_error_msg = as.character(payload$error_msg %||% NA_character_),
      raw_response_file = raw_file,
      source_url = url,
      parsed_rows = nrow(parsed),
      valid_flow_days = sum(parsed$is_valid_14100_flow, na.rm = TRUE)
    ),
    parsed = parsed
  )
}

run_waternsw_14100_retry <- function(gaps, raw_dir) {
  chunks <- make_retry_chunks(gaps)
  exact_results <- vector("list", nrow(chunks))
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

  for (i in seq_len(nrow(chunks))) {
    exact_results[[i]] <- request_waternsw_retry_chunk(chunks[i, ], raw_dir, request_mode = "exact_14100")
    Sys.sleep(0.2)
  }

  exact_index <- purrr::map_dfr(exact_results, "index")
  exact_parsed <- purrr::map_dfr(exact_results, "parsed")

  broad_chunks <- exact_index %>%
    dplyr::group_by(.data$issue_id, .data$station_id, .data$chunk_start, .data$chunk_end) %>%
    dplyr::summarise(valid_flow_days = sum(.data$valid_flow_days, na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(.data$valid_flow_days == 0) %>%
    dplyr::left_join(chunks, by = c("issue_id", "station_id", "chunk_start", "chunk_end"))

  broad_results <- vector("list", nrow(broad_chunks))
  if (nrow(broad_chunks) > 0) {
    for (i in seq_len(nrow(broad_chunks))) {
      broad_results[[i]] <- request_waternsw_retry_chunk(broad_chunks[i, ], raw_dir, request_mode = "broad_10000_14100")
      Sys.sleep(0.2)
    }
  }

  list(
    raw_index = dplyr::bind_rows(exact_index, purrr::map_dfr(broad_results, "index")),
    parsed = dplyr::bind_rows(exact_parsed, purrr::map_dfr(broad_results, "parsed"))
  )
}

make_14100_valid_days <- function(parsed_rows) {
  parsed_rows %>%
    dplyr::filter(.data$is_valid_14100_flow) %>%
    dplyr::arrange(.data$station_id, .data$date, dplyr::desc(.data$request_mode == "exact_14100")) %>%
    dplyr::distinct(.data$station_id, .data$date, .keep_all = TRUE)
}

make_candidate_patch_table <- function(valid_days, current_daily, gaps) {
  current_daily %>%
    dplyr::select(
      .data$station_id,
      .data$station_name,
      .data$date,
      original_flow_mld = .data$flow_mld,
      original_record_status = .data$record_status,
      original_quality_code = .data$quality_code,
      original_quality_label = .data$quality_label,
      original_source_system = .data$source_system,
      original_source_url_or_package = .data$source_url_or_package
    ) %>%
    dplyr::inner_join(
      valid_days %>%
        dplyr::select(
          .data$issue_id,
          .data$station_id,
          .data$date,
          alternate_14100_flow_mld = .data$flow_mld,
          alternate_14100_quality_code = .data$quality_code,
          alternate_14100_quality_label = .data$quality_label,
          alternate_14100_request_mode = .data$request_mode,
          alternate_14100_source_url = .data$source_url,
          alternate_14100_raw_response_file = .data$raw_response_file
        ),
      by = c("station_id", "date")
    ) %>%
    dplyr::left_join(gaps %>% dplyr::select(.data$issue_id, .data$run_start, .data$run_end), by = "issue_id") %>%
    dplyr::filter(
      .data$date >= .data$run_start,
      .data$date <= .data$run_end,
      is.na(.data$original_flow_mld),
      .data$original_record_status %in% c("missing_within_active_record", "missing_likely_api_or_quality_gap")
    ) %>%
    dplyr::mutate(
      candidate_patch_status = "candidate_fill_from_waternsw_14100",
      candidate_patch_method = "targeted_missing_gap_retry_only",
      candidate_patch_note = "Original 141.01 record is missing; alternate WaterNSW 141.00 returned non-missing daily discharge with usable quality. Review before formal patch/rebuild."
    ) %>%
    dplyr::arrange(.data$station_id, .data$date)
}

make_14100_vs_14101_comparison <- function(valid_days, current_daily) {
  valid_days %>%
    dplyr::select(
      .data$issue_id,
      .data$station_id,
      .data$date,
      alternate_14100_flow_mld = .data$flow_mld,
      alternate_14100_quality_code = .data$quality_code,
      .data$request_mode,
      .data$source_url
    ) %>%
    dplyr::left_join(
      current_daily %>%
        dplyr::select(
          .data$station_id,
          .data$date,
          existing_14101_flow_mld = .data$flow_mld,
          existing_record_status = .data$record_status,
          existing_quality_code = .data$quality_code
        ),
      by = c("station_id", "date")
    ) %>%
    dplyr::mutate(
      comparison_status = dplyr::case_when(
        is.na(.data$existing_14101_flow_mld) ~ "candidate_only_14100_existing_14101_missing",
        abs(.data$alternate_14100_flow_mld - .data$existing_14101_flow_mld) <= 0.01 ~ "matches_existing_14101",
        TRUE ~ "both_present_value_difference"
      ),
      value_difference_mld = .data$alternate_14100_flow_mld - .data$existing_14101_flow_mld
    )
}

make_manual_validation <- function(manual_rows, valid_days) {
  validation_windows <- tibble::tribble(
    ~station_id, ~validation_window, ~window_start, ~window_end,
    "41000281", "manual_1995_06_to_1995_09", as.Date("1995-06-01"), as.Date("1995-09-30"),
    "41000281", "manual_1997_04", as.Date("1997-04-01"), as.Date("1997-04-30"),
    "41000281", "manual_1999_10", as.Date("1999-10-01"), as.Date("1999-10-31")
  )

  validation_windows %>%
    dplyr::rowwise() %>%
    dplyr::do({
      row <- .
      manual_window <- manual_rows %>%
        dplyr::filter(
          .data$station_id == row$station_id,
          .data$date >= row$window_start,
          .data$date <= row$window_end,
          .data$is_valid_manual_flow
        ) %>%
        dplyr::distinct(.data$station_id, .data$date, .keep_all = TRUE)

      api_window <- valid_days %>%
        dplyr::filter(
          .data$station_id == row$station_id,
          .data$date >= row$window_start,
          .data$date <= row$window_end
        ) %>%
        dplyr::distinct(.data$station_id, .data$date, .keep_all = TRUE)

      joined <- manual_window %>%
        dplyr::select(.data$station_id, .data$date, manual_flow_mld = .data$flow_mld) %>%
        dplyr::left_join(
          api_window %>% dplyr::select(.data$station_id, .data$date, api_14100_flow_mld = .data$flow_mld),
          by = c("station_id", "date")
        ) %>%
        dplyr::mutate(abs_difference_mld = abs(.data$manual_flow_mld - .data$api_14100_flow_mld))

      tibble::tibble(
        station_id = row$station_id,
        validation_window = row$validation_window,
        window_start = row$window_start,
        window_end = row$window_end,
        manual_valid_days = nrow(manual_window),
        api_valid_days_in_window = nrow(api_window),
        manual_dates_recovered_by_api = sum(!is.na(joined$api_14100_flow_mld)),
        max_abs_difference_mld = ifelse(all(is.na(joined$abs_difference_mld)), NA_real_, max(joined$abs_difference_mld, na.rm = TRUE)),
        validation_status = dplyr::case_when(
          nrow(manual_window) == 0 ~ "manual_window_not_present_in_supplied_zips",
          sum(!is.na(joined$api_14100_flow_mld)) == nrow(manual_window) &
            (all(is.na(joined$abs_difference_mld)) || max(joined$abs_difference_mld, na.rm = TRUE) <= 0.01) ~ "api_matches_manual_values",
          sum(!is.na(joined$api_14100_flow_mld)) > 0 ~ "api_partly_recovers_manual_dates",
          TRUE ~ "api_did_not_recover_manual_valid_dates"
        )
      )
    }) %>%
    dplyr::ungroup()
}

summarise_retry_attempts <- function(gaps, raw_index, valid_days, candidate_patch_table) {
  raw_index %>%
    dplyr::group_by(.data$issue_id, .data$station_id, .data$request_mode) %>%
    dplyr::summarise(
      chunks_attempted = dplyr::n(),
      chunks_http_ok = sum(.data$http_status >= 200 & .data$http_status < 300, na.rm = TRUE),
      parsed_rows = sum(.data$parsed_rows, na.rm = TRUE),
      valid_flow_days = sum(.data$valid_flow_days, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    tidyr::pivot_wider(
      names_from = .data$request_mode,
      values_from = c(.data$chunks_attempted, .data$chunks_http_ok, .data$parsed_rows, .data$valid_flow_days),
      values_fill = 0
    ) %>%
    dplyr::left_join(gaps, by = c("issue_id", "station_id")) %>%
    dplyr::left_join(
      candidate_patch_table %>%
        dplyr::count(.data$issue_id, name = "candidate_patch_days"),
      by = "issue_id"
    ) %>%
    dplyr::mutate(
      candidate_patch_days = dplyr::coalesce(.data$candidate_patch_days, 0L),
      attempt_outcome = dplyr::case_when(
        .data$candidate_patch_days > 0 ~ "candidate_patch_days_found",
        dplyr::coalesce(.data$valid_flow_days_exact_14100, 0L) + dplyr::coalesce(.data$valid_flow_days_broad_10000_14100, 0L) > 0 ~ "14100_valid_days_found_but_not_original_missing_dates",
        TRUE ~ "no_usable_14100_days_found"
      )
    ) %>%
    dplyr::arrange(.data$station_id, .data$run_start)
}

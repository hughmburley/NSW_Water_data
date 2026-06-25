## gauge_download_functions.R
## WaterNSW discharge-download helpers for the Murrumbidgee gauge workflow.

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

waternsw_build_url <- function(function_name, version, params) {
  request_body <- list(function_name, version, params)
  names(request_body) <- c("function", "version", "params")
  query <- jsonlite::toJSON(request_body, auto_unbox = TRUE, null = "null")

  paste0(
    "https://realtimedata.waternsw.com.au/cgi/webservice.pl?",
    utils::URLencode(query, reserved = TRUE),
    "&ver=2"
  )
}

waternsw_request <- function(function_name,
                             version,
                             params,
                             max_attempts = 6,
                             user_agent = "MurrumbidgeeGaugeWorkflow/0.1") {
  url <- waternsw_build_url(function_name, version, params)
  last_error <- NULL

  for (attempt in seq_len(max_attempts)) {
    response <- tryCatch(
      httr::GET(url, httr::user_agent(user_agent), httr::timeout(120)),
      error = function(e) {
        last_error <<- e
        NULL
      }
    )

    if (!is.null(response)) {
      payload <- jsonlite::fromJSON(
        httr::content(response, "text", encoding = "UTF-8"),
        simplifyVector = FALSE
      )

      if (httr::status_code(response) < 500 &&
          (is.null(payload$error_num) || payload$error_num == 0 || payload$error_num %in% c(125, 126))) {
        attr(payload, "source_url") <- url
        return(payload)
      }

      if (!is.null(payload$error_num) && payload$error_num == 218) {
        Sys.sleep(10 * attempt)
        next
      }

      last_error <- simpleError(paste0(
        "WaterNSW API error ",
        payload$error_num %||% httr::status_code(response),
        ": ",
        payload$error_msg %||% "unknown"
      ))
    }

    Sys.sleep(4 * attempt)
  }

  stop("WaterNSW request failed after retries: ", conditionMessage(last_error))
}

format_waternsw_datetime <- function(date) {
  paste0(format(as.Date(date), "%Y%m%d"), "000000")
}

parse_waternsw_date <- function(x) {
  x_chr <- ifelse(
    is.numeric(x),
    format(x, scientific = FALSE, trim = TRUE),
    as.character(x)
  )
  as.Date(substr(x_chr, 1, 8), format = "%Y%m%d")
}

make_annual_chunks <- function(start_date, end_date) {
  starts <- seq(as.Date(start_date), as.Date(end_date), by = "1 year")
  tibble::tibble(
    chunk_start = starts,
    chunk_end = pmin(lubridate::add_with_rollback(starts, lubridate::years(1)) - lubridate::days(1), as.Date(end_date))
  )
}

trace_to_tibble <- function(trace_payload, station_id, download_timestamp, source_url) {
  if (!is.null(trace_payload$error_num) && trace_payload$error_num %in% c(125, 126)) {
    return(tibble::tibble())
  }

  traces <- trace_payload$return$traces %||% list()
  if (length(traces) == 0) {
    return(tibble::tibble())
  }

  dplyr::bind_rows(lapply(traces, function(trace_obj) {
    trace_values <- trace_obj$trace %||% list()
    if (length(trace_values) == 0) {
      return(tibble::tibble())
    }

    quality_lookup <- trace_obj$quality_codes %||% list()
    dplyr::bind_rows(lapply(trace_values, function(value_row) {
      q <- as.character(value_row$q %||% NA_character_)
      tibble::tibble(
        station_id = as.character(trace_obj$site %||% station_id),
        station_name = stringr::str_to_title(trace_obj$site_details$name %||% NA_character_),
        date = parse_waternsw_date(value_row$t),
        value_raw = suppressWarnings(as.numeric(value_row$v %||% NA_real_)),
        quality_code = q,
        quality_label = as.character(quality_lookup[[q]] %||% NA_character_),
        variable_code = as.character(trace_obj$varfrom_details$variable %||% NA_character_),
        unit_raw = as.character(trace_obj$varfrom_details$units %||% NA_character_),
        source_system = "waternsw_realtime_api",
        download_timestamp = download_timestamp,
        source_url_or_package = source_url
      )
    }))
  }))
}

download_waternsw_daily_flow <- function(station_id,
                                         station_name,
                                         start_date = as.Date("1988-07-01"),
                                         end_date = Sys.Date(),
                                         variable_code = "141.01",
                                         force_download = FALSE,
                                         raw_dir = "data_raw/gauge_downloads/waternsw_realtime_api") {
  dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
  raw_path <- file.path(raw_dir, paste0(station_id, "_waternsw_realtime_api_raw.csv"))

  if (file.exists(raw_path) && !force_download) {
    return(readr::read_csv(raw_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_guess(), station_id = readr::col_character())) |>
      dplyr::mutate(
        date = as.Date(date),
        station_id = as.character(station_id),
        station_name = as.character(station_name),
        quality_code = as.character(quality_code),
        quality_label = as.character(quality_label),
        variable_code = as.character(variable_code),
        unit_raw = as.character(unit_raw),
        source_system = as.character(source_system),
        download_timestamp = as.character(download_timestamp),
        source_url_or_package = as.character(source_url_or_package)
      ))
  }

  download_timestamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  chunks <- make_annual_chunks(start_date, end_date)

  message("Downloading ", station_id, " ", station_name, " in ", nrow(chunks), " annual chunks.")
  raw_rows <- dplyr::bind_rows(purrr::pmap(chunks, function(chunk_start, chunk_end) {
    params <- list(
      site_list = as.character(station_id),
      datasource = "CP",
      data_type = "mean",
      varfrom = as.character(variable_code),
      varto = as.character(variable_code),
      interval = "day",
      multiplier = 1,
      start_time = format_waternsw_datetime(chunk_start),
      end_time = format_waternsw_datetime(chunk_end)
    )

    Sys.sleep(1.5)
    payload <- waternsw_request("get_ts_traces", 2, params)
    trace_to_tibble(payload, station_id, download_timestamp, attr(payload, "source_url"))
  }))

  raw_rows <- raw_rows |>
    dplyr::mutate(
      station_id = as.character(station_id),
      station_name = dplyr::coalesce(.data$station_name, .env$station_name)
    ) |>
    dplyr::arrange(date) |>
    dplyr::distinct(station_id, date, .keep_all = TRUE)

  readr::write_csv(raw_rows, raw_path)
  raw_rows
}

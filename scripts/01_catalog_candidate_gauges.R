## 01_catalog_candidate_gauges.R
## Tasks 01-02: source audit plus Murrumbidgee-only station catalogue/shortlist.

root_dir <- Sys.getenv("MURRUMBIDGEE_GAUGE_ROOT", unset = getwd())

required_packages <- c("dplyr", "ggplot2", "ggrepel", "httr", "jsonlite", "readr", "sf", "stringr", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("Install missing packages before continuing: ", paste(missing_packages, collapse = ", "))
}

dir.create(file.path(root_dir, "docs/source_audit"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_intermediate/gauge_catalogue"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "data_processed"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/diagnostics"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/figures"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(root_dir, "Output/logs"), recursive = TRUE, showWarnings = FALSE)

waternsw_request <- function(function_name, version, params) {
  request_body <- list(function_name, version, params)
  names(request_body) <- c("function", "version", "params")
  query <- jsonlite::toJSON(
    request_body,
    auto_unbox = TRUE
  )
  url <- paste0(
    "https://realtimedata.waternsw.com.au/cgi/webservice.pl?",
    utils::URLencode(query, reserved = TRUE),
    "&ver=2"
  )
  response <- NULL
  last_error <- NULL
  for (attempt in seq_len(4)) {
    response <- tryCatch(
      httr::GET(url, httr::user_agent("MurrumbidgeeGaugeWorkflow/0.1"), httr::timeout(60)),
      error = function(e) {
        last_error <<- e
        NULL
      }
    )
    if (!is.null(response) && httr::status_code(response) < 500) {
      break
    }
    Sys.sleep(2 * attempt)
  }
  if (is.null(response)) {
    stop("WaterNSW request failed after retries: ", conditionMessage(last_error))
  }
  httr::stop_for_status(response)
  payload <- jsonlite::fromJSON(httr::content(response, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  if (!is.null(payload$error_num) && payload$error_num != 0) {
    stop("WaterNSW API error ", payload$error_num, ": ", payload$error_msg %||% "unknown")
  }
  payload$return
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

parse_waternsw_datetime <- function(x) {
  x <- as.character(x)
  x[x %in% c("", "18010101000000", "18991230000000", "21000101000000")] <- NA_character_
  as.Date(substr(x, 1, 8), format = "%Y%m%d")
}

source_capability_matrix <- tibble::tribble(
  ~source_name, ~url, ~source_type, ~supports_station_catalogue, ~supports_daily_flow, ~supports_hourly_flow, ~units_returned, ~quality_codes_available, ~requires_api_key_or_registration, ~rate_limit_or_access_note, ~recommended_role, ~notes,
  "WaterNSW real-time data API", "https://realtimedata.waternsw.com.au/cgi/webservice.pl", "api", TRUE, TRUE, TRUE, "Megalitres/Day for discharge variable 141.*", TRUE, FALSE, "Public endpoint requires a non-empty User-Agent; be polite with request volume.", "primary", "Best first route for NSW Murrumbidgee operational hydrometric data and station metadata.",
  "WaterNSW Water Data / WaterInsights", "https://www.waternsw.com.au/water-services/water-data", "official_portal", TRUE, TRUE, TRUE, "Mixed by product; river gauges include flows and historical data", TRUE, FALSE, "Interactive portal; API developer portal may require registration for full documentation/rate limits.", "documentation_only", "Primary public explanation of WaterNSW data systems and API registration path.",
  "API.NSW WaterInsights product", "https://api.nsw.gov.au/Product/Index/26", "documentation", TRUE, TRUE, TRUE, "Hydrometric surface-water data; endpoint-specific", TRUE, TRUE, "Rate limits vary by authorised user agreement.", "documentation_only", "Confirms the official WaterInsights API product and access constraints.",
  "BoM Water Data Online", "https://www.bom.gov.au/waterdata/", "official_portal", TRUE, TRUE, TRUE, "Water Course Discharge in m3/s via WDO/WISKI; station metadata available", TRUE, FALSE, "Public service, but broad station catalogue queries can be slow.", "fallback", "National source useful as a quality-checked fallback and cross-check.",
  "BoM MDB Murrumbidgee page", "https://mdbwip.bom.gov.au/murrumbidgee", "official_portal", TRUE, FALSE, FALSE, "Not a downloader", FALSE, FALSE, "Static public page.", "cross_check", "Useful for confirming high-priority published Murrumbidgee gauges.",
  "NSW Pinneena maps", "https://data.nsw.gov.au/data/dataset/river-basin-maps-and-water-monitoring-gauging-station-details-pinneena-maps", "official_portal", TRUE, FALSE, FALSE, "Map/reference metadata only", FALSE, FALSE, "Reference-only dataset; underlying maps were produced in 2011 and are not current.", "documentation_only", "Useful for historical gauging-station context, not the authoritative current catalogue.",
  "MDBA Gauge Getter", "https://github.com/MDBAuth/MDBA_Gauge_Getter", "python_package", FALSE, TRUE, TRUE, "Defaults to daily mean flow in ML/day for NSW", TRUE, FALSE, "Package wraps state portals; still depends on source endpoint availability.", "primary", "Good prototype route for Task 03 downloads after this catalogue is reviewed.",
  "bomWater", "https://github.com/buzacott/bomWater", "r_package", TRUE, TRUE, TRUE, "Water Course Discharge in m3/s", TRUE, FALSE, "Uses BoM WISKI API; broad queries can be slow.", "fallback", "Good R fallback/cross-check; units must be converted to ML/day later.",
  "WaterNSW-data-API-documentation", "https://github.com/andrewcowley/WaterNSW-data-API-documentation", "third_party", TRUE, TRUE, TRUE, "Documents variable 141.00 as discharge in ML/day", TRUE, FALSE, "Unofficial documentation of the public endpoint.", "documentation_only", "Helpful for request shape, required User-Agent, variable codes and quality codes.",
  "hydrogauge", "https://github.com/galenholt/hydrogauge", "r_package", TRUE, TRUE, TRUE, "Source-dependent", TRUE, FALSE, "Wrapper under active development.", "cross_check", "Supports NSW realtimedata and BoM endpoints; useful as an independent implementation check.",
  "pybomwater", "https://github.com/csiro-hydroinformatics/pybomwater", "python_package", TRUE, TRUE, TRUE, "BoM WDO units, typically m3/s for discharge", TRUE, FALSE, "Wrapper around BoM Water Data Service.", "cross_check", "Possible Python BoM fallback if R package route is inconvenient."
)

reusable_code_audit <- tibble::tribble(
  ~package_or_repo, ~language, ~url, ~source_wrapped, ~station_catalogue_support, ~daily_flow_support, ~hourly_flow_support, ~unit_handling_note, ~recommended_use,
  "MDBA_Gauge_Getter", "Python", "https://github.com/MDBAuth/MDBA_Gauge_Getter", "WaterNSW realtimedata for NSW; BoM for some states", "No obvious station-search abstraction", "Yes", "Yes", "Default NSW flow is daily mean ML/day.", "Use first for Task 03 prototype downloads after the shortlist is approved.",
  "bomWater", "R", "https://github.com/buzacott/bomWater", "BoM Water Data Online WISKI API", "Yes, get_station_list()", "Yes, get_daily()", "Yes, get_hourly()", "Water Course Discharge returns m3/s with quality codes.", "Use as fallback/cross-check; convert m3/s to ML/day later.",
  "WaterNSW-data-API-documentation", "Documentation", "https://github.com/andrewcowley/WaterNSW-data-API-documentation", "WaterNSW realtimedata API", "Documents get_site_list and get_site_geojson", "Documents API request structure", "Documents latest values; historical endpoints need follow-up", "Documents discharge variable 141.* in ML/day and quality codes.", "Keep as local implementation reference, but prefer official WaterNSW/API.NSW for authority.",
  "hydrogauge", "R", "https://github.com/galenholt/hydrogauge", "WaterNSW realtimedata, BoM WISKI and other portals", "Yes", "Yes", "Yes", "Source-dependent; designed to expose underlying API metadata.", "Useful independent wrapper/cross-check if direct API code becomes brittle.",
  "pybomwater", "Python", "https://github.com/csiro-hydroinformatics/pybomwater", "BoM Water Data Service", "Yes", "Yes", "Likely yes where BoM exposes it", "BoM WDO unit conventions; verify discharge units before mixing.", "Potential Python fallback for BoM-only comparisons."
)

readr::write_csv(source_capability_matrix, file.path(root_dir, "docs/source_audit/source_capability_matrix.csv"))
readr::write_csv(reusable_code_audit, file.path(root_dir, "docs/source_audit/reusable_code_audit.csv"))

audit_md <- c(
  "# Murrumbidgee gauge source audit",
  "",
  "Date: 2026-06-22",
  "",
  "## Scope",
  "",
  "This audit is limited to Murrumbidgee River flow/discharge gauges relevant to Gayini / Lowbidgee hydrology. It deliberately excludes water quality, groundwater, rainfall, allocations, trade, and storage data except where those sources help identify or interpret flow-gauge metadata.",
  "",
  "## Recommended data route",
  "",
  "Use the WaterNSW real-time hydrometric API as the primary source for NSW Murrumbidgee discharge data. The public API exposes station metadata, coordinates, site variables and discharge variables in Megalitres/Day. For later downloads, the MDBA Gauge Getter package is a strong first implementation route because it already wraps WaterNSW for NSW and defaults to daily mean flow in ML/day.",
  "",
  "Use BoM Water Data Online as the fallback and cross-check source. BoM is valuable because it exposes a national station catalogue and quality-checked Water Course Discharge series through the WISKI service, but discharge is returned in m3/s and must be converted before being mixed with WaterNSW ML/day data.",
  "",
  "## Key source notes",
  "",
  "- WaterNSW describes WaterInsights as covering river gauges, river flows, historical data, storage levels and operations updates, and notes that an API developer portal exists for incremental hydrometric downloads.",
  "- API.NSW lists the WaterInsights product as hydrometric information for NSW surface and groundwater from WaterNSW monitoring programs, with endpoint limits for authorised users.",
  "- WaterNSW real-time API calls used in this task were metadata-only: station descriptors and variable lists. No bulk flow time series were downloaded.",
  "- BoM Water Data Online was used to verify that high-priority Murrumbidgee station IDs have Water Course Discharge catalogue records.",
  "- Pinneena maps are useful historical context, but the NSW open-data page warns that the maps were completed in March 2011 and are not current.",
  "",
  "## Decision",
  "",
  "Proceed to Task 03 with a narrow WaterNSW-first download prototype for the approved candidate shortlist only. Keep BoM/bomWater as an independent fallback and unit cross-check, and record raw units before any conversion.",
  "",
  "## Files",
  "",
  "- `source_capability_matrix.csv`",
  "- `reusable_code_audit.csv`"
)
writeLines(audit_md, file.path(root_dir, "docs/source_audit/murrumbidgee_gauge_source_audit.md"))

candidate_specs <- tibble::tribble(
  ~station_id, ~river_or_watercourse, ~source_station_id, ~candidate_group, ~recommended_priority, ~priority_reason, ~notes,
  "410008", "Murrumbidgee River", "BoM MDB page; WaterNSW", "upstream_western_fall_context", "context_only", "Downstream Burrinjuck Dam; useful for regulated-release context but too far upstream for Gayini inundation response.", "Retain as context only unless Adrian asks for broader operational-release tracing.",
  "410195", "Murrumbidgee River", "BoM MDB page; WaterNSW", "upstream_western_fall_context", "context_only", "Upstream Gobarralong Bridge; downstream of the western fall but well upstream of Gayini.", "Hydrologic context gauge, not a detailed-download priority for now.",
  "410068", "Murrumbidgee River", "BoM MDB page; WaterNSW", "upstream_western_fall_context", "context_only", "Glendale; western-fall / regulated-river context upstream of Lowbidgee.", "Context-only unless travel-time analysis needs upper-system releases.",
  "410001", "Murrumbidgee River", "WaterNSW", "upstream_context", "context_only", "Wagga Wagga is a major upstream river-flow context gauge but not local to Gayini.", "Important operational-context gauge mentioned in Task 02.",
  "410005", "Murrumbidgee River", "WaterNSW", "upstream_context", "secondary_candidate", "Narrandera is upstream of Gayini and downstream of major regulation points; useful if one intermediate upstream pulse gauge is needed.", "Secondary because Darlington Point / Carrathool are closer to Lowbidgee.",
  "410021", "Murrumbidgee River", "BoM MDB page; WaterNSW", "upstream_context", "primary_candidate", "Darlington Point is a strong upstream Lowbidgee context gauge with long discharge metadata.", "Likely first upstream detailed-download gauge.",
  "41000281", "Murrumbidgee River", "WaterNSW", "upstream_local", "primary_candidate", "Carrathool Bridge sits upstream of Gayini and closer to the lower Murrumbidgee floodplain than Darlington Point.", "Prefer over older Carrathool station 410078 where available.",
  "410078", "Murrumbidgee River", "WaterNSW", "upstream_local", "reject", "Older Carrathool gauge appears superseded by Carrathool Bridge 41000281 for current flow work.", "Keep recorded as rejected/superseded.",
  "410136", "Murrumbidgee River", "WaterNSW", "local_upstream", "primary_candidate", "Downstream Hay Weir is immediately upstream/east of Gayini and directly relevant to local river inflows.", "High-priority local upstream detailed-download gauge.",
  "410002", "Murrumbidgee River", "WaterNSW", "local_upstream", "reject", "Historic Hay station is superseded for current flow work by downstream Hay Weir 410136.", "Keep recorded as rejected/superseded.",
  "410040", "Murrumbidgee River", "WaterNSW", "local_upstream", "primary_candidate", "Downstream Maude Weir is very close to the eastern Gayini boundary and is a logical immediate upstream/local control point.", "High-priority local detailed-download gauge.",
  "410041", "Murrumbidgee River", "WaterNSW", "local_downstream", "primary_candidate", "Downstream Redbank Weir is within/adjacent to the Lowbidgee/Gayini area and captures downstream/local control.", "High-priority local downstream detailed-download gauge.",
  "410003", "Murrumbidgee River", "WaterNSW", "downstream_context", "reject", "Older Balranald gauge is superseded for current flow work by downstream Balranald Weir 410130.", "Keep recorded as rejected/superseded.",
  "410130", "Murrumbidgee River", "BoM MDB page; WaterNSW", "downstream_context", "primary_candidate", "Downstream Balranald Weir checks whether flow passed through the lower Murrumbidgee downstream of Gayini.", "High-priority downstream check gauge.",
  "410023", "Murrumbidgee River", "WaterNSW", "upstream_context", "secondary_candidate", "Downstream Berembed Weir is an upstream operational context point but less local than Darlington/Carrathool/Hay.", "Secondary/context gauge only.",
  "410036", "Murrumbidgee River", "WaterNSW", "upstream_context", "secondary_candidate", "Downstream Yanco Weir helps interpret upstream diversions before Darlington/Carrathool.", "Secondary/context gauge only.",
  "410082", "Murrumbidgee River", "WaterNSW", "upstream_context", "secondary_candidate", "Downstream Gogeldrie Weir is upstream operational context between Narrandera and Darlington Point.", "Secondary/context gauge only."
)

site_return <- waternsw_request(
  "get_db_info",
  1,
  list(
    table_name = "site",
    return_type = "hash",
    field_list = c("station", "stname", "shortname", "latitude", "longitude", "commence", "cease", "active", "lldatum", "grdatum", "stntype", "region"),
    sitelist_filter = paste(candidate_specs$station_id, collapse = ","),
    return_limit = 1000
  )
)

site_rows <- lapply(site_return$rows, function(x) {
  tibble::as_tibble(as.data.frame(x, stringsAsFactors = FALSE))
}) |>
  dplyr::bind_rows() |>
  dplyr::mutate(
    latitude = as.numeric(latitude),
    longitude = as.numeric(longitude),
    station_id = as.character(station),
    station_name = stringr::str_to_title(stname),
    station_name = stringr::str_replace_all(station_name, "\\bD/S\\b", "Downstream"),
    station_name = stringr::str_replace_all(station_name, "\\bU/S\\b", "Upstream"),
    site_commence_date = parse_waternsw_datetime(commence),
    site_cease_date = parse_waternsw_datetime(cease)
  )

variable_return <- waternsw_request(
  "get_variable_list",
  1,
  list(site_list = paste(candidate_specs$station_id, collapse = ","), datasource = "CP")
)

variable_rows <- lapply(variable_return$sites, function(site) {
  vars <- site$variables
  if (length(vars) == 0) {
    return(tibble::tibble())
  }
  dplyr::bind_rows(lapply(vars, tibble::as_tibble)) |>
    dplyr::mutate(
      station_id = as.character(site$site),
      site_name_from_variable_list = site$site_details$name %||% NA_character_
    )
}) |>
  dplyr::bind_rows()

flow_summary <- variable_rows |>
  dplyr::filter(stringr::str_detect(as.character(variable), "^141\\.")) |>
  dplyr::mutate(
    period_start_date = parse_waternsw_datetime(period_start),
    period_end_date = parse_waternsw_datetime(period_end)
  ) |>
  dplyr::group_by(station_id) |>
  dplyr::summarise(
    has_flow_discharge = TRUE,
    flow_units_raw = paste(sort(unique(units)), collapse = "; "),
    first_flow_date = suppressWarnings(min(period_start_date, na.rm = TRUE)),
    last_flow_date = suppressWarnings(max(period_end_date, na.rm = TRUE)),
    flow_variable_codes = paste(sort(unique(as.character(variable))), collapse = "; "),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    first_flow_date = dplyr::if_else(is.infinite(first_flow_date), as.Date(NA), first_flow_date),
    last_flow_date = dplyr::if_else(is.infinite(last_flow_date), as.Date(NA), last_flow_date)
  )

level_summary <- variable_rows |>
  dplyr::filter(stringr::str_detect(as.character(variable), "^100\\.") | stringr::str_detect(name, stringr::regex("level", ignore_case = TRUE))) |>
  dplyr::distinct(station_id) |>
  dplyr::mutate(has_level = TRUE)

gayini_boundary <- sf::st_read(file.path(root_dir, "data_raw/shapefiles/gayini_boundary.shp"), quiet = TRUE) |>
  sf::st_transform(4326)
gayini_centroid <- sf::st_coordinates(sf::st_centroid(sf::st_union(gayini_boundary)))[1, ]

station_catalogue <- candidate_specs |>
  dplyr::left_join(site_rows, by = "station_id") |>
  dplyr::left_join(flow_summary, by = "station_id") |>
  dplyr::left_join(level_summary, by = "station_id") |>
  dplyr::mutate(
    data_owner = "WaterNSW",
    source_system = "WaterNSW real-time API; BoM WDO cross-check where noted",
    datum_or_coordinate_note = paste0("Lat/long datum: ", lldatum %||% "not supplied", "; grid datum: ", grdatum %||% "not supplied"),
    has_flow_discharge = dplyr::coalesce(has_flow_discharge, FALSE),
    has_level = dplyr::coalesce(has_level, FALSE),
    flow_units_raw = dplyr::if_else(has_flow_discharge & is.na(flow_units_raw), "Megalitres/Day", flow_units_raw),
    n_flow_days_available = NA_integer_,
    n_missing_days_since_1988 = NA_integer_,
    n_missing_days_since_2014 = NA_integer_,
    distance_km_from_gayini_centroid = round(as.numeric(sf::st_distance(
      sf::st_as_sf(dplyr::pick(longitude, latitude), coords = c("longitude", "latitude"), crs = 4326, remove = FALSE),
      sf::st_sfc(sf::st_point(gayini_centroid), crs = 4326),
      by_element = FALSE
    )) / 1000, 1),
    gayini_position_note = dplyr::case_when(
      longitude > max(sf::st_bbox(gayini_boundary)[c("xmin", "xmax")]) ~ "upstream/east of Gayini boundary",
      longitude < min(sf::st_bbox(gayini_boundary)[c("xmin", "xmax")]) ~ "downstream/west of Gayini boundary",
      TRUE ~ "within Gayini longitude band / local control"
    ),
    notes = paste(notes, "Availability counts are deliberately not calculated until Task 03 to avoid bulk time-series downloads.", sep = " ")
  ) |>
  dplyr::select(
    station_id,
    station_name,
    river_or_watercourse,
    data_owner,
    source_system,
    source_station_id,
    latitude,
    longitude,
    datum_or_coordinate_note,
    has_flow_discharge,
    has_level,
    flow_units_raw,
    first_flow_date,
    last_flow_date,
    n_flow_days_available,
    n_missing_days_since_1988,
    n_missing_days_since_2014,
    recommended_priority,
    priority_reason,
    candidate_group,
    gayini_position_note,
    distance_km_from_gayini_centroid,
    flow_variable_codes,
    notes
  ) |>
  dplyr::arrange(
    factor(recommended_priority, levels = c("primary_candidate", "secondary_candidate", "context_only", "reject")),
    distance_km_from_gayini_centroid
  )

candidate_shortlist <- station_catalogue |>
  dplyr::filter(recommended_priority == "primary_candidate") |>
  dplyr::arrange(
    factor(candidate_group, levels = c("upstream_context", "upstream_local", "local_upstream", "local_downstream", "downstream_context")),
    distance_km_from_gayini_centroid
  )

checks <- tibble::tibble(
  check_name = c(
    "catalogue_rows",
    "shortlist_rows",
    "shortlist_all_murrumbidgee_river",
    "shortlist_all_have_flow_discharge",
    "shortlist_size_within_requested_range",
    "has_upstream_context",
    "has_local_upstream",
    "has_local_downstream",
    "has_downstream_context",
    "availability_counts_deferred"
  ),
  check_value = c(
    nrow(station_catalogue),
    nrow(candidate_shortlist),
    all(candidate_shortlist$river_or_watercourse == "Murrumbidgee River"),
    all(candidate_shortlist$has_flow_discharge),
    dplyr::between(nrow(candidate_shortlist), 3, 8),
    any(candidate_shortlist$candidate_group == "upstream_context"),
    any(candidate_shortlist$candidate_group == "local_upstream"),
    any(candidate_shortlist$candidate_group == "local_downstream"),
    any(candidate_shortlist$candidate_group == "downstream_context"),
    all(is.na(station_catalogue$n_flow_days_available))
  ),
  note = c(
    "Includes primary, secondary, context-only and rejected Murrumbidgee River gauges.",
    "Detailed-download shortlist is intentionally capped at primary candidates only.",
    "User requested Murrumbidgee gauges only.",
    "Verified using WaterNSW discharge variables 141.*.",
    "Task 02 asks for no more than about 6-8 gauges unless broader coverage is requested.",
    "Darlington Point is retained as upstream context.",
    "Hay Weir and Maude Weir are retained as local upstream/control gauges.",
    "Redbank Weir is retained as local downstream/control gauge.",
    "Balranald Weir downstream is retained as downstream check gauge.",
    "Missing-day counts require Task 03 time-series download; not calculated in metadata-only task."
  )
)

readr::write_csv(station_catalogue, file.path(root_dir, "data_intermediate/gauge_catalogue/murrumbidgee_station_catalogue.csv"))
readr::write_csv(candidate_shortlist, file.path(root_dir, "data_processed/candidate_gauge_shortlist.csv"))
readr::write_csv(checks, file.path(root_dir, "Output/diagnostics/gauge_catalogue_checks.csv"))

map_catalogue <- station_catalogue |>
  dplyr::filter(
    longitude >= 143.25,
    longitude <= 146.15,
    latitude >= -35.05,
    latitude <= -34.25
  )
station_points <- sf::st_as_sf(map_catalogue, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
map_plot <- ggplot2::ggplot() +
  ggplot2::geom_sf(data = gayini_boundary, fill = "#d9f0d3", colour = "#238b45", linewidth = 0.5) +
  ggplot2::geom_sf(
    data = station_points,
    ggplot2::aes(colour = recommended_priority),
    size = 2.7
  ) +
  ggrepel::geom_text_repel(
    data = sf::st_drop_geometry(station_points),
    ggplot2::aes(x = longitude, y = latitude, label = station_id, colour = recommended_priority),
    size = 3,
    max.overlaps = 30,
    show.legend = FALSE
  ) +
  ggplot2::coord_sf(xlim = c(143.25, 146.25), ylim = c(-35.0, -34.25), expand = FALSE) +
  ggplot2::scale_colour_manual(
    values = c(
      primary_candidate = "#2166ac",
      secondary_candidate = "#67a9cf",
      context_only = "#7f7f7f",
      reject = "#b2182b"
    )
  ) +
  ggplot2::labs(
    title = "Candidate Murrumbidgee flow gauges for Gayini",
    subtitle = "Lower-system focus; upper western-fall context gauges remain in the catalogue",
    x = "Longitude",
    y = "Latitude",
    colour = "Priority"
  ) +
  ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1)) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(
    legend.position = "bottom",
    legend.title = ggplot2::element_blank(),
    panel.grid.minor = ggplot2::element_blank()
  )

ggplot2::ggsave(
  file.path(root_dir, "Output/figures/candidate_gauge_map.png"),
  map_plot,
  width = 9,
  height = 5.5,
  dpi = 200
)

writeLines(capture.output(sessionInfo()), file.path(root_dir, "Output/logs/01_catalog_candidate_gauges_session_info.txt"))

message("Wrote Task 01 source audit and Task 02 Murrumbidgee-only gauge catalogue/shortlist.")

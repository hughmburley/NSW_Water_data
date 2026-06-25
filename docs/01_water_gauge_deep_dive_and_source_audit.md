# Task 01 — Water gauge source audit for Murrumbidgee / Gayini

## Goal

Audit and document the best data-access route for Murrumbidgee River flow/discharge gauge data relevant to Gayini. The final workflow should use only water flow/discharge data for relevant Murrumbidgee gauges. Do not collect water quality, groundwater, rainfall, allocations, trade, or storage data unless needed only as metadata/context.

## Important project decision

BFAST/tbreak is out of active scope for now. Adrian does not think it is necessary. This workflow should focus on hydrological data patterns and time-series summaries that help interpret remote-sensing inundation and total vegetation patterns.

## Priority source URLs to review

Official / primary sources:

- https://datasets.seed.nsw.gov.au/dataset/water-data-online
- https://www.waternsw.com.au/water-services/water-data
- https://www.waternsw.com.au/water-services/water-data/water-insights
- https://www.bom.gov.au/waterdata/
- https://www.bom.gov.au/cgi-bin/wrap_fwo.pl?IDN60174.html
- https://mdbwip.bom.gov.au/murrumbidgee
- https://data.nsw.gov.au/data/dataset/river-basin-maps-and-water-monitoring-gauging-station-details-pinneena-maps
- https://api.nsw.gov.au/Product/Index/26

Reusable code / packages to inspect:

- https://github.com/MDBAuth/MDBA_Gauge_Getter
- https://github.com/buzacott/bomWater
- https://github.com/andrewcowley/WaterNSW-data-API-documentation
- https://github.com/galenholt/hydrogauge
- https://github.com/csiro-hydroinformatics/pybomwater

## Known source interpretation from research

### WaterNSW

WaterNSW Water Data / WaterInsights should be treated as the main NSW operational hydrometric source. WaterNSW states that WaterInsights covers river gauges, river flows, historical data, storage levels and operations updates. WaterNSW also has an API developer portal for incrementally downloading hydrometric data, but registration may be required for full API documentation and higher rate limits.

### BoM Water Data Online

BoM Water Data Online provides public access to Australian water data. It is useful as a national, quality-checked fallback/cross-check, especially through packages that use the BoM WISKI/SOS interface.

### MDBA Gauge Getter

MDBA Gauge Getter is a Python package that already abstracts several Australian state water portals. For NSW, it uses `realtimedata.waternsw.com.au` and, by default, returns daily mean flow in ML/day for a given gauge number. This looks like the strongest first prototype route for NSW flow.

### bomWater

`bomWater` is an R package that gets BoM Water Data Online data via the WISKI API. It provides `get_daily()`, `get_monthly()`, `get_yearly()` and related functions. Its Water Course Discharge examples return units in m3/s with quality codes, so the workflow must convert to ML/day where needed.

## Deliverables

Write these files:

- `docs/source_audit/murrumbidgee_gauge_source_audit.md`
- `docs/source_audit/source_capability_matrix.csv`
- `docs/source_audit/reusable_code_audit.csv`

The capability matrix should include columns:

- `source_name`
- `url`
- `source_type` (`official_portal`, `api`, `python_package`, `r_package`, `documentation`, `third_party`)
- `supports_station_catalogue`
- `supports_daily_flow`
- `supports_hourly_flow`
- `units_returned`
- `quality_codes_available`
- `requires_api_key_or_registration`
- `rate_limit_or_access_note`
- `recommended_role` (`primary`, `fallback`, `cross_check`, `documentation_only`)
- `notes`

## QA requirements

- Do not hard-code gauges until the station catalogue task is complete.
- Do not download bulk data in this task.
- Record enough source detail that a later analyst can understand why the chosen API/package was used.

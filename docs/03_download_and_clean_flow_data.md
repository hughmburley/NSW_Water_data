# Task 03 — Download and clean Murrumbidgee flow data

## Goal

Download, standardise and QA daily flow/discharge time series for shortlisted Murrumbidgee gauges relevant to Gayini.

## Preferred implementation order

1. Prototype with MDBA Gauge Getter for NSW WaterNSW gauges.
2. Cross-check one or two gauges using BoM Water Data Online via `bomWater` if practical.
3. Use direct WaterNSW/API or WaterNSW-data-API-documentation only if the package route fails or lacks required metadata.

## Data scope

Only download flow/discharge time series. Do not download water quality, groundwater, rainfall, allocations or trade data.

Preferred time range:

- Start: `1988-07-01` if available, to match long Landsat annual inundation context.
- Also create strong recent subset from `2013-07-01` onward, to match RS pre/post period.
- End: latest available date.

## Units and conversions

Standardise all output to:

- `flow_mld` = ML/day
- `flow_m3s` = cubic metres per second

Conversion:

- `1 m3/s = 86.4 ML/day`
- `1 ML/day = 1 / 86.4 m3/s`

Always preserve raw units and raw values before conversion.

## Output tables

Write:

- `data_raw/gauge_downloads/<source>/<station_id>_<source>_raw.csv`
- `data_intermediate/cleaned_daily/<station_id>_daily_flow_clean.csv`
- `data_processed/murrumbidgee_daily_flow_all_gauges.csv`
- `Output/diagnostics/daily_flow_download_checks.csv`
- `Output/diagnostics/daily_flow_quality_summary.csv`
- `Output/figures/daily_flow_timeseries_by_gauge.png`
- `Output/figures/daily_flow_missingness_by_gauge.png`

Clean daily table columns:

- `station_id`
- `station_name`
- `date`
- `water_year`
- `calendar_year`
- `month`
- `source_system`
- `value_raw`
- `unit_raw`
- `flow_mld`
- `flow_m3s`
- `quality_code`
- `quality_label`
- `is_missing`
- `is_provisional`
- `is_estimated`
- `download_timestamp`
- `source_url_or_package`

## QA requirements

- Fail if a table mixes stations without `station_id`.
- Fail if flow values are negative unless explicitly flagged and justified.
- Warn if units are unknown.
- Warn if more than 20% of days are missing in the 2014-present period.
- Write a station-level summary of first date, last date, n days, n missing, units, source package and quality-code distribution.
- Keep API keys out of Git. Use `.Renviron`, environment variables or local untracked config if needed.

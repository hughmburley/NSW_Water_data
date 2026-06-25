# Task 04 — Flow summary metrics for Gayini RS interpretation

## Goal

Convert daily flow data into monthly, seasonal and water-year summaries that can be joined to Gayini remote-sensing outputs and used in review figures.

## Active analysis framing

No BFAST/tbreak for now. Focus on interpretable data patterns:

- wet/dry years
- event timing
- flow pulses before inundation observations
- monthly and water-year context for total vegetation
- lagged descriptive summaries, not causal breakpoint modelling

## Required summary tables

Write:

- `data_processed/murrumbidgee_flow_monthly_summary.csv`
- `data_processed/murrumbidgee_flow_water_year_summary.csv`
- `data_processed/murrumbidgee_flow_event_summary.csv`
- `data_processed/gayini_ready_gauge_daily.csv`
- `data_processed/gayini_ready_gauge_monthly.csv`
- `data_processed/gayini_ready_gauge_water_year.csv`

## Monthly metrics

For each `station_id × month`:

- `mean_flow_mld`
- `median_flow_mld`
- `max_flow_mld`
- `min_flow_mld`
- `sum_flow_ml` where appropriate as daily volume sum
- `n_days`
- `n_missing_days`
- `pct_days_missing`
- `n_days_flow_above_threshold_*` for candidate thresholds if defined
- `flow_pulse_flag_*` if thresholds are defined

## Water-year metrics

For each `station_id × water_year`:

- `mean_flow_mld`
- `median_flow_mld`
- `max_flow_mld`
- `annual_volume_ml`
- `n_days_observed`
- `pct_days_missing`
- `annual_exceedance_days_threshold_*` if thresholds are defined
- `wet_year_rank`
- `wet_year_percentile`

## Event metrics

Define events only after basic summaries are clean. First pass may use simple flow thresholds or percentile thresholds.

Potential event fields:

- `event_id`
- `station_id`
- `event_start_date`
- `event_end_date`
- `event_duration_days`
- `event_peak_flow_mld`
- `event_volume_ml`
- `event_threshold_mld`
- `event_threshold_type`

## Suggested first thresholds

Do not hard-code ecological thresholds as final. Start with exploratory thresholds:

- station-specific 75th / 90th / 95th percentile of daily flow in the full record
- optional named operational thresholds if provided by Adrian or WaterNSW/MDBA reports

## Figures

Write:

- `Output/figures/monthly_flow_timeseries_selected_gauges.png`
- `Output/figures/water_year_flow_summary_selected_gauges.png`
- `Output/figures/flow_event_rug_selected_gauges.png`
- `Output/figures/flow_vs_rs_inundation_overview.png` after Gayini RS outputs are imported

## QA requirements

- Do not compute water-year summaries with high missingness without flagging.
- Do not compare gauges directly unless units and date ranges are standardised.
- Keep all threshold definitions in a config file or lookup CSV.

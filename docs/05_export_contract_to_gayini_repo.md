# Task 05 — Export contract from gauge repo to Gayini repo

## Goal

Create clean, small, stable exports from `Murrumbidgee_Gauge_Workflow` that can be copied/imported into the main Gayini remote-sensing repo.

The main Gayini repo should not need raw gauge downloads or API code. It should only consume final cleaned gauge tables.

## Export destination in Gayini repo

Suggested target:

`D:/Github_repos/Gayini/Input/hydrology/`

Export files:

- `gayini_gauge_metadata.csv`
- `gayini_gauge_daily.csv`
- `gayini_gauge_monthly.csv`
- `gayini_gauge_water_year.csv`
- `gayini_gauge_event_summary.csv`
- `gayini_gauge_readme.md`

## Export fields

### `gayini_gauge_metadata.csv`

- `station_id`
- `station_name`
- `river_or_watercourse`
- `latitude`
- `longitude`
- `source_system`
- `recommended_role`
- `distance_or_context_to_gayini_note`
- `first_date`
- `last_date`
- `n_days_available`
- `data_quality_summary`

### `gayini_gauge_daily.csv`

- `station_id`
- `date`
- `water_year`
- `flow_mld`
- `flow_m3s`
- `quality_code`
- `source_system`
- `missing_flag`

### `gayini_gauge_monthly.csv`

- `station_id`
- `month_start`
- `water_year`
- `mean_flow_mld`
- `median_flow_mld`
- `max_flow_mld`
- `monthly_volume_ml`
- `pct_days_missing`

### `gayini_gauge_water_year.csv`

- `station_id`
- `water_year`
- `mean_flow_mld`
- `median_flow_mld`
- `max_flow_mld`
- `annual_volume_ml`
- `wet_year_percentile`
- `pct_days_missing`

## Gayini repo integration

Add or update Gayini scripts later:

- `08_import_hydrology_gauge_data.R`
- `09_join_rs_and_gauge_timeseries.R`
- `10_plot_rs_gauge_review_figures.R`

These should join gauge summaries to:

- annual inundation frequency / annual occurrence tables
- daily/monthly inundation event tables
- total vegetation monthly/seasonal summaries
- selected plot dashboards

## QA requirements

- Exports must be reproducible from the gauge repo.
- Each export needs a generation timestamp and source-version note.
- Never manually edit exported CSVs inside the Gayini repo. Regenerate from the gauge repo instead.

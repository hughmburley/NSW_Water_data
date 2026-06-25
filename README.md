# Murrumbidgee Gauge Workflow

Standalone workflow for downloading, cleaning, summarising and exporting Murrumbidgee gauge-flow data for the Gayini remote-sensing analysis.

## Purpose

This repo keeps hydrology/gauge work separate from the main Gayini remote-sensing repo. It should export clean, small CSV tables that can be imported by the main Gayini workflow.

## Intended exports

- `data_processed/gayini_gauge_daily.csv`
- `data_processed/gayini_gauge_monthly.csv`
- `data_processed/gayini_gauge_water_year.csv`
- `data_processed/gayini_gauge_event_summary.csv`
- `data_processed/gauge_metadata.csv`

Copy these outputs into the main Gayini repo under:

```text
D:/Github_repos/Gayini/Input/hydrology/
```

## Workflow

1. `scripts/00_setup_project.R`
2. `scripts/01_catalog_candidate_gauges.R`
3. `scripts/02_download_gauge_data.R`
4. `scripts/03_clean_daily_flow.R`
5. `scripts/04_make_water_year_summaries.R`
6. `scripts/05_export_gayini_ready_tables.R`

## Notes

The active focus is data patterns and hydrological context, not BFAST/tbreak breakpoint modelling.

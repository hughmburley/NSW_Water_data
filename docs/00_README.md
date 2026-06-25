# Murrumbidgee Gauge Workflow — Codex instruction pack

Date: 2026-06-22
Project repo: `D:/Github_repos/Murrumbidgee_Gauge_Workflow`
Parent project: Gayini remote-sensing / hydrology context work

## Active scope

Build a robust, reproducible gauge-flow workflow for the Murrumbidgee River, focused only on flow/discharge time series that can contextualise Gayini inundation and vegetation time series.

Do **not** implement BFAST/tbreak in this repo. Adrian does not think breakpoint modelling is necessary for now. The goal is data patterns, hydrology context, and clean time-series exports for the Gayini remote-sensing repo.

## Task files

1. `01_water_gauge_deep_dive_and_source_audit.md`
2. `02_gauge_catalogue_and_candidate_station_shortlist.md`
3. `03_download_and_clean_flow_data.md`
4. `04_flow_summary_metrics_for_gayini.md`
5. `05_export_contract_to_gayini_repo.md`

Start with task 01 and 02 before writing downloader code. The first coding milestone is a station catalogue and candidate shortlist, not a bulk download.

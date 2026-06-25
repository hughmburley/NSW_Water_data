# Export contract to Gayini remote-sensing repo

Date: 2026-06-22

The Gayini remote-sensing repo should import only the clean hydrology products from this repository. It should not download, clean or call WaterNSW/BoM gauge APIs itself.

Approved import products:

- `data_processed/murrumbidgee_daily_flow_all_gauges.csv`
- `data_processed/murrumbidgee_monthly_flow_all_gauges.csv`
- `data_processed/murrumbidgee_water_year_flow_all_gauges.csv`
- `data_processed/candidate_gauge_shortlist.csv`

The daily table preserves raw values and units and also provides standardised `flow_mld` and `flow_m3s` fields. The monthly and water-year tables are derived summaries for July-June hydrological years. The station shortlist remains the source of gauge identity and upstream/local/downstream interpretation.

Review before joining to remote-sensing outputs:

- Confirm the six-gauge shortlist remains the desired scope.
- Check `Output/diagnostics/daily_flow_station_coverage_summary.csv` for coverage and missingness.
- Check `Output/diagnostics/daily_flow_download_checks.csv` for warnings before interpreting recent RS periods.
- Keep unit handling explicit: WaterNSW raw discharge is ML/day and `flow_m3s` is converted using 1 ML/day = 1 / 86.4 m3/s.

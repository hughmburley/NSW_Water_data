# Task 02 — Gauge catalogue and candidate station shortlist

## Goal

Create a reproducible station catalogue and shortlist gauges relevant to Gayini hydrology. The shortlist should focus on Murrumbidgee River flow/discharge gauges that may explain inundation at Gayini / Lowbidgee.

## Important caution

Do not assume the closest gauge is automatically the best explanatory gauge. We need upstream/downstream context, possible operational weirs, travel-time lags, and local floodplain controls.

## Candidate gauges / names to investigate first

Use official station catalogues/API results to verify station IDs, names, coordinates, data availability and whether they have flow/discharge data.

High-priority Murrumbidgee river gauges from BoM Murrumbidgee page:

- `410021` — Murrumbidgee River at Darlington Point
- `410068` — Murrumbidgee River at Glendale
- `410195` — Murrumbidgee River at Upstream Gobarralong Bridge
- `410130` — Murrumbidgee River Downstream Balranald Weir
- `410008` — Murrumbidgee River Downstream Burrinjuck Dam

Operational/local lower-Murrumbidgee names to search/verify in WaterNSW/Pinneena/API catalogues:

- Maude Weir / Maude Weir downstream
- Redbank Weir
- Hay Weir / Murrumbidgee at Hay
- Carathool Bridge
- Wagga Wagga gauge (important for environmental water release constraints, but upstream and not local)
- Balranald Weir downstream

## Station catalogue fields

Create:

- `data_intermediate/gauge_catalogue/murrumbidgee_station_catalogue.csv`
- `data_processed/candidate_gauge_shortlist.csv`
- `Output/diagnostics/gauge_catalogue_checks.csv`
- `Output/figures/candidate_gauge_map.png` if mapping dependencies are available

Station catalogue columns:

- `station_id`
- `station_name`
- `river_or_watercourse`
- `data_owner`
- `source_system`
- `latitude`
- `longitude`
- `datum_or_coordinate_note`
- `has_flow_discharge`
- `has_level`
- `flow_units_raw`
- `first_flow_date`
- `last_flow_date`
- `n_flow_days_available`
- `n_missing_days_since_1988`
- `n_missing_days_since_2014`
- `recommended_priority` (`primary_candidate`, `secondary_candidate`, `context_only`, `reject`)
- `priority_reason`
- `notes`

## Candidate selection logic

For Gayini, keep at least three kinds of candidate gauges:

1. **Local lower-Murrumbidgee / Lowbidgee gauges** — likely closest to floodplain inundation.
2. **Upstream river-flow context gauges** — useful for pulse timing and larger catchment wet/dry context.
3. **Downstream gauges** — useful for checking whether water passed through / downstream and for possible lag comparisons.

Do not select more than about 6–8 gauges for detailed download unless Adrian requests broader coverage.

## QA requirements

- Verify that each retained station has flow/discharge data, not only level.
- Preserve raw units and convert later; do not silently mix m3/s and ML/day.
- Include a column stating whether station ID came from BoM/MDBA pages, WaterNSW, Pinneena, or another source.
- Record rejected gauges and why they were rejected.

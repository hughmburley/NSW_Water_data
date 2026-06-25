# Murrumbidgee gauge source audit

Date: 2026-06-22

## Scope

This audit is limited to Murrumbidgee River flow/discharge gauges relevant to Gayini / Lowbidgee hydrology. It deliberately excludes water quality, groundwater, rainfall, allocations, trade, and storage data except where those sources help identify or interpret flow-gauge metadata.

## Recommended data route

Use the WaterNSW real-time hydrometric API as the primary source for NSW Murrumbidgee discharge data. The public API exposes station metadata, coordinates, site variables and discharge variables in Megalitres/Day. For later downloads, the MDBA Gauge Getter package is a strong first implementation route because it already wraps WaterNSW for NSW and defaults to daily mean flow in ML/day.

Use BoM Water Data Online as the fallback and cross-check source. BoM is valuable because it exposes a national station catalogue and quality-checked Water Course Discharge series through the WISKI service, but discharge is returned in m3/s and must be converted before being mixed with WaterNSW ML/day data.

## Key source notes

- WaterNSW describes WaterInsights as covering river gauges, river flows, historical data, storage levels and operations updates, and notes that an API developer portal exists for incremental hydrometric downloads.
- API.NSW lists the WaterInsights product as hydrometric information for NSW surface and groundwater from WaterNSW monitoring programs, with endpoint limits for authorised users.
- WaterNSW real-time API calls used in this task were metadata-only: station descriptors and variable lists. No bulk flow time series were downloaded.
- BoM Water Data Online was used to verify that high-priority Murrumbidgee station IDs have Water Course Discharge catalogue records.
- Pinneena maps are useful historical context, but the NSW open-data page warns that the maps were completed in March 2011 and are not current.

## Decision

Proceed to Task 03 with a narrow WaterNSW-first download prototype for the approved candidate shortlist only. Keep BoM/bomWater as an independent fallback and unit cross-check, and record raw units before any conversion.

## Files

- `source_capability_matrix.csv`
- `reusable_code_audit.csv`

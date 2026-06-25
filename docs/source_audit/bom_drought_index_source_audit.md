# BOM drought / rainfall-deficiency source audit

Date: 2026-06-22

## Decision

This task uses a `bom_station_rainfall_proxy`: Bureau of Meteorology Climate Data Online monthly rainfall for station `049002` Balranald (RSL). It is a local lower-Murrumbidgee rainfall proxy for Gayini/Lowbidgee QA, not a gridded AGCD extraction.

## Primary BOM source family reviewed

- BOM drought pages: https://www.bom.gov.au/climate/drought/
- BOM climate maps: https://www.bom.gov.au/climate/maps/
- AGCD map notes: https://www.bom.gov.au/climate/austmaps/about-agcd-maps.shtml
- Drought percentages map notes: https://www.bom.gov.au/climate/rainfall/about/drought-percentages-maps.html

BOM drought products are rainfall-deficiency and water-availability context products. BOM drought statements commonly describe serious and severe rainfall deficiencies using the lowest 10% and lowest 5% of comparable historical rainfall totals. BOM rainfall maps include rainfall totals, percentages, deciles, drought and anomalies. AGCD is BOM's official monthly gridded rainfall analysis and has replaced AWAP for monthly gridded rainfall maps.

The public map pages are suitable for visual/reference use, but a simple documented point-extraction URL for AGCD monthly rainfall/deficiency grids was not available in this run. To avoid inventing data or silently switching to non-BOM sources, the implementation falls back to BOM Climate Data Online station rainfall.

## Fallback source used

Source URL pattern: `http://www.bom.gov.au/jsp/ncc/cdio/weatherData/av?p_nccObsCode=139&p_display_type=dataFile&p_stn_num=<station_id>`.

Candidate station probes found long monthly rainfall records for Balranald (RSL) `049002`, Hay (Miller Street) `075031`, Hay Airport AWS `075019`, Griffith Airport AWS `075041`, Wakool (Calimo) `075012`, Goolgowi (Moira St) `075025`, and Thelangerin East `075063`. Balranald (RSL) was selected because it has a long current record (1879-2026 in the accessed page) and is locally relevant to the lower Murrumbidgee downstream/Gayini context.

## Variables not created

No AGCD gridded point or boundary-average rainfall variables are created in this run. No official BOM gridded drought-map pixel values are extracted. Percentiles and deciles are locally calculated from station rainfall history by ending calendar month and rolling window.

## Interpretation caution

This context is for QA and interpretation only. It does not fill missing gauge-flow data, and it does not convert WaterNSW unavailable-quality placeholders to drought-related zero flow.

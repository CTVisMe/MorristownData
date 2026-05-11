# Data Sources

Raw data files are **not committed** to this repository due to size. Download them and place them here before running the pipeline.

| File | Source | Notes |
|------|--------|-------|
| `NJ_Construction_Permit_Data_<date>.csv` | [NJ DCA Construction Permits (data.nj.gov)](https://data.nj.gov/Housing/NJ-Construction-Permit-Data/w9se-dmra) | Statewide, ~2.7M rows. Filter to MuniID 1422/1423/1424. |
| `NJSP_Traffic_Stop_Data_<date>.csv` | [NJ State Police Traffic Stops (data.nj.gov)](https://data.nj.gov/Public-Safety/New-Jersey-State-Police-Traffic-Stops/ptvh-3jm6) | Statewide, ~399K rows. No lat/lon — Troop/Station only. |
| `ParcelsMODIV/` (shapefile) | [NJ Office of GIS — MODIV Parcels](https://njogis-newjersey.opendata.arcgis.com/datasets/parcel-centroids-of-new-jersey-modiv/) | Morris County only. EPSG:3424. |

After downloading, run `scripts/00_filter_data.R` once to produce the filtered subsets in `data/filtered/`.

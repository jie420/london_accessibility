# London Transport Accessibility & Deprivation Analysis

Analysis pipeline examining the relationship between public transport accessibility to employment (cumulative opportunity measures A45/A60, computed via r5r) and area-level deprivation (IMD 2019) across London LSOAs.

## Pipeline

| Script | Purpose | Key output |
|---|---|---|
| `01_imd_choropleth.R` | Filter national LSOA boundaries to Greater London (4,994 LSOAs); join IMD 2019 deciles; produce choropleth map | `data/boundaries/london_lsoa_2021.gpkg`, `output/imd_choropleth.png` |
| `02_network_modelling.R` | Build multimodal (GTFS + OSM) network in r5r using the 4,994 Greater London LSOA centroids from step 1 as origins/destinations; compute the travel time matrix; derive A45/A60 cumulative opportunity accessibility scores | `output/travel_time_matrix.csv`, `output/accessibility_scores.csv` |
| `03_statistical_analysis.R` | Join accessibility to IMD; Kruskal-Wallis, Dunn post-hoc, global/local Moran's I (LISA), OLS and spatial lag regression | `output/analysis_results.csv` |
| `04_visualisation.R` | Box plots, choropleth, LISA cluster map, scatter plot | `output/*.png` |
| `calc.R` | Verifies mean/median A45/A60 by IMD decile reported in dissertation tables | `output/decile_summary_stats.csv` |

## Requirements
R packages: `sf`, `dplyr`, `stringr`, `readr`, `readxl`, `ggplot2`, `r5r`,
`dunn.test`, `spdep`, `spatialreg`.

## Data

**Included in this repository** (small, derived files needed to run/verify
the pipeline):
- `data/boundaries/london_lsoa_2021.gpkg` — Greater London LSOAs (2021 boundaries, 33 boroughs + City of London), filtered from the ONS national boundary file by `01_imd_choropleth.R`
- `output/accessibility_scores.csv`, `output/analysis_results.csv`, `output/decile_summary_stats.csv` — final A45/A60 accessibility scores and the joined analysis dataset
- `output/*.png` — figures produced by `04_visualisation.R`

**Not included** (large raw data files; download from the official sources
below and place under the paths shown, then run the scripts in order):

| Data | Path expected by scripts | Source |
|---|---|---|
| National LSOA boundaries (2021, BSC) | `data/boundaries/LSOA_2021_EW_BSC_V4.shp` | [ONS Open Geography Portal](https://geoportal.statistics.gov.uk/datasets/ons::lower-layer-super-output-areas-december-2021-boundaries-ew-bsc-v4-2/about) |
| IMD 2019 | `data/imd/ID_2019_for_London.xlsx` | [London Datastore: Indices of Deprivation](https://data.london.gov.uk/dataset/indices-of-deprivation-2l15g) |
| Census 2021 WP001 (workplace population) | `data/employment/WP001_lsoa.csv` | [ONS Census 2021](https://www.nomisweb.co.uk/sources/census_2021_wp) |
| GTFS timetables | `data/gtfs/london_gtfs.zip` | [Bus Open Data Service (BODS)](https://data.bus-data.dft.gov.uk/timetable/download/) |
| OSM road/path network | `data/osm/greater-london-latest.osm.pbf` | [Geofabrik: Greater London](https://download.geofabrik.de/europe/united-kingdom/england/greater-london.html) |

**Not included and not regenerated from a stable source:**
`output/travel_time_matrix.csv` (the raw r5r OD matrix) is too large to version-control (~4,994 × 4,994 rows) and is regenerated automatically by running `02_network_modelling.R`.

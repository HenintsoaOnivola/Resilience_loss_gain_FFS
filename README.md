# Resilience loss and gain in frontier food systems

**Mali · Mozambique · Solomon Islands, 2000–2025**

This repository holds the code and processed data behind the analysis of **resilience dynamics in frontier food systems**. It applies the early-warning (critical slowing down) component of the frontier food systems resilience framework of [Minoarivelo et al. (2025)](https://cgspace.cgiar.org/server/api/core/bitstreams/0413cd6e-8ca8-47c3-8786-50abebd03cf4/content) to three geographies, each standing for one type of frontier food system:

| Geography | Frontier food system type |
|---|---|
| Mozambique | Fragile and conflict-affected (FCA) |
| Mali, with Bamako–Kati as its urban core | Urban and peri-urban (UPU) |
| Solomon Islands | Island (IS) |

Indicators covering the five food system components (external drivers, food supply chain, food environment, consumer behaviour and food system outcomes) are collected at admin-2 level. Each one is linked to the **absorptive**, **adaptive** or **transformative** resilience capacity. Resilience loss or gain is then read from trends in variance, lag-1 autocorrelation and skewness computed in rolling windows.

---

## Contents

- [Repository structure](#repository-structure)
- [Workflow](#workflow)
- [Method in brief](#method-in-brief)
- [Requirements](#requirements)
- [Credentials](#credentials)
- [Data](#data)
- [Outputs](#outputs)
- [Citation](#citation)
- [Authors](#authors)
- [Licence](#licence)

---

## Repository structure

```
.
├── README.md
├── .gitignore
├── Data_Extraction_and_Processing/
│   ├── GEE_scripts/                              # Google Earth Engine (JavaScript) extractions
│   │   ├── extractChirps.js                      #   CHIRPS monthly rainfall per admin2
│   │   ├── extract_era5_hot_days.js              #   ERA5-Land hot days per admin2 (two-step, uses an asset)
│   │   ├── extract_wildfire_MCD64A1.js           #   MODIS MCD64A1 burned area per admin2
│   │   └── extract_LULC.js                       #   land use / land cover
│   ├── Cyclone_intensity_codes/
│   │   └── calculate_weighted_cyclone_intensity.R  # wind- and duration-weighted cyclone intensity
│   ├── Extract_data_drivers_suply_chain.R        # Part 1: external drivers and food supply chain
│   ├── Extract_data_food_env_consumer_outcomes.R # Part 2: food environment, consumer behaviour, outcomes
│   ├── data_table_indicators_2000-2025.docx      # indicator table (file / column / row of every indicator)
│   ├── Compute_resilience.R                      # resilience analysis (rolling windows, deltas, signals)
│   ├── bamako_urban_lens.R                       # same analysis restricted to Bamako and Kati
│   ├── fig1_capacity_variance_trends.R           # figure: variance deltas over time by capacity
│   ├── outputs/                                  # result tables
│   └── figures/                                  # result figures
└── Data Collected 2000-2025/                     # processed input data (see "Data")
```

> **Note:** the scripts use relative paths such as `../Data Collected 2000-2025` and `../admin2_boundaries`, so keep the two folders side by side. If you rename `Data Collected 2000-2025` (for example to `Data_Collected_2000-2025`), update `base_dir` / `data_folder` at the top of the R scripts.

---

## Workflow

Run the steps in this order. Steps 1–3 can be skipped if you only want to reproduce the resilience analysis from the processed data in this repository.

| Step | Script | What it does | Main outputs |
|---|---|---|---|
| 1 | `GEE_scripts/*.js` (in the [GEE Code Editor](https://code.earthengine.google.com/)) | Extracts CHIRPS rainfall, ERA5-Land hot days and MODIS burned area for GAUL admin-2 units, 2000–2025 | CSV exports, saved to `Data Collected 2000-2025/Climate_env_2_raw/` |
| 2 | `Extract_data_drivers_suply_chain.R` | Formats the GEE exports and downloads and processes cyclones (IBTrACS), drought (ERA5-Drought SPEI-3), conflict (ACLED), population (WorldPop), displacement (IOM DTM, IDMC), urbanization (GHS-SMOD), trade and production (FAOSTAT), cropland (C3S land cover), WDI/WGI and road density (OpenStreetMap via ohsome) | `Climate_env_2_processed/`, `Conflict_Intensity_processed/`, `Demographic_data_processed/`, `faostat_processed/`, `cropland_processed/`, `worldbank_processed/`, `Access_data_processed/` |
| 3 | `Extract_data_food_env_consumer_outcomes.R` | Downloads and processes WDI, World Bank Food Prices for Nutrition, WHO GHO, DHS, FAOSTAT (FBS, FS, CP), WFP prices, IPC / Cadre Harmonisé and OSM food outlets. Needs `population_count_2000-2025.xlsx` from step 2 | `Food_environment_processed/`, `Consumer_behavior_processed/`, `Food_system_outcomes_processed/`, `food_env_consumer_outcomes_long.csv`, extraction log |
| 4 | `Compute_resilience.R` | Reads every indicator listed in `data_table_indicators_2000-2025.docx` and computes rolling-window statistics, deltas, delta distributions and resilience signals by capacity and category | `outputs/`, `figures/` |
| 5 | `bamako_urban_lens.R` | Repeats the capacity-level analysis for Bamako district and Kati circle only | `outputs/resilience_signal_bamako_kati_urban_lens.csv` |
| 6 | `fig1_capacity_variance_trends.R` | Plots the median \|delta\| of variance over time by capacity (Mozambique, Mali, Bamako–Kati, Solomon Islands) | `figures/fig5_variance_delta_trends_by_capacity.png` |

The scripts are written to be run section by section in RStudio. They set the working directory to the script's own folder.

---

## Method in brief

1. **Standardisation:** each series (indicator × admin-2 unit) is z-scored. Sub-annual series are de-seasonalised by removing the mean of each calendar month.
2. **Rolling windows:** variance, lag-1 autocorrelation (AC1) and skewness are computed in 5-year windows moved forward one year at a time (2000–2004, …, 2021–2025).
3. **Deltas:** the change in each statistic between consecutive windows gives up to 21 deltas per series, labelled 2005–2025.
4. **Pooling:** at each window step, the absolute deltas of all series in a capacity (or category) are summarised by their median, with food system categories weighted equally.
5. **Signal:** Kendall's τ of the median |delta| over time. A positive τ means changes are growing, read as **resilience loss**. A negative τ means changes are shrinking, read as **resilience gain**. |τ| ≥ 0.4 is treated as a clear shift.
6. **Robustness:** the analysis is repeated on balanced series only (series with a delta at every window step), to rule out effects of series entering late.

There are two exceptions:

- **Urbanization level:** observed every 5 years, so its windows are pairs of observations (2000–2005, …, 2020–2025) and only variance is used.
- **Conflict:** months without recorded events are set to 0 over 2000–2025.

The capacity linked to each food system category follows Table 1 of [Minoarivelo et al. (2025)](https://cgspace.cgiar.org/server/api/core/bitstreams/0413cd6e-8ca8-47c3-8786-50abebd03cf4/content).

---

## Requirements

**R (≥ 4.3)** with the following packages:

```r
install.packages(c(
  # data handling
  "data.table", "dplyr", "tidyr", "tibble", "stringr", "lubridate", "jsonlite",
  # input / output
  "readxl", "writexl", "openxlsx", "officer", "arrow",
  # web APIs
  "httr2", "ecmwfr", "ohsome",
  # spatial
  "sf", "terra", "raster", "exactextractr", "geodata",
  # analysis and figures
  "pracma", "scales", "ggplot2", "ggridges", "patchwork",
  # RStudio helper used to set the working directory
  "rstudioapi"
))
```

**Google Earth Engine:** an Earth Engine account is needed to run the scripts in `GEE_scripts/`.

**Admin-2 boundaries:** the R scripts expect UNHCR admin-2 boundaries in `../admin2_boundaries`. These are not included in the repository. `Extract_data_food_env_consumer_outcomes.R` falls back to downloading simplified boundaries from the [UNHCR geoservices](https://gis.unhcr.org/arcgis/rest/services/core_v2/wrl_polbnd_adm2_a_unhcr/FeatureServer/0). The GEE scripts use [FAO GAUL 2015 level 2](https://developers.google.com/earth-engine/datasets/catalog/FAO_GAUL_2015_level2).

**IBTrACS cyclone tracks:** download `IBTrACS.since1980.list.v04r01.lines` (shapefile) from [NOAA NCEI](https://www.ncei.noaa.gov/products/international-best-track-archive) into `Data_Extraction_and_Processing/Cyclone_intensity_codes/`. It is excluded from the repository because of its size (> 100 MB).

---

## Credentials

Some sources need personal access credentials. **Never hard-code them in the scripts.** Put them in a user-level `.Renviron` file instead (open it with `usethis::edit_r_environ()`), then restart R:

```
CDS_KEY=your-copernicus-cds-personal-access-token
ACLED_EMAIL=your-acled-account-email
ACLED_PASSWORD=your-acled-password
```

| Variable | Used for | Where to get it |
|---|---|---|
| `CDS_KEY` | ERA5-Drought SPEI-3 (Copernicus Climate Data Store) | [CDS profile](https://cds.climate.copernicus.eu). You must also accept the dataset licence |
| `ACLED_EMAIL`, `ACLED_PASSWORD` | ACLED conflict events (OAuth token, cursor pagination) | [ACLED access](https://acleddata.com) |

`.Renviron` is listed in `.gitignore`.

---

## Data

### Included in the repository

The **processed** tables in `Data Collected 2000-2025/` are what `Compute_resilience.R` reads (about 20 MB in total):

| Folder / file | Content | Spatial / temporal resolution |
|---|---|---|
| `Climate_env_2_processed/` | Cyclone intensity, floods (CCVI, 2015+), hot days, rainfall, SPEI-3 drought, wildfire | admin-2, monthly / quarterly |
| `Conflict_Intensity_processed/` | Conflict intensity (ACLED) | admin-2, monthly |
| `Demographic_data_processed/` | Population count, urbanization level, IDPs (DTM, IDMC) | admin-2 / national, annual or 5-yearly |
| `faostat_processed/` | Production, fisheries, cereal trade and import dependency, livelihood (production) diversity | national, annual |
| `cropland_processed/` | Cropland share (C3S land cover) | admin-2, annual |
| `Access_data_processed/` | Road density (OpenStreetMap) | admin-2, annual (2008+) |
| `worldbank_processed/` | WDI indicators and governance (WGI) | national, annual |
| `Food_environment_processed/` | Food outlets, market structure, food prices, affordability, food safety | admin-2 / national |
| `Consumer_behavior_processed/` | Coping strategies, dietary patterns, food preferences, nutrition practices | admin-2 / national |
| `Food_system_outcomes_processed/` | Food security status (FAO, IPC / CH), nutrition, livelihoods, environmental and health outcomes | admin-2 / national |
| `food_env_consumer_outcomes_long.csv` | All part-2 indicators in one long table | — |

The full list of indicators, with descriptions, sources, resolution, coverage and the resilience capacity of each, is in `Data_Extraction_and_Processing/data_table_indicators_2000-2025.docx`.

### Not included (re-downloadable)

Raw downloads are excluded because they are large (several GB in total, with single files over GitHub's 100 MB limit) and can all be re-created with the extraction scripts. This covers FAOSTAT bulk files, WDI bulk zip, ERA5-Drought NetCDFs, C3S land cover, GHS-SMOD rasters, WorldPop rasters, raw WFP / DTM files and the IBTrACS shapefile.

### Data sources and terms of use

The processed data are derived from third-party datasets, each under its own licence and terms of use. **Check each provider's terms before reusing or redistributing the data.** For ACLED in particular, see the [ACLED terms of use](https://acleddata.com/terms-of-use/) on sharing derived data.

| Source | Indicators |
|---|---|
| [CHIRPS](https://www.chc.ucsb.edu/data/chirps) (Funk et al., 2015) | Rainfall |
| [ERA5-Land](https://cds.climate.copernicus.eu) (Muñoz-Sabater et al., 2021) | Hot days |
| [ERA5-Drought](https://cds.climate.copernicus.eu) (Copernicus C3S) | SPEI-3 drought |
| [IBTrACS v4](https://www.ncei.noaa.gov/products/international-best-track-archive) (Knapp et al., 2010) | Tropical cyclones |
| [MODIS MCD64A1](https://lpdaac.usgs.gov/products/mcd64a1v061/) (Giglio et al., 2018) | Wildfires |
| [CCVI](https://climate-conflict.org) | Floods (2015+) |
| [ACLED](https://acleddata.com) (Raleigh et al., 2010) | Conflict intensity |
| [WorldPop](https://www.worldpop.org) (Tatem, 2017) | Population |
| [GHSL GHS-SMOD](https://human-settlement.emergency.copernicus.eu) | Urbanization |
| [IOM DTM](https://dtm.iom.int), [IDMC](https://www.internal-displacement.org/database/) | Internal displacement |
| [FAOSTAT](https://www.fao.org/faostat/) | Production, trade, food balances, food security, CPI |
| [C3S Land Cover](https://cds.climate.copernicus.eu) | Cropland |
| [World Bank WDI](https://databank.worldbank.org/source/world-development-indicators), [WGI](https://www.worldbank.org/en/publication/worldwide-governance-indicators), Food Prices for Nutrition | Socio-economic, governance, affordability |
| [WHO GHO](https://www.who.int/data/gho) | Health and nutrition outcomes |
| [DHS Program](https://dhsprogram.com) | Nutrition practices |
| [WFP VAM](https://dataviz.vam.wfp.org/economic/prices) (via HDX) | Retail food prices |
| [IPC](https://www.ipcinfo.org) / Cadre Harmonisé (via HDX) | Acute food insecurity |
| [OpenStreetMap](https://www.openstreetmap.org) via [ohsome](https://api.ohsome.org) (Raifer et al., 2019) | Roads, food outlets, markets |

---

## Outputs

`Data_Extraction_and_Processing/outputs/`

| File | Content |
|---|---|
| `resilience_signal_by_capacity.csv` | Kendall's τ by country × capacity × statistic |
| `resilience_signal_by_capacity_balanced_series.csv` | Same, balanced series only |
| `resilience_signal_by_category.csv` | Kendall's τ by country × category × statistic |
| `resilience_signal_overall.csv` | Kendall's τ by country × statistic, all capacities pooled |
| `resilience_signal_bamako_kati_urban_lens.csv` | Capacity-level τ for Bamako and Kati |
| `delta_distributions_by_capacity.csv`, `delta_distributions_by_category.csv` | Median and quantiles of \|delta\| at each window step |
| `rolling_window_statistics.csv.gz` | Variance, AC1 and skewness for every series and window |
| `deltas_by_series.csv.gz` | Deltas for every series and window step |
| `indicator_inventory.csv`, `indicator_selection_log.csv` | Indicators used, coverage and extraction details |
| `resilience_findings.md` | Written summary of the findings |

`Data_Extraction_and_Processing/figures/`: delta distributions by capacity (`fig1_*`) and by category (`fig2_*`), median |delta| by capacity (`fig3`), signal heatmap by category (`fig4`) and variance delta trends by capacity (`fig5`).

---

## Citation

If you use this code or data, please cite:

> Minoarivelo, H. O., Ouedraogo, Y. and Melly, B. (forthcoming). *Resilience gain and loss in frontier food systems: Mali, Mozambique and the Solomon Islands, 2000–2025.*

and the framework paper:

> Minoarivelo, H. O., Ouedraogo, Y. and Craparo, A. C. W. (2025). *Exploring the dynamics of resilience loss and gain in frontier food systems through a systems analysis approach: a conceptual framework.* CGIAR Climate Security / CIAT. [CGSpace](https://cgspace.cgiar.org/server/api/core/bitstreams/0413cd6e-8ca8-47c3-8786-50abebd03cf4/content)

---

## Authors

- **H. O. Minoarivelo**: data extraction, analysis and code
- **A. Basel**: cyclone intensity code (with H. O. Minoarivelo)

Developed under the CGIAR Climate Security work on frontier food systems.

---

## Licence

*To be added.* For example, [MIT](https://choosealicense.com/licenses/mit/) for the code and [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) for the processed data, subject to the terms of the original data providers.

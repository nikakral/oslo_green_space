# Environmental justice in a densifying city: green space change in Oslo, 2008–2024

Code and data for the master thesis of Dominika Kralova, Norwegian University of Life Sciences (NMBU), 2026.

The thesis examines how green space in Oslo's 97 subdistricts changed between 2008 and 2024, and whether the changes are associated with population density, population growth, income and income growth. Green space is measured with Landsat NDVI in three ways (approach 1, spatial aggregation first; approach 2, temporal aggregation first; approach 3, green area at an NDVI threshold of 0.3).

## Repository structure

```
scripts/            R and Python scripts (run from the repository root)
data/raw/           subdistrict boundaries, population grid and Google Earth Engine exports
data/processed/     a few processed inputs that cannot be rebuilt without large or changing sources
outputs/            created by the scripts (not tracked)
renv.lock           R package versions
requirements.txt    Python package versions
```

## Software

- R 4.6.1 with the package versions in `renv.lock`. Run `renv::restore()` once to install them.
- Python 3.12 with the packages in `requirements.txt` (`pip install -r requirements.txt`).
- Google Earth Engine (Python API) for the satellite processing. This needs a Google Cloud project registered for Earth Engine.

## Data

| File | Source | Licence |
|---|---|---|
| `data/raw/delbydelsgrenser.geojson` | Subdistrict boundaries, Oslo kommune | Open data, Oslo kommune |
| `data/raw/oslo_delbydeler.*` | The same boundaries as a shapefile, created by `boundaries.R` for upload to Earth Engine | As above |
| `data/raw/population_grid250.*` | Population on 250 m grid, 2024, Statistics Norway (SSB), via Geonorge | NLOD |
| `data/raw/gee_exports/` | Exports from the Earth Engine scripts (NDVI, green area and pixel trends per subdistrict and year), calculated from Landsat imagery | Landsat data are public domain (USGS) |
| `data/processed/population.csv` | Population per subdistrict, Oslo kommune statistikkbank (table OK-BEF002), downloaded by `population.R` | Open data, Oslo kommune |
| `data/processed/income.csv` | Average gross income per person aged 17 and over, Oslo kommune statistikkbank (table OK-INN001), downloaded by `income.R` | Open data, Oslo kommune |
| `data/processed/residential_area.csv` | Residential land (km²) per subdistrict, calculated by `residential_area.R` | Result of this work (see below) |
| `data/processed/image_counts.csv` | Number of Landsat scenes per year, from `check_image_counts.py` | Result of this work |

NLOD is the Norwegian Licence for Open Government Data (https://data.norge.no/nlod/en). Population and income are included as downloaded, as the statistics bank may revise its figures.

Landsat Collection 2 Level 2 imagery (USGS) is accessed through Earth Engine and is not stored here.

### Data that are not included

Nasjonalt grunnkart for arealanalyse (NIBIO, SSB, Kartverket and Miljødirektoratet) is not open data. It is distributed under the Norge digitalt licence to Norge digitalt partners, which include Norwegian universities. The Oslo extract (`Basisdata_0301_Oslo_25832_GrunnkartArealanalyse_GPKG.gpkg`) is therefore not included, nor is any layer cut from it.

The grunnkart is used in two places.

- `residential_area.R` calculates the residential land per subdistrict. Only the resulting total per subdistrict is included (`residential_area.csv`), so the analysis can be run without the grunnkart.
- `map_water.R` draws the fjord, lakes and rivers on the maps. Without the grunnkart, the maps are drawn without water. With access to it, place the GeoPackage in `data/raw/` and the water layer is built on the first run.

## How to run

All scripts are run from the repository root.

**1. Satellite processing (optional, the exports are included)**

Upload `data/raw/oslo_delbydeler.*` and `data/raw/population_grid250.*` as Earth Engine assets, and set `GEE_PROJECT` at the top of each Python script to your own project. The scripts start export tasks to a Google Drive folder `GEE_exports`. Download the CSV files to `data/raw/gee_exports/`.

```
python scripts/oslo_ndvi_timeseries.py   # approach 1, NDVI per subdistrict and year
python scripts/pixel_trend_gee.py        # approach 2, pixel trends
python scripts/green_area_gee.py         # approach 3, green area at NDVI thresholds 0.2–0.6
python scripts/green_area_zones_gee.py   # green area per city zone
python scripts/check_image_counts.py     # Landsat scenes per year (Figure 2)
```

**2. Merge the exports**

```
python scripts/merge_ndvi_exports.py
python scripts/merge_green_area.py
```

**3. Socio-economic data and land use (optional, the results are included)**

```
Rscript scripts/population.R
Rscript scripts/income.R
Rscript scripts/residential_area.R       # needs the grunnkart GeoPackage (not included)
```

**4. Analysis, figures and tables**

```
Rscript scripts/study_area_map.R
Rscript scripts/analysis.R
Rscript scripts/sensitivity_landsat_2013.R
Rscript scripts/export_tables.R
```

`analysis.R` writes the figures to `outputs/` and the processed results to `data/processed/`. `export_tables.R` writes the LaTeX tables to `outputs/tables/`. `sensitivity_landsat_2013.R` repeats the trends from 2013 (Appendix D).

## Figures and tables in the thesis

| Thesis | File |
|---|---|
| Figure 1 | `outputs/maps/study_area_subdistricts.png` |
| Figure 2 | `outputs/diagnostics/image_counts.png` |
| Figure 3 | `outputs/maps/trends/a1_trend_abs_map.png`, `a2_trend_abs_map.png` |
| Figure 4 | `outputs/maps/trends/a1_trend_rel_map.png`, `a2_trend_rel_map.png` |
| Figure 5 | `outputs/maps/trends/a3_trend_abs_map_0_3.png`, `a3_trend_rel_map_0_3.png` |
| Figure 6 | `outputs/maps/socioeconomic/pop_density_map.png`, `pop_trend_map.png`, `income_baseline_map.png`, `income_trend_map.png` |
| Figures 7 and 8 | `outputs/scatter/relative/scatter_rel_population_main.png`, `scatter_rel_income_main.png` |
| Figure 9 | `outputs/maps/socioeconomic/bivariate_main_density_income.png` |
| Figure 10 | `outputs/zones/per_capita_decomposition.png` |
| Figure B.1 | `outputs/per_capita/per_capita_change_subdistricts.png` |
| Figures C.1 and C.2 | `outputs/scatter/relative/scatter_rel_population.png`, `scatter_rel_income.png` |
| Figures C.3 and C.4 | `outputs/maps/socioeconomic/bivariate_appendix_population.png`, `bivariate_appendix_income.png` |
| Table 2 | `outputs/tables/threshold_trend_summary_main.tex` |
| Table 3 | `outputs/tables/correlation_combined_0_3_main.tex` |
| Table 4 | `outputs/tables/correlation_within_0_3_main.tex` |
| Table 5 | `outputs/tables/zone_decomposition_table.tex` |
| Tables A.1 and A.2 | `outputs/tables/approach_agreement_main.tex`, `trend_vs_level_main.tex` |
| Tables B.1, B.2 and B.3 | `outputs/tables/subdistrict_trends_table.tex`, `socio_subdistricts_table.tex`, `per_capita_subdistricts_table.tex` |
| Tables C.1, C.2 and C.3 | `outputs/tables/correlation_socio_variables.tex`, `correlation_pearson_0_3_main.tex`, `correlation_spearman_0_3_main.tex` |
| Tables D.1 to D.4 | `outputs/tables/sensitivity_2013_*.tex` |

The aerial photos in Figures 11 to 21 are not produced by the code.

`analysis.R` also writes `outputs/figure_index.csv`, which lists each saved figure with a description of how it was calculated.

## Licence

The code is released under the MIT licence (see `LICENSE`). The data in `data/` remain under the licences of their original providers, listed above. When reusing them, credit Statistics Norway (SSB) for the population grid, Oslo kommune for the boundaries, population and income, and USGS for the Landsat imagery.

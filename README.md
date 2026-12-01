# Reproducing the biodiversity projections

The analysis fits abundance and compositional similarity models to PREDICTS, then applies the fitted responses to LUH2 land-use fractions and the EPPA–Demeter scenarios. Run the commands below from the repository root on macOS or Linux.

## Set up the environment

Use R, Python 3.11 or later, Bash and curl. The geospatial R packages use GDAL, GEOS, PROJ and the units library (UDUNITS2). The split-class transition analysis was run with Python 3.14. Its package versions are recorded in [the testing requirements](02_eppa_demeter_bii/testing/requirements.txt).

```sh
python3 -m venv .venv
source .venv/bin/activate
python -m pip install -r requirements.txt
mkdir -p 01_predicts_modeling/.Rlib
export R_LIBS_USER="$PWD/01_predicts_modeling/.Rlib"
Rscript -e 'install.packages(c("predictsr", "data.table", "dplyr", "readr", "sf", "terra", "lme4", "ggplot2", "tidyr", "scales", "clubSandwich", "estimability", "car", "performance", "jsonlite"), repos="https://cloud.r-project.org")'
```

## Rebuild the outputs

```sh
bash reproduce.sh
```

The script downloads the inputs, fits the PREDICTS models, builds the comparison tables, runs all four coefficient modes for both Demeter deliveries and verifies the resulting scores and rasters. It also runs the two additional crosswalks used for the initial delivery. The spatial inputs include about 6.9 GB of LUH2 data. The release contains 778 MB of compressed Demeter files. Allow additional disk space for extracted inputs, model caches and outputs.

| Results | Location |
| --- | --- |
| Model fits, coefficient exports, LUH2 projections and comparison tables | `01_predicts_modeling/output/15_balanced_bray_curtis/` |
| Initial Demeter scenario results | `02_eppa_demeter_bii/output/balanced_bray_curtis/` |
| Updated Demeter scenario results | `02_eppa_demeter_bii/output/balanced_bray_curtis/updated/` |
| Checks on cell scores, raster values and regional aggregates | `verification.csv` in each projection directory |

The updated business-as-usual scenario provides a check on the six-taxon AEZ projection. Its global headline BII rounds to 77.58% in 2010 and 77.45% in 2050. The project also provides separate entry points for held-out validation, the transition-based analysis and workbook formatting. [Reported scenario results](02_eppa_demeter_bii/REPORT.md) · [Held-out validation](01_predicts_modeling/validation/README.md) · [Transition workflow](02_eppa_demeter_bii/testing/README.md) · [Modeling and workbook instructions](01_predicts_modeling/README.md)

## Download inputs separately

| Input | Command | Source |
| --- | --- | --- |
| PREDICTS observations and site summaries, combined 2016 and 2022 releases | `Rscript --vanilla 00_biodiversity_data/predicts/download_predicts.R` | [2016 release](https://data.nhm.ac.uk/dataset/4e3a9108-3e25-43d8-9f58-31b40fe438d6) · [2022 release](https://data.nhm.ac.uk/dataset/d2bf57f3-ea67-469d-afd4-0b6416be9af2) |
| AEZ polygons and Natural Earth 5.1.1 country boundaries | `python3 00_spatial_data/download_spatial.py boundaries` | [AEZ release](https://doi.org/10.5281/zenodo.18795106) · [Natural Earth](https://www.naturalearthdata.com/downloads/10m-cultural-vectors/10m-admin-0-countries/) |
| LUH2 historical states, SSP2-4.5 future states and static quarter-degree grid | `python3 00_spatial_data/download_spatial.py luh2` | [University of Maryland LUH2](https://luh.umd.edu/data.shtml) |
| NHM 2015 raster, BTE summary table and Newbold Jaccard coefficients for the literature comparisons | `python3 00_biodiversity_data/bii/download_benchmarks.py` | [NHM v2.1.1](https://doi.org/10.5519/k33reyb6) · [BTE](https://doi.org/10.5519/he1eqmg1) · [Newbold et al.](https://doi.org/10.5519/0073893) |
| Original October 26 and November 25 Demeter deliveries | `python3 00_land_allocation/download_demeter.py` | [Project data release](https://github.com/emd-aquila/cs3-biodiversity/releases/tag/demeter-inputs-2026-11-25) |

Each Demeter delivery contains 17 scenarios and nine five-year steps from 2010 through 2050. Each step includes a NetCDF land-cover snapshot and a binary transition table. For the updated BAU inputs alone, use `python3 00_land_allocation/download_demeter.py --delivery updated --scenario 00`. The downloader checks each extracted file against the SHA-256 recorded from the original delivery. Scenario-level projection commands are in the [EPPA–Demeter workflow](02_eppa_demeter_bii/README.md).

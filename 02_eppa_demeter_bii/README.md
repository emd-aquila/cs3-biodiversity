# EPPA–Demeter biodiversity intactness projections

Download both scenario deliveries with `python3 00_land_allocation/download_demeter.py`.
The [reproduction guide](../README.md) covers the shared spatial inputs and the
PREDICTS fits needed for a fresh checkout.
The updated Demeter runs with separate natural and managed classes are the default.
Use `--delivery initial` to select the original runs. Both deliveries use the
same [six-group PREDICTS coefficients](../01_predicts_modeling/output/15_balanced_bray_curtis/report.md).

This workflow projects the existing PREDICTS land-use responses onto Kanishka’s
17 Demeter scenarios for 2010–2050 in five-year steps. Each parcel is one 0.5°
Demeter grid cell.

## Run the workflow

Run these commands from the repository root with an environment that has the
packages in the root `requirements.txt`. Rebuilding the AEZ-pooled
coefficients also uses R, `data.table`, `readr`, `lme4` and `estimability`.
The fitter uses `01_predicts_modeling/.Rlib` when available.

```sh
python -m 02_eppa_demeter_bii audit
python -m 02_eppa_demeter_bii run --coefficients all
python -m 02_eppa_demeter_bii verify --coefficients all
python -m 02_eppa_demeter_bii figures --coefficients all
```

The default mode is `aez-taxon`. Switch `--coefficients` to `aez-pooled`,
`global-taxon`, or `global-pooled` to select a different model. Global pooled
uses the saved global PREDICTS fit that pools the taxon observations.
Coefficient sources are in [PREDICTS modeling](../01_predicts_modeling/README.md).
The AEZ-pooled run uses the shared coefficient export and invokes the
PREDICTS fitter if the export is missing. Use
`Rscript 01_predicts_modeling/run_aez_pooled_coefficients.R` to refresh it.
`python -m 02_eppa_demeter_bii fit-pooled` delegates to the same fitter.

For the initial delivery, use `--crosswalk grass_as_pasture` to score all grass as pasture. The
`forest_history20_grass_as_pasture` option also distinguishes candidate
primary forest and secondary forest through the projection. Use the same
`--crosswalk` on `run`, `figures`, `verify`, `aggregate` and `export`.
Each alternate profile has a separate output subdirectory. The shorter
chart command below renders one all-scenario chart per coefficient mode.

```sh
python -m 02_eppa_demeter_bii --delivery initial run --coefficients all --crosswalk grass_as_pasture
python -m 02_eppa_demeter_bii --delivery initial figures --coefficients all --crosswalk grass_as_pasture --trajectories-only
python -m 02_eppa_demeter_bii --delivery initial verify --coefficients all --crosswalk grass_as_pasture
```

Use the delivery selector before the subcommand. Both timestamped and
untimestamped scenario folders are accepted, and the scenario IDs used by the
commands are the same across deliveries.

```sh
python -m 02_eppa_demeter_bii --delivery initial audit
python -m 02_eppa_demeter_bii --delivery initial run --coefficients all
python -m 02_eppa_demeter_bii --delivery initial verify --coefficients all
python -m 02_eppa_demeter_bii --delivery initial figures --coefficients all
```

| Delivery | Source under `00_land_allocation/` | Default crosswalk | Output under `02_eppa_demeter_bii/output/` |
| --- | --- | --- | --- |
| `--delivery initial` | `initial_Demeter_runs/` | `baseline_luh2` | `balanced_bray_curtis/` |
| `--delivery updated` | `updated_Demeter_runs/` | `split_classes` | `balanced_bray_curtis/updated/` |

`--input PATH` overrides the source folder and detects the delivery from
the NetCDF class names when `--delivery` is omitted. `--output PATH` and
`--predicts-output PATH` override the product and coefficient roots. The
alternative crosswalks in the preceding example apply to the initial delivery.

Use the saved products to export cell scores or calculate new regional tables:

```sh
python -m 02_eppa_demeter_bii aggregate --coefficients aez-taxon \
  --by country --by eppa_region --file country_eppa_bii.csv
python -m 02_eppa_demeter_bii export --scenario 00 --year 2050 \
  --file bau_2050_cell_scores.csv.gz
python -m 02_eppa_demeter_bii convert --scenario 13 --year 2050 \
  --file high_meat_2050_transitions.csv.gz
```

Repeat `--scenario` for a subset of runs or `--cell-id` for a subset of cells
on export. Conversion supports `--format wide` for the same coordinate-based
pivot as Kanishka’s script. The default long format preserves the source and
destination classes, area, full scenario ID, year, cell, and regional IDs.

## Inputs and projection

NetCDF fractions at each five-year step determine the area of each land
use in the BII projection. The audit compares adjacent snapshots against
the binary transitions, using the initial BAU grid-area factor of 0.995501558
for the updated delivery. It retains the raw binary areas and reports
unreconciled intervals and class-level residuals. The 2010 snapshot supplies
the baseline, and its flow file has no opening snapshot in the delivery.

The [other-land table](output/other_land/other_land_by_scenario_year.csv) and
[chart](output/other_land/other_land_by_year.png) cover both deliveries and
every supplied snapshot year. `stock_area_km2` gives the global area mapped
as `other` and `stock_change_km2` gives its change since the preceding map.
For comparison with the binaries, the table also gives the area-adjusted map
change, gross inflow and outflow, and the signed difference between the
adjusted map change and binary net flow. Blank changes in 2010 indicate the
missing opening map. To regenerate both products after auditing both deliveries:

```sh
python -m 02_eppa_demeter_bii.code.other_land
```

| Demeter class | Initial delivery | Updated delivery |
| --- | --- | --- |
| `grass` | LUH2 shares of primary nonforest, secondary nonforest, and pasture plus rangeland | Natural grassland, split using LUH2 primary and secondary nonforest shares |
| `grazed_pasture` | Included in `grass` | PREDICTS pasture |
| `fors` | LUH2 primary and secondary forest shares | Natural forest, split using LUH2 primary and secondary forest shares |
| `managed_forest` | Included in `fors` | PREDICTS plantation as a proxy for managed forest |
| `pdr`, `wht`, `gro`, `v_f`, `osd`, `c_b`, `pfb`, `ocr`, `bio` | PREDICTS cropland | PREDICTS cropland |
| `other` | Counted in modeled land area, unscored | Counted in modeled land area, unscored |

Mixture shares use 2010 LUH2 area. Missing local mixtures use the surrounding
3×3 cells, then the AEZ, then the modeled domain. The initial delivery has
sensitivity alternatives that set all forest to secondary vegetation or all
grass to pasture. [MIT IGSM–Demeter land-use definitions](https://agupubs.onlinelibrary.wiley.com/doi/10.1029/2026MS005896) ·
[LUH2 land-use states](https://doi.org/10.5194/gmd-13-5425-2020)

- **Coverage.** Water is outside the modeled land denominator. `other`
  contributes to modeled land and is unscored. A class with a missing
  abundance or similarity response makes that cell–taxon BII unavailable.
  The raw components retain their individual availability. The tables
  report modeled, classified and scored area, and use scored area for all
  three means. The grid lookup assigns one AEZ and one country per cell using
  the center or greatest area of overlap. Continents use Natural Earth’s
  country labels. Unassigned area remains visible in the summaries.
- **Coefficient modes.** The taxon-specific AEZ mode uses the saved
  eight-study table, and the global taxon mode uses the six saved global
  responses. The pooled AEZ mode fits each component with land-use-by-AEZ
  and land-use-by-climate-group terms on the respective saved model frames.
  It selects estimable responses per component using at least eight
  same-study comparisons, then falls back to climate group or the saved
  pooled global response. The `selected_responses.csv` files record the
  scope and which similarity responses were capped.
- **BII.** Normalize the scored pressure-class fractions within each cell.
  For each taxon, compute relative abundance and relative similarity as two
  weighted sums and multiply them. Every similarity response is capped at
  one. Abundance and BII are uncapped. The six-taxon headline is the mean
  of the six taxon BII scores on their common footprint. The corresponding
  headline components are descriptive means. The pooled model has its own
  single BII series.
- **Transition responses.** `transition_effects.csv` gives the destination
  minus source response for abundance and similarity for each ordered
  PREDICTS class pair. Forest and grass have cell-specific effective
  responses under the baseline crosswalk. BII changes use differences
  between scored snapshots. A flow file can contain several conversions in
  one cell and does not supply separate ecological recovery rates.
- **Forest history.** The optional profile estimates the opening
  candidate-primary share using modeled LUH2 primary forest from 1990 to 2010.
  It starts forest with missing evidence as secondary, allocates clearing
  proportionally to the opening forest mixture and treats new forest as
  secondary. Per-cell clearing ledgers, regional flows and stock tables are
  under `forest/`. Use `run --primary-forest-seed path.csv` with the forest
  history profile to override modeled shares with a 2010 baseline. The file
  must have unique `cell_id` rows and `primary_share` values in [0, 1],
  expressed as a share of the cell’s forest area. Cells outside its
  documented coverage can be omitted and use the LUH2 proxy. Use a separate
  `--output` root to compare multiple seeds.

## Output layout

| Output | Contents |
| --- | --- |
| `audit/` | Scenario inventory, stock area and stock–flow discrepancies by class, and binary gross flows by EPPA region and class pair |
| `grid_lookup.csv` | Cell ID, coordinates, area, AEZ, country, continent, EPPA region, LUH2 mixtures and assignment methods |
| `conceptual_workflow/` | Versions of the joint PREDICTS and EPPA–Demeter workflow figures |
| `<mode>/coefficients/` | Responses used by the projection and directional component changes |
| `<mode>/scores/<scenario>.nc` | Year × taxon × cell abundance, similarity, BII and scored area, with mapped pressure fractions, geography and modeled area |
| `<mode>/tables/` | Global, continent and AEZ summaries, plus crosswalk sensitivities for the initial baseline |
| `<mode>/maps/<scenario>/<year>.tif` | WGS84 BII ratios on the Demeter grid. Bands are named by taxon or the headline |
| `<mode>/figures/` | Nine-year map series for each scenario, global trajectories and a 2050 regional comparison |
| `verification.csv` | Reaggregation, component, coverage and raster verification for every mode, run and year |

CSV BII values are ratios to minimally used primary vegetation. Multiply by 100
for percentages. Columns ending in `_pp` or containing `_pp_` are already in
percentage points. The stable `cell_id` is zero-based
`row * 720 + column` on the north-to-south Demeter grid. In xarray, use
`dataset.set_index(cell="cell_id")` to select by that ID. Use the NetCDF
or `export` products for cell-level component values and the tables for area
denominators. Source coefficients and the LUH2 and boundary inputs are read
from the repository paths specified in the Python modules.

Run the focused tests with
`PYTHONPATH` can point to a temporary directory with `eppa_demeter_bii` symlinked to `02_eppa_demeter_bii/code`. Then run `python -m pytest -q 02_eppa_demeter_bii/code/tests`.

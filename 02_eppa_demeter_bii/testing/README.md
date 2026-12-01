# Demeter vegetation transitions and BII

Run one modified Demeter product, several scenario folders, or a complete delivery through the same 2010 LUH2 baseline and PREDICTS scoring procedure. Each scenario starts from its own opening map. The cell outputs retain primary and secondary forest and grassland separately, their combined PREDICTS classes, and the transitions used to calculate BII.

## Run a new delivery

Run these commands from the repository root. The repository virtual environment has the required packages. For a fresh environment, install `02_eppa_demeter_bii/testing/requirements.txt` with a Python 3.14 interpreter. The workflow reads the project's existing AEZ boundaries and fitted PREDICTS coefficient tables.

```sh
# Run the 17 updated scenarios with the Global base case, one at a time.
.venv/bin/python -m 02_eppa_demeter_bii.testing run 00_land_allocation/updated_Demeter_runs

# Supply one scenario or several, in the order you want them processed.
.venv/bin/python -m 02_eppa_demeter_bii.testing run /path/to/scenario_A /path/to/scenario_B

# Add the two other coefficient modes for the same delivery.
for mode in aez-pooled global-taxon; do
  .venv/bin/python -m 02_eppa_demeter_bii.testing run --coefficients "$mode" 00_land_allocation/updated_Demeter_runs
done

# Verify the three modes and write the scenario comparison.
.venv/bin/python -m 02_eppa_demeter_bii.testing.verify \
  02_eppa_demeter_bii/testing/output/{global-pooled,aez-pooled,global-taxon}/lnd_area_proj_*/* \
  --summary 02_eppa_demeter_bii/testing/output/scenario_comparison.csv
```

Results are published per completed scenario under `testing/output/<coefficient-mode>/<scenario>/<run-id>/`. Each ID incorporates the input paths and SHA-256 digests, class mapping, calculation settings, projection code and dependency versions. A changed product with the same scenario name gets a separate result. Repeating a completed run reuses it. If a batch stops, fix the affected input and repeat the command. Use `--output PATH` to write under `PATH/<scenario>/<run-id>/`. Historical runs retain their recorded coefficient mode. The earlier `aez-taxon` results are superseded and excluded from current comparison exports.

### The three coefficient modes

| Mode | PREDICTS fit used for the land-use responses | Sets per transition |
| --- | --- | ---: |
| Global, `global-pooled` (default) | All eligible observations worldwide, pooling taxa | 1 |
| AEZ-specific, `aez-pooled` | Taxa pooled. For each of the 18 AEZs, select the finest supported geographic estimate | 18 |
| Global taxon-specific, `global-taxon` | A worldwide land-use response for each of amphibians, birds, invertebrates, mammals, plants and reptiles | 6 |

The models estimate relative abundance and compositional similarity for each land-use class. For a conversion, the workflow subtracts the source response from the destination response for each component. Five scored classes give 20 directional changes per coefficient set. The exported transition matrix also includes five identity rows per set for completeness. The six-taxon mean in the global taxon-specific output is a summary of the six BII scores.

For each AEZ, class and component, the pooled AEZ fitter first selects the local response when it is estimable and supported by at least eight distinct comparison studies. Otherwise it applies the same check to that zone's climate group (tropical, temperate or boreal), then uses the pooled global response if available. A missing global estimate leaves the component unavailable. The primary reference is fixed at one. Climate-group fits serve exclusively as fallbacks within this mode. Cells outside the 18 mapped zones use the pooled global response, recorded as `global_unassigned`. This accounts for the additional `Unassigned` rows in the exports.

Across the 18 zones and four scored nonreference classes, the current table contains 144 component responses. Of those, 31 came from a local AEZ fit, 77 from climate-group fits and 36 from the pooled global fit. `selected_responses.csv` identifies the source in `scope`, alongside the zone, climate group and support counts. The counts describe the coefficient table and carry no land-area weighting. [AEZ selection rule](../../01_predicts_modeling/run_aez_pooled_coefficients.R) · [AEZ coefficient sources](output/aez-pooled/lnd_area_proj_00_BAU/c55dac0c1fd93c10/selected_responses.csv)

`--predicts-output` selects an alternative export with the same layout. All modes retain the project's cap of one on relative compositional similarity.

### Where to start reading the code

Open `project()` in [code/workflow.py](code/workflow.py) first. It initializes one scenario from its 2010 map, then advances through the intervals, calculates BII and saves each year. The same file contains `main()`, which handles command options, and `run_product()`, which gives each scenario version its own output directory.

All calculation, input, output and verification logic lives in `testing/code/`. The top-level `__main__.py` and `verify.py` forward the two commands above, and `__init__.py` marks the Python package. `input/` holds the LUH2 extract, `output/` holds results, and `tests/` contains small examples with known answers. The workflow also uses the parent project's Demeter reader, PREDICTS scorer and area-weighted summary functions. Their files are linked below.

### Input contract

Each scenario folder contains `spatial_landcover_netcdf/*.nc` and `transition_tabular/lc_transitions_YYYY_*.dat`. Snapshot filenames end in a four-digit year. The scenario identifier comes from the NetCDF `scenario_name` attribute. Records in a binary file describe the interval **ending** in its filename year. The 2010 snapshot already includes all prior conversions and initializes the calculation.

The reader supports the delivered WGS84 half-degree grid, north-to-south latitude, west-to-east longitude, whole-cell area fractions, `water`, `region_id` and `basin_id`. It checks the grid, masks, area closure, transition endpoints, year and scenario identifiers, and geography. A scenario can have any closing year on its interval sequence. The default interval is five years. Set `--step 1` for annual snapshots. The regional and basin cell assignments must be aligned across years within a product.

The modified delivery must identify natural forest, natural grassland, managed forest and grazed pasture separately. The older delivery combines natural and managed uses and would require an additional allocation assumption. For renamed classes or new crop types, pass `--class-map my_classes.toml`. Entries extend or override the supplied crosswalk using the NetCDF class labels (`long_name` when present). Binary endpoints use the same labels. Unknown labels stop the run. For example,

```toml
[classes]
natural_trees = "forest"
natural_grass = "grassland"
commercial_timber = "plantation"
grazing = "pasture"
sorghum = "cropland"
other_land = "other"
```

For deliveries containing only snapshots, add `--snapshots-only`. This estimates the minimum transfers between mapped uses implied by each pair of snapshots. Clearing and regrowth that cancel within an interval are unobservable in this mode. The default run requires a gross transition file for each interval.

## The 2010 overlap

The local historical source is `archive/bii_hansen/input/luh2/raw/luh2_v2h_states_850-2015.nc`. The testing input contains a 1.7 MB extract with the 2010 `primf`, `secdf`, `primn` and `secdn` layers, their coordinates, and the SHA-256 of the source file. The archive path is also used by other project workflows. The attachment ended before specifying a relocation destination, so the extract lives in `testing/input/`. The University of Maryland distributes the historical baseline as LUH2 v2h. [Release and download page](https://luh.umd.edu/data.shtml) · [Historical states NetCDF](https://luh.umd.edu/LUH2/LUH2_v2h/states.nc)

```sh
.venv/bin/python -m 02_eppa_demeter_bii.testing prepare-luh2
# For a downloaded copy
.venv/bin/python -m 02_eppa_demeter_bii.testing prepare-luh2 --source /path/to/states.nc
```

`run` prefers the extract, then the archived historical file. `--luh2 PATH` selects either explicitly. Only 2010 is read for the allocation. The calculations use the LUH2 definition of whole-cell state fractions. [LUH2 v2h documentation](https://luh.umd.edu/LUH2/LUH2_v2h_README.pdf)

Four quarter-degree LUH2 cells nest inside each half-degree Demeter cell. For forest, the primary share is the sum of `subcell_area × primf` divided by the sum of `subcell_area × (primf + secdf)`. Grassland uses the analogous `primn` and `secdn` ratio. LUH2 nonforested natural vegetation serves as the grassland proxy. The calculation scales the ratios to the actual natural forest and grassland areas in each scenario's Demeter map. A half-degree tile can contain both labels. Their precise locations within the tile are unresolved.

For a zero local denominator, the workflow pools the corresponding LUH2 areas across the surrounding 3 × 3 Demeter cells, then the agro-ecological zone (AEZ), then the modeled land domain. A regional product with no matching LUH2 evidence throughout its domain can borrow the global mixture after the neighborhood check. `forest_seed_source` and `grassland_seed_source` record the source in every cell. In the updated BAU opening map, direct overlap supplied the split on 69.6% of natural forest area and 78.8% of natural grassland area. The remaining area used these fallback estimates. LUH2 pasture, rangeland, secondary age and harvest do not enter either ratio.

## How the labels and scores evolve

| Demeter area | PREDICTS treatment |
| --- | --- |
| Surviving primary natural forest + grassland | Minimally used primary vegetation (`primary_minimal`) |
| Secondary natural forest + grassland, including new entries | Secondary vegetation |
| Managed forest | Plantation |
| Grazed pasture | Pasture |
| Crop types, including bioenergy | Cropland |
| Other land and water | Excluded from the BII denominator. Other land remains in modeled land area. |

### Follow one scenario through the functions

1. **Read the delivery.** `discover()` finds the yearly maps and pairs each later map with its ending-year transition file. A map says how much of each land use is present. A transition says how much moved from one use to another during an interval. `read_stock()` checks the grid, land and water fractions. `group_stock()` uses the crosswalk to put the raw crop types into one cropland group while keeping natural forest, grassland, managed forest and pasture separate. [Input discovery](code/inputs.py) · [Shared map reader](../code/inputs.py) · [Land-use grouping](code/transitions.py)
2. **Set the opening labels.** `seed_areas()` adds up the LUH2 areas described above. `opening_seed()` turns them into a primary share for forest and a separate primary share for grassland. `project()` multiplies each share by the corresponding Demeter stock. If a cell has 40 km² of forest and its LUH2 forest mix is 75% primary, it opens with 30 km² of primary forest and 10 km² of secondary forest. The cells can carry both labels. Each new scenario performs this step with its own opening map. [Baseline functions](code/inputs.py) · [Scenario loop](code/workflow.py)
3. **Account for the changes between maps.** `reported_flows()` reads the gross transfers. A cell can both clear forest and grow new forest during the same interval, even when both maps show the same total forest. For Kanishka's delivery it divides the binary areas by the project calibration of 0.995501558 to obtain map km². `reconcile()` then compares the reported net change with the actual change in each cell and land use. If a loss is still unexplained, it assigns that loss to the classes with unexplained gains, in proportion to those gains. For example, an unaccounted loss of 10 km² and gains of 6 km² of crop and 4 km² of pasture imply two additional transfers. Multiple source and destination classes make the pairing uncertain. The workflow records every such pairing as inferred. A small water adjustment absorbs map rounding. Use `--strict` to reject residuals above the tolerance or `--area-scale 1` for binaries on the map area basis. [Transition accounting](code/transitions.py)
4. **Carry forward the surviving primary area.** `advance()` assigns outgoing forest and grassland to their opening primary and secondary shares. The default is proportional clearing within each source use. The `secondary-first` option draws down its secondary area first. If outflow exceeds the opening stock, the excess can pass through land that entered during the interval. `tagged_flows()` marks new entries into either natural class as secondary, including forest-to-grassland and grassland-to-forest conversions. For example, if 10 km² leaves a forest that is 60% primary and 10 km² grows back, forest area holds steady, but the cell loses 6 km² of primary forest under proportional clearing. The next interval starts with this updated split. [Clearing and regrowth](code/transitions.py)
5. **Calculate the cell's BII.** `pressure_stock()` adds primary forest to primary grassland and does the same for secondary vegetation. `Scorer.score()` weights each occupied class by its share of the cell's classified land. For the pooled group or each modeled taxon it computes two averages using the fitted PREDICTS responses. One describes relative abundance, the other describes how similar the community is to the primary-vegetation reference. Multiplying those averages gives cell BII. Other land and water receive no weight. A cell with no classified area has missing BII. A missing response for an occupied class also makes the affected taxon's BII unavailable. [Pressure classes](code/transitions.py) · [Shared PREDICTS scorer](../code/coefficients.py)
6. **Explain the change and check the result.** For each conversion, the change in a component's weighted total equals its fraction of the whole cell multiplied by the difference between the destination and source responses. `weighted_change()` sums the equivalent signed changes by class, separately for reported and inferred flows. `write_flows()` saves the individual transfers. `write_stock()` saves the closing stocks and scores. The scenario loop checks that the tagged transfers reproduce the closing pressure fractions. The global summary weights each cell's BII by its scored km². The separate `verify()` command reopens the files and checks the saved ledger, weighted components, cell scores and global means. [Flow accounting](code/transitions.py) · [Output writers](code/outputs.py) · [Verification](code/verify.py)

### One real cell from the BAU run

Cell **97801** at 22.25° N, 120.75° E illustrates the calculation from 2010 to 2015. Its opening map and local LUH2 mix gave 1,494.80 km² of primary forest and 456.84 km² of secondary forest, so its forest was 76.59% primary. Demeter reported 1,512.82 km² of forest converted to cropland. On the default clearing rule the ledger assigned 1,158.70 km² of that transfer to primary forest and 354.12 km² to secondary forest. Additional inferred transfers in this cell totaled less than 0.001 km².

| Land use scored by PREDICTS | 2010 area (km²) | 2015 area (km²) |
| --- | ---: | ---: |
| Primary vegetation | 1,494.80 | 336.10 |
| Secondary vegetation | 456.84 | 102.72 |
| Plantation | 745.45 | 745.45 |
| Cropland | 115.45 | 1,628.26 |

Under the Global base case, cropland has a relative abundance response of 0.7622 and a compositional similarity response of 0.4388. By 2015 it occupied 57.89% of the cell’s classified land. After weighting the four occupied classes, relative abundance was 0.8089 and similarity was 0.5830. Their product gives a pooled cell BII of **0.4715**, down from **0.7999** in 2010. [Cell scores](output/global-pooled/lnd_area_proj_00_BAU/88447ec37fa295a4/cells.nc) · [Transition ledger](output/global-pooled/lnd_area_proj_00_BAU/88447ec37fa295a4/transitions.nc) · [Fitted responses](output/global-pooled/lnd_area_proj_00_BAU/88447ec37fa295a4/selected_responses.csv)

## Read the outputs

| File | Contents |
| --- | --- |
| `cells.nc` | Year, cell ID, coordinates, area and AEZ. Four natural vegetation stocks and all pressure fractions are shares of the whole cell. Abundance, composition, BII, scored area and the reported/inferred component numerator changes are indexed by year, taxon and cell. The 2010 change fields have no opening interval. |
| `transitions.nc` | Sparse records with interval end year, stable cell ID, reported/inferred origin, mapped physical and pressure endpoints, and map km². Categorical variables carry NetCDF `flag_values` and `flag_meanings`. |
| `global_bii.csv` | Scored-area-weighted BII, component values, coverage and change in percentage points since 2010 by taxon and year. |
| `interval_audit.csv` | Reported and inferred map km², largest stock-flow discrepancy, affected cells, excess natural outflow and maximum remaining pressure fraction error. |
| `selected_responses.csv`, `transition_effects.csv` | The five scored PREDICTS classes and every ordered scored class pair, by coefficient geography and taxon. |
| `manifest.json` | Source and code checksums, crosswalk, scenario, years, coefficient mode, clearing rule, area calibration and software versions. |

The verification command rereads each ledger, reconstructs pressure stocks and surviving primary area, checks component changes, and recomputes cell components and global BII from the saved responses and area weights. Run the regression cases with `.venv/bin/python -m pytest -p no:cacheprovider -q 02_eppa_demeter_bii/testing/tests`. They cover matched gross losses and gains with zero net change, natural-to-natural conversion, differing grid resolution, unscored cells, imputation, clearing order, snapshot-only inference, missing stock-flow changes, class remapping, repeated runs and changed inputs.

## Results from the updated delivery

The comparison covers 17 scenarios, nine snapshots and all three coefficient modes. Its `coefficient_mode` and `taxon` columns identify each series. The clearing rules and land transfers are common to the three modes. In all 136 five-year scenario intervals at least one cell/class discrepancy exceeded 0.01 km² between the reported flows and the snapshot change. [Scenario comparison](output/scenario_comparison.csv)

For BAU, 2010–2015 contained 1.13 million km² of reported transitions and 2.45 million km² of additional inferred transfers on the map area basis. The audited pair allocations are uncertain wherever these supplemental transfers are needed. [BAU interval audit](output/global-pooled/lnd_area_proj_00_BAU/88447ec37fa295a4/interval_audit.csv)

| BAU clearing assumption | 2010 global BII | 2050 global BII | Change in percentage points | Loss of opening primary vegetation |
| --- | ---: | ---: | ---: | ---: |
| Proportional | 72.514% | 71.959% | −0.555 | 979,275 km² |
| Secondary first | 72.514% | 72.039% | −0.475 | 501,766 km² |

These are scored-area-weighted BII values from the pooled Global base case. The secondary-first sensitivity can be reproduced with the following command. [Proportional trajectory](output/global-pooled/lnd_area_proj_00_BAU/88447ec37fa295a4/global_bii.csv) · [Secondary-first trajectory](output/secondary_first/global-pooled/lnd_area_proj_00_BAU/77c28f601469af6e/global_bii.csv)

```sh
.venv/bin/python -m 02_eppa_demeter_bii.testing run --clearing secondary-first \
  --output 02_eppa_demeter_bii/testing/output/secondary_first/global-pooled \
  00_land_allocation/updated_Demeter_runs/lnd_area_proj_00*
```

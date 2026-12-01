# PREDICTS modeling

The current release uses the three GTAP climate bands and the balanced Bray–Curtis calculation in the De Palma tutorial. Default runs write to `output/15_balanced_bray_curtis` and cache
prepared data and models under `tmp/balanced_bray_curtis`. The [modeling report](output/15_balanced_bray_curtis/report.md) gives results and reproduction commands.

This folder builds and evaluates the PREDICTS abundance and compositional
similarity models. The LUH2 runs are model comparisons and sensitivity
checks. The [EPPA–Demeter BII workflow](../02_eppa_demeter_bii/README.md)
consumes the exported coefficients. See the [folder audit](AUDIT.md) for
the retained inputs, model files and assessment outputs.

For the four full-tile **2015 BII tables** (global, taxon-specific global,
continent and AEZ), run `Rscript 01_predicts_modeling/run_2015_bii_tables.R` from the
repository root. The uncapped sensitivity tables are in `output/15_balanced_bray_curtis/08_2015_bii_tables/`. The projection results use the composition cap and are in `output/15_balanced_bray_curtis/09_2015_bii_composition_capped/`. The report documents the separate global taxon-interaction model
used for taxon-specific rows and the full numerical projection convention.

For the **composition-coefficient cap sensitivity test**, run
`Rscript 01_predicts_modeling/run_composition_cap_test.R`. This reruns the same 2015
full-tile calculation with only composition response ratios changed to
`min(ratio, 1)` before projection. Abundance and final BII remain uncapped.
It verifies the uncapped reconstruction against the original tile cache and
all four original tables, which are kept intact. New outputs are siblings:

- `output/15_balanced_bray_curtis/09_2015_bii_composition_capped/`: global, taxon, continent and AEZ
  BII, coefficient-cap audit, affected tile/area summaries and validation.
- `output/15_balanced_bray_curtis/delta/`: capped minus original for all four layouts (negative means
  capped BII is lower), on both the
  0–1 scale (`_delta.csv`) and percentage-point scale (`_delta_pp.csv`), plus
  a global original/capped comparison with signed relative changes.
- `output/15_balanced_bray_curtis/10_aez_r2_tables/`: full-precision CSV, copyable TSV, HTML/Markdown
  reports and Excel tables for all 18 AEZs. Within-AEZ SSE R² values are copied
  directly from the existing full-data fit diagnostics, for fixed-only and
  fixed-plus-random predictions of abundance and composition. Missing fits
  remain unavailable. Separate tabs also cover the global taxon and
  climate-group models. These are in-sample diagnostics, not projection
  validation or whole-model Nakagawa R².

After the sensitivity run, create reports and R² tables with
`python3 01_predicts_modeling/code/create_cap_and_r2_tables.py`. Each folder includes
`report.html`, `report.md` and a formatted `.xlsx` workbook. To rebuild the
workbooks, use the bundled Node runtime returned by
`load_workspace_dependencies`, link its `node_modules` directory into
`01_predicts_modeling/tmp/balanced_bray_curtis/composition_cap_test/node_modules`, and run that runtime on
`01_predicts_modeling/code/create_cap_and_r2_workbooks.mjs`. The workbook builder
verifies every displayed numerical value against the CSV calculations and
renders all worksheets. Original and capped BII inputs remain visible beneath
each detailed delta table, with formula-based differences in percentage points.

For residual diagnostics, AIC/BIC and R² interpretation, and AEZ/continent/taxon
BII comparisons of global, eight-study and five-study coefficients for 2015 and
2030, see the [fit and BII comparison report](output/15_balanced_bray_curtis/07_fit_and_bii_comparison/report.md).

The earlier Hansen/OV BII implementation and its inputs are preserved in [the archive](../archive/bii_hansen/README.md).

Run the complete analysis from the repository root:

```sh
R_LIBS_USER="$PWD/01_predicts_modeling/.Rlib" Rscript 01_predicts_modeling/run_workflow.R
```

The workflow follows the land-use-only structure demonstrated in the [De Palma BII tutorial](https://adrianadepalma.github.io/BII_tutorial/) and the related [PREDICTS projection study](https://www.nature.com/articles/s41598-021-98811-1):

1. It filters PREDICTS abundance records with adequate metadata, excludes fungi before site aggregation or comparison pairing, and makes site-level total abundance from effort-corrected measurements. It assigns sites to AEZ polygons and removes unmatched sites before calculating each study's maximum and scaling site totals. Studies with no positive site total remaining after AEZ exclusions are removed. A biome entry is not required; geographic assignment uses site coordinates and AEZ polygons.
2. It retains every usable, AEZ-assigned site for the abundance model. It builds compositional pairs only for studies with constant effort, more than one species, and a minimally used primary-vegetation reference site. Land-use contrast is used to assess AEZ coefficient support, not to discard otherwise usable abundance observations; studies which span AEZs remain intact.
3. It assigns each retained site to one of 18 AEZs and to its GTAP climate band: tropical (AEZ1–6), temperate (AEZ7–12), or boreal (AEZ13–18). [GTAP definitions, Table 2](https://ageconsearch.umn.edu/record/283423/files/25.pdf#page=17)
4. It constructs within-study compositional pairs from primary-minimal reference sites to each target site, only where within-study sampling effort is constant. It uses the tutorial's balanced Bray–Curtis similarity and the project's adjusted logit for modeling.
5. For each component it fits three mixed models with `lme4`. All include land-use-by-taxon interactions and component-specific random intercepts. The two geographic models also include interactions between land use and detailed AEZ or GTAP climate group. The composition model includes log geographic distance.
6. It predicts the abundance and composition components separately with random effects omitted, normalizes each to primary-minimal vegetation, and selects an AEZ coefficient only when that component has comparisons from at least eight distinct Studies (pooled across taxa). When detailed AEZ support falls below eight studies, the workflow applies the same threshold to the climate group and then to global support. The table retains taxon-specific support counts so extrapolation is visible.
7. It caps relative similarity coefficients at 1, projects separate abundance and composition responses to LUH2 2015 and LUH2 SSP2-4.5 2030 fractions, then multiplies the two component sums within each taxon and grid cell. The headline map uses the equal-weight mean of taxon-specific BII.

Fungal exclusion applies to individual records, including fungal observations in mixed-taxon studies whose site summaries are labelled Plants. The corrected release incorporates the existing preprocessing correction, which changes standardized abundance at 32 sites in three studies. The full workflow rebuilds preprocessing, model fits, coefficients and projections. The 2015 table and sensitivity scripts consume the saved estimates for the selected release.

`output/15_balanced_bray_curtis/03_coefficients/by_aez/` contains advisor-facing abundance and compositional-similarity coefficient tables plus complete-conversion transition multipliers for every AEZ. `output/15_balanced_bray_curtis/04_luh2_projection/` contains area-weighted global/continent tables, GeoTIFFs, and PNG maps.

The configurable scientific choices live in `code/01_config.R`: support threshold, included taxonomic groups, adjusted-logit constant, comparison-pair cap, reference geographic distance, broad-AEZ mapping, and taxon aggregation rule. These should be part of sensitivity analysis rather than treated as fixed facts.

Taxon-specific BII is supported: the workflow produces a BII surface and regional/global summary for each included broad taxon. It is not a direct species-weighted global BII. The combined output uses equal broad-taxon weights so that the much denser invertebrate and plant observations do not automatically dominate it; change that rule only deliberately and report it.

Run `Rscript 01_predicts_modeling/run_aez_pooled_coefficients.R` to rebuild
the eight-study AEZ coefficients that pool taxa. This uses the saved model
cohort and writes the selected responses and diagnostics to
`output/15_balanced_bray_curtis/13_aez_pooled_coefficients/`. An optional positional argument
selects a different output directory for a comparison fit.

The separate [meeting follow-up](output/15_balanced_bray_curtis/06_meeting_followup/report.md) adds CI histograms, five/eight-study sensitivity, pooled global coefficients, controlled LUH2 2015 comparisons, literature benchmarks, and a tropical/non-tropical assessment. Its [report](output/15_balanced_bray_curtis/06_meeting_followup/report.html) documents nonestimable urban/taxon combinations and compares tropical against combined temperate and boreal responses. It preserves the production model and projection outputs.

The [held-out validation workstream](validation/README.md) refits pooled
global, pooled AEZ and global taxon models on publication-grouped folds and
compares their predictions against held-out PREDICTS observations.

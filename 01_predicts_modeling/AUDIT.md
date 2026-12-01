# PREDICTS modeling folder audit

The modeling folder holds the PREDICTS data preparation, fitted abundance and
compositional-similarity models, coefficient exports, and materials used to
evaluate them. The [EPPA–Demeter workflow](../02_eppa_demeter_bii/README.md)
holds the delivered scenarios, converter, Python projection code, results,
and all versions of the joint conceptual workflow figure. It reads the
coefficient exports from this folder.

## Retained modeling materials

| Location | Reason to keep |
| --- | --- |
| `run_*.R` and `code/` | Entry points, PREDICTS preparation, model fitting, coefficient selection, assessment scripts and report builders |
| `input/literature/` | Source metadata and schema for the published comparison data |
| `.Rlib/` and `.gitignore` | Local R environment and rules for generated artifacts |
| `predicts_bii_methods_sections.md` | Methods text describing the models and assessment |
| `tmp/balanced_bray_curtis*/*.rds` | Prepared sites, composition data and pairs, and the saved model bundle used by the coefficient and diagnostic scripts |
| `tmp/balanced_bray_curtis/fit_and_bii_comparison/` and `tmp/balanced_bray_curtis*/meeting_followup/` | Null-model, inference and projection caches used by the comparison and 2015 sensitivity workflows |
| `tmp/balanced_bray_curtis/luh2_context/` | Reusable AEZ and continent grids for LUH2 model assessment |
| `tmp/preprocessing_aez_scaling_check/` | The preprocessing comparison and its validated site table, which the sampling-coverage script reads |
| `tmp/balanced_bray_curtis/composition_cap_test/` and `tmp/sampling_coverage/` | Workbook and figure validation evidence, with the workbook runtime link |

The PREDICTS source data and shared spatial layers are read from
`00_biodiversity_data/` and `00_spatial_data/` at the repository root.
The model-assessment scripts read LUH2 inputs under `archive/bii_hansen/`.

## Retained outputs

The six-group results are in `output/15_balanced_bray_curtis/`. Sampling coverage is in `output/11_sampling_coverage/`.

| Output | Role |
| --- | --- |
| `01_data` | Preparation, site, taxon coverage and study eligibility audits |
| `02_models` | Model diagnostics, fixed effects and geographic support counts |
| `03_coefficients` | Selected and candidate response coefficients and per-AEZ exports |
| `04_luh2_projection` | Reference projection for checking modeled responses |
| `05_uncertainty` | Study-clustered inference, checks and readable uncertainty exports |
| `06_meeting_followup` | Coefficient inference, global pooled responses, and five-study and eight-study comparisons |
| `07_fit_and_bii_comparison` | Fit diagnostics, visualizations and model comparisons |
| `08_2015_bii_tables` | Reference 2015 model and geography comparisons |
| `09_2015_bii_composition_capped` and `delta` | Composition-cap sensitivity and differences from the uncapped calculation |
| `10_aez_r2_tables` | Geographic fit summaries |
| `11_sampling_coverage` | Supporting sample sizes and geographic coverage |
| `13_aez_pooled_coefficients` | Eight-study pooled AEZ response export and fit diagnostics |

## Archived working files

The [working-file archive](../archive/predicts_modeling_working_files/README.md)
contains the fungal-filter audit, including the site-level abundance changes, and the interactive R history.

## Projection verification

The six-group EPPA–Demeter results cover 17 scenarios, nine years and four coefficient specifications for each of three crosswalks. [Modeling results](output/15_balanced_bray_curtis/report.md)

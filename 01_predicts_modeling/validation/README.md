# Held-out validation of PREDICTS land-use responses

Run from the repository root:

```sh
Rscript --vanilla 01_predicts_modeling/run_heldout_validation.R
Rscript --vanilla 01_predicts_modeling/validation/check_results.R
python 01_predicts_modeling/validation/plot_results.py
python 01_predicts_modeling/validation/plot_results.py --projection-cap
```

The runner accepts an optional output directory and a worker count, in that
order. The default output is `01_predicts_modeling/output/15_balanced_bray_curtis/14_heldout_validation`
and the default is one worker. Two parallel workers were used for the reported
run. This workstream reads the corrected, rebuilt site and pair inputs and
refits all coefficients within folds. [Current results](../output/15_balanced_bray_curtis/report.md)

## Which observations predict which results?

- Five folds share one split across abundance and composition. All sites and
  pairs from a study stay together with other studies sharing its PREDICTS
  `Source_ID`. Source IDs with a shared known DOI also stay together.
  Assignment uses seed 42 and balances source counts, abundance site counts,
  composition study counts and square-root composition pair counts by source.
  The square root limits the influence of studies with exceptionally many
  pairs on fold assignment. The fits still use the original training rows.
- For every fold and component, refit the global pooled, global taxon-specific,
  pooled AEZ-group and pooled AEZ models to the training studies. The response
  transformations, random effects and composition distance term follow the
  original model specifications. Predictions for the held-out studies use
  fixed effects.
- The operational geographic test selects direct AEZ responses where the
  training fold has at least eight studies and the target and reference are
  estimable. It then tries the existing AEZ-group fallback at eight studies,
  followed by global pooled. The direct AEZ comparison restricts the same
  pooled-global baseline to cases where direct AEZ was selected. The taxon
  comparison uses the common estimable footprint and reports its coverage.

## What counts as accuracy?

The observed unit is a reference-to-target land-use contrast within a held-out
study, AEZ and broad taxon. The pooled and taxon-specific models are evaluated
on the same observations in each comparison. For abundance, average across
sites within each class. For composition, keep pairs whose endpoints share an
AEZ and broad taxon, average similarities per target site, then average those
site means. The similarity reference uses primary-to-primary pairs excluding
self-comparisons. The predicted similarity contrast uses the observed
pair distances, so validation is conditional on those distances. The
primary comparison evaluates uncapped model predictions. A second comparison caps each predicted relative
similarity at 1 while retaining the observed field responses. Both use observed
distances. The zero-distance reference applies to the projections.

The scored quantity is the target mean divided by the sum of the target and
primary means. Equality scores 0.5 and a half-sized target scores one-third.
The transformation preserves the ordering of target-to-reference ratios
and keeps one-sided zeros usable without giving tiny reference means
unbounded weight. Cases with both means zero have no defined ratio.
Compute mean absolute error (MAE) within each study first, then average the
study MAEs. Report paired changes from global pooled on the same footprint.
Publication-group bootstrap intervals resample the out-of-fold errors and
capture uncertainty across source groups conditional on the fitted folds.
The report also provides study-weighted RMSE.

The results apply to land-use contrasts represented in PREDICTS. Assessing
parcel BII and scenario-year changes against observations would require
independent field measurements at those spatial and temporal scales. For a
related source-held-out design, see
[Nyström et al. (2026)](https://www.nature.com/articles/s41559-026-03205-z).

## Outputs

- `folds.csv` records the study-to-source and fold assignments.
- `heldout_contrasts.csv` contains observed and predicted target and primary
  means, bounded contrasts and training-fold geographic support.
- `heldout_class_means.csv` contains the observations and predictions by
  study, AEZ, taxon and land use before joining to the primary class.
- `performance.csv` contains paired comparisons for all classes,
  Demeter's three non-reference classes, individual classes, individual taxa
  in the projected classes, and folds.
- `performance_projection_cap.csv` reports the same comparisons after capping
  predicted relative similarity at 1.
- `nonprimary_transition_performance.csv` compares the two global models for
  pairs of non-primary classes co-observed in a held-out study, AEZ and taxon.
  For abundance, such a study can contribute even without primary sites. For
  composition, the two classes are compared using their respective similarity
  to same-stratum primary reference sites. The class order is a convention
  for the comparison. The observations represent sites under different uses.
- `geographic_selection.csv` and `fit_diagnostics.csv` record geographic
  fallback and the status of each fit.

# PREDICTS-BioTIME workflow

Run the numbered stages in order:

```sh
Rscript ov/predicts_biotime/01_biodiversity_data_integration/run_integration.R
Rscript ov/predicts_biotime/02_ov_calculation/run_ov_calculation.R
Rscript ov/predicts_biotime/03_cluster/run_cluster.R
Rscript ov/predicts_biotime/04_deforestation_tile_tag/run_tag.R
Rscript ov/predicts_biotime/05_regression/run_regressions.R
```

Stage 01 combines the PREDICTS handoff from
`../predicts_only/01_data_preparation` with the separately processed BioTIME
data after DOI-overlap screening. It does not rerun PREDICTS preparation.

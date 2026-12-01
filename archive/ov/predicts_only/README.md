# PREDICTS-only workflow

Run the numbered stages in order:

```sh
Rscript ov/predicts_only/01_data_preparation/run_data_preparation.R
Rscript ov/predicts_only/02_ov_calculation/run_ov_calculation.R
Rscript ov/predicts_only/03_cluster/run_cluster.R
Rscript ov/predicts_only/04_deforestation_tile_tag/run_tag.R
Rscript ov/predicts_only/05_regression/run_regressions.R
```

The workflow reads raw PREDICTS downloads from `00_biodiversity_data/predicts`.
No BioTIME processing or cross-database integration is required.

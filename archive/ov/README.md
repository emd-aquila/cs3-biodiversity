# OV workflows

This directory is organized by analysis scope rather than by one shared,
interleaved pipeline.

- `data_exploration/`: standalone exploratory analyses; topics are intentionally
  unnumbered because they are not sequential production steps.
- `biotime_only/`: `01_data_cleaning`, `02_deforestation_matching`,
  `03_regression`, and `04_visualization`.
- `predicts_only/`: `01_data_preparation`, `02_ov_calculation`, `03_cluster`,
  `04_deforestation_tile_tag`, and `05_regression`.
- `predicts_biotime/`: `01_biodiversity_data_integration`,
  `02_ov_calculation`, `03_cluster`, `04_deforestation_tile_tag`, and
  `05_regression`.

Each numbered folder owns the code, outputs, and temporary files for its stage.
The combined workflow reads the prepared PREDICTS handoff from
`predicts_only/01_data_preparation`; its integration stage is therefore only
responsible for BioTIME processing, overlap screening, and the combined
handoff.

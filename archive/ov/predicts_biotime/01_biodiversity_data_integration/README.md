# Biodiversity Data Integration

This stage processes the already-prepared PREDICTS handoff together with raw
BioTIME source tables, then applies DOI-overlap screening to create the
combined database. Raw downloads are prepared first in `00_biodiversity_data`.

Run from the `01_biodiversity_data_integration` folder:

```sh
cd 01_biodiversity_data_integration
Rscript run_integration.R
```

Script sequence:

- `01_config.R`: shared paths, filters, raw data locations, and lookup-table
  locations.
- `04_process_biotime.R`: filters terrestrial abundance observations from
  2000-2024, rebuilds cached taxonomy assignments using GBIF, bird, and plant
  lookup tables, applies BioTIMEr gridding plus sample-event rarefaction, and
  writes BioTIME info products.
- `05_write_combined_outputs.R`: writes the DOI-screened combined OV-ready
  CSV and RDS handoff for `02_ov_calculation`. The PREDICTS handoff remains in
  `../../predicts_only/01_data_preparation`.

Folder roles:

- `../00_biodiversity_data/predicts/`: raw downloaded PREDICTS source files.
- `../00_biodiversity_data/biotime/`: raw downloaded BioTIME source files.
- `biotime_info/`: full filtered BioTIME data, metadata, and references as CSV
  and RDS, plus `biotime_filter_summary.csv`.
- `.tmp/`: internal diagnostics and taxonomy cache/resolution artifacts.
- `overlap_info/`: DOI-based PREDICTS/BioTIME overlap screen and BioTIME
  exclusions used for the combined handoff.
- `output/`: downstream handoff files for the next pipeline stage.

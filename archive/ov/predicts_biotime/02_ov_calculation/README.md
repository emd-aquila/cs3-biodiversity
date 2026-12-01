# OV Calculation

This stage is split into two sequential substeps.

1. `build/`: reads the DOI-screened combined database from `01_biodiversity_data_integration/output`, builds family-level community matrices, compares observed family names with `build/input/iphylo_tree.nwk`, and writes `combined_pd_result.csv` to `build/output`.
2. `calculation/`: reads that combined database plus the build result, calculates Shannon, MSA, and observation-only OV scores, assigns AEZ labels, and writes `combined_ov_scores.csv` to `calculation/output`.

Run the full stage from this folder:

```sh
Rscript run_ov_calculation.R
```

Or run the steps separately:

```sh
cd build/code
Rscript run_build.R

cd ../../calculation/code
Rscript run_calculation.R
```

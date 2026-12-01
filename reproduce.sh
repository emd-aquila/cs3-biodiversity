#!/usr/bin/env bash
# Rebuild the PREDICTS models and the published EPPA–Demeter projections.
set -euo pipefail
cd "$(dirname "$0")"

Rscript --vanilla 00_biodiversity_data/predicts/download_predicts.R
python3 00_biodiversity_data/bii/download_benchmarks.py
python3 00_spatial_data/download_spatial.py
python3 00_land_allocation/download_demeter.py

model=01_predicts_modeling
Rscript --vanilla "$model/run_workflow.R"
Rscript --vanilla "$model/validation/check_balanced_bray.R"
Rscript --vanilla "$model/code/analyse_uncertainty.R"
Rscript --vanilla "$model/run_meeting_followup.R" all
Rscript --vanilla "$model/run_aez_pooled_coefficients.R"
Rscript --vanilla "$model/run_fit_and_bii_comparison.R"
Rscript --vanilla "$model/run_2015_bii_tables.R"
Rscript --vanilla "$model/run_composition_cap_test.R"
python3 "$model/code/create_cap_and_r2_tables.py"

for delivery in updated initial; do
    workflow=(python3 -m 02_eppa_demeter_bii --delivery "$delivery")
    "${workflow[@]}" audit
    profiles=(split_classes)
    if [[ "$delivery" == initial ]]; then
        profiles=(baseline_luh2 grass_as_pasture forest_history20_grass_as_pasture)
    fi
    for profile in "${profiles[@]}"; do
        for action in run verify figures; do
            "${workflow[@]}" "$action" --coefficients all --crosswalk "$profile"
        done
    done
done
python3 -m 02_eppa_demeter_bii.code.other_land

"""Run projections or regenerate their products from the saved cell scores."""

import os
import subprocess
from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd
import rasterio

from .coefficients import (
    ALL_TAXA,
    MODELING,
    Scorer,
    read_coefficients,
    transition_effects,
)
from .crosswalk import FOREST_HISTORY_PROFILE, PROFILES, Context, build_context
from .figures import scenario_label, write_raster
from .inputs import LAT, LON, SHAPE, YEARS, Run, Stock, audit, read_stock
from .products import (
    SUMMARY_AREAS,
    Aggregator,
    load_year,
    reaggregate,
    save_year,
    score_file,
    with_baseline_change,
    write_csv,
)


def fit_pooled(output: Path, predicts_output: Path) -> None:
    script = MODELING / "run_aez_pooled_coefficients.R"
    subprocess.run(["Rscript", "--vanilla", str(script), str(output)], check=True,
                   env={**os.environ, "PREDICTS_OUTPUT_DIR": str(predicts_output)})


def inventory(runs: list[Run], reference: Run, output: Path) -> None:
    rows, flows, classes = [], [], []
    for record, transitions, by_class in audit(runs, reference):
        rows.append(record)
        flows.append(transitions)
        classes.append(by_class)
        if record["year"] == YEARS[-1]:
            print(f"Audited {record['scenario']}", flush=True)
    directory = output / "audit"
    detail = pd.DataFrame(rows)
    write_csv(detail, directory / "inventory.csv")
    write_csv(pd.concat(flows, ignore_index=True), directory / "flows_by_pair_region.csv")
    write_csv(pd.concat(classes, ignore_index=True), directory / "stocks_and_net_flows_by_class.csv")
    scenarios = []
    for run in runs:
        years = detail.loc[detail["scenario"] == run.scenario]
        scenarios.append({
            "delivery": run.delivery, "number": run.number, "scenario": run.scenario, "description": scenario_label(run.scenario),
            "run_folder": run.directory.name, "maps": len(years), "transition_files": len(years),
            "first_year": YEARS[0], "last_year": YEARS[-1],
            "gross_transition_2010_km2": years.iloc[0]["gross_transition_km2"],
            "gross_transition_2015_to_2050_km2": years.iloc[1:]["gross_transition_km2"].sum(),
            "records": years["records"].sum(),
        })
    write_csv(pd.DataFrame(scenarios), directory / "scenarios.csv")


def write_crosswalk_coverage(context: Context, baseline: Stock, crosswalk: str, output: Path) -> None:
    coverage = []
    sources = {"fors": context.forest.source, "grass": context.grass.source}
    if "managed_forest" in baseline.classes:
        sources.update(managed_forest="direct_plantation", grazed_pasture="direct_pasture")
    elif crosswalk == "forest_as_secondary":
        sources["fors"] = "all_secondary"
    if crosswalk in ("grass_as_pasture", FOREST_HISTORY_PROFILE):
        sources["grass"] = "all_pasture"
    if crosswalk == FOREST_HISTORY_PROFILE:
        sources["fors"] = "tracked_forest"
    for pft, mapping_source in sources.items():
        state = baseline.fraction(pft)[context.ids] * context.cell_area
        source = pd.DataFrame({"source": mapping_source, "area_km2": state})
        shares = source.groupby("source", as_index=False)["area_km2"].sum()
        shares["pft"] = pft
        shares["share_of_pft_area"] = shares["area_km2"] / state.sum() if state.sum() else 0.0
        coverage.append(shares)
    write_csv(pd.concat(coverage, ignore_index=True), output / "crosswalk_source_coverage_2010_bau.csv")



def project(runs: list[Run], reference: Run, modes: list[str], pooled_file: Path, output: Path,
            crosswalk: str, primary_forest_seed: Path | None = None, followup: Path | None = None) -> None:
    baseline = read_stock(reference, YEARS[0])
    context = build_context(baseline)
    write_csv(context.cells, output / "grid_lookup.csv")
    write_crosswalk_coverage(context, baseline, crosswalk, output)

    histories = {}
    if crosswalk == FOREST_HISTORY_PROFILE:
        from .forest import track_forest

        histories = track_forest(context, runs, reference, output, primary_forest_seed)

    profiles = PROFILES if crosswalk == "baseline_luh2" else (crosswalk,)
    common = Aggregator(context.cells, SUMMARY_AREAS)
    for mode in modes:
        directory = output / mode
        table = read_coefficients(mode, pooled_file, followup)
        write_csv(table, directory / "coefficients" / "selected_responses.csv")
        write_csv(transition_effects(table), directory / "coefficients" / "transition_effects.csv")
        scorer = Scorer(table, context.cells["aez"].to_numpy())
        primary_tables, alternative_tables = [], []
        for run in runs:
            path = directory / "scores" / f"{run.scenario}.nc"
            print(f"Projecting {mode} · {run.scenario}", flush=True)
            history = histories.get(run.scenario)
            with score_file(path, context, run, mode, scorer.taxa, crosswalk) as ds:
                for index, year in enumerate(YEARS):
                    stock = read_stock(run, year)
                    context.validate_domain(stock, f"{run.scenario} {year}")
                    land_area = stock.land_fraction[context.ids] * context.cell_area
                    primary_forest = None if history is None else history[index]
                    for profile in profiles:
                        fractions = context.pressure_fractions(stock, profile, primary_forest)
                        classified = fractions.sum(axis=1) * context.cell_area
                        scores = scorer.score(fractions, context.cell_area)
                        summary = common.summarize(scores, land_area, classified, scorer.taxa, run.scenario, year)
                        if profile == crosswalk:
                            save_year(ds, index, scores, land_area, classified, fractions)
                            primary_tables.append(summary)
                        else:
                            alternative_tables.append(summary.assign(crosswalk=profile))
            with netCDF4.Dataset(path) as ds:
                for index, year in enumerate(YEARS):
                    write_raster(directory / "maps" / run.scenario / f"{year}.tif",
                                 ds["bii"][index].filled(np.nan).T, context.ids, scorer.taxa,
                                 run.scenario, year, mode, crosswalk)
        primary = with_baseline_change(pd.concat(primary_tables, ignore_index=True))
        for geography in SUMMARY_AREAS:
            write_csv(primary.loc[primary["geography"] == geography],
                      directory / "tables" / f"{geography}.csv")
        if alternative_tables:
            keys = ["scenario", "year", "geography", "region", "taxon"]
            baseline_bii = primary[[*keys, "bii"]].rename(columns={"bii": "bii_baseline_crosswalk"})
            alternatives = pd.concat(alternative_tables, ignore_index=True)
            sensitivity = alternatives.merge(baseline_bii, on=keys, validate="many_to_one")
            sensitivity["bii_difference_pp_from_baseline_crosswalk"] = (
                100 * (sensitivity["bii"] - sensitivity["bii_baseline_crosswalk"])
            )
            write_csv(sensitivity, directory / "tables" / "crosswalk_sensitivity.csv")


def score_paths(runs: list[Run], directory: Path) -> list[Path]:
    files = [directory / "scores" / f"{run.scenario}.nc" for run in runs]
    missing = [p for p in files if not p.exists()]
    if missing:
        raise ValueError(f"Missing {len(missing)} score file(s), starting with {missing[0]}. Run the projection first.")
    for run, file in zip(runs, files, strict=True):
        with netCDF4.Dataset(file) as ds:
            if getattr(ds, "demeter_delivery", "initial") != run.delivery:
                raise ValueError(f"Score file {file} belongs to a different Demeter delivery")
    return files


def verify(runs: list[Run], modes: list[str], output: Path) -> None:
    keys = ["scenario", "year", "geography", "region", "taxon"]
    rows = []
    for mode in modes:
        directory = output / mode
        files = score_paths(runs, directory)
        reconstructed = reaggregate(files, SUMMARY_AREAS)
        for geography in SUMMARY_AREAS:
            published = pd.read_csv(directory / "tables" / f"{geography}.csv")
            expected = reconstructed.loc[reconstructed["geography"] == geography]
            comparison = published.merge(expected, on=keys, suffixes=("_table", "_reconstructed"),
                                         validate="one_to_one")
            if len(comparison) != len(expected):
                raise ValueError(f"Incomplete published table for {mode} {geography}")
            for metric in ("bii", "abundance", "composition", "bii_change_pp_from_2010",
                           "modeled_land_km2", "classified_land_km2", "scored_land_km2", "scored_share"):
                np.testing.assert_allclose(comparison[f"{metric}_table"], comparison[f"{metric}_reconstructed"],
                                           rtol=1e-12, atol=1e-10, equal_nan=True)
        global_keys = ["scenario", "year", "taxon"]
        headline = reconstructed.loc[reconstructed["geography"] == "global"].set_index(global_keys).sort_index()
        for geography in ("continent", "aez"):
            regions = reconstructed.loc[reconstructed["geography"] == geography].copy()
            regions["weighted"] = regions["bii"] * regions["scored_land_km2"]
            totals = regions.groupby(global_keys)[["weighted", "scored_land_km2", "modeled_land_km2"]].sum().sort_index()
            np.testing.assert_allclose(totals["weighted"] / totals["scored_land_km2"], headline["bii"], atol=1e-12)
            for field in ("modeled_land_km2", "scored_land_km2"):
                np.testing.assert_allclose(totals[field], headline[field], rtol=1e-12)
        for run, file in zip(runs, files):
            with netCDF4.Dataset(file) as ds:
                taxa = tuple(ds["taxon"][:])
                assert tuple(ds["year"][:]) == YEARS and ds.scenario == run.scenario
                ids = ds["cell_id"][:]
                row, col = np.divmod(ids, LON.size)
                np.testing.assert_array_equal(ds["latitude"][:], LAT[row])
                np.testing.assert_array_equal(ds["longitude"][:], LON[col])
                for i, year in enumerate(YEARS):
                    scores, land, classified = load_year(ds, i)
                    np.testing.assert_allclose(ds["pressure_fraction"][i].sum(axis=0) * ds["cell_area_km2"][:],
                                               classified, rtol=1e-12, atol=1e-10)
                    assert np.all(classified <= land + 1e-8)
                    assert np.nanmin(scores.composition) >= 0 and np.nanmax(scores.composition) <= 1
                    assert np.all(scores.scored_area <= classified[:, None] + 1e-8)
                    has_headline = taxa[-1] == ALL_TAXA
                    direct = slice(-1) if has_headline else slice(None)
                    np.testing.assert_allclose(scores.bii[:, direct],
                                               scores.abundance[:, direct] * scores.composition[:, direct])
                    if has_headline:
                        np.testing.assert_allclose(scores.bii[:, -1], scores.bii[:, direct].mean(axis=1))
                    with rasterio.open(directory / "maps" / run.scenario / f"{year}.tif") as raster:
                        assert raster.shape == SHAPE and raster.descriptions == taxa
                        assert raster.crs.to_epsg() == 4326
                        assert raster.xy(0, 0) == (LON[0], LAT[0])
                        assert raster.xy(SHAPE[0] - 1, SHAPE[1] - 1) == (LON[-1], LAT[-1])
                        raster_values = raster.read(masked=True).reshape(len(taxa), -1)
                        assert raster_values.count() == np.isfinite(scores.bii).sum()
                        np.testing.assert_array_equal(raster_values[:, ids].filled(np.nan),
                                                      scores.bii.T.astype(np.float32))
                    rows.append({"mode": mode, "scenario": run.scenario, "year": year,
                                 "status": "pass", "map_bands": len(taxa), "modeled_cells": ids.size,
                                 "valid_cell_taxon_scores": int(np.isfinite(scores.bii).sum())})
            print(f"Verified {mode} · {run.scenario}", flush=True)
    write_csv(pd.DataFrame(rows), output / "verification.csv")

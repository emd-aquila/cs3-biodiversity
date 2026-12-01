"""Run the isolated Demeter to PREDICTS workflow from the repository root."""

import argparse
import hashlib
import json
import platform
import tempfile
from importlib.metadata import version
from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd
import tomllib

from ...code.coefficients import (
    FOLLOWUP,
    POOLED_RELATIVE_PATH,
    PREDICTS_OUTPUT,
    Scorer,
    read_coefficients,
    transition_effects,
)
from ...code.crosswalk import AEZ_SHAPEFILE, LUH2
from ...code.inputs import CELL_AREA_BY_ROW, LON, read_stock
from ...code.products import Aggregator, with_baseline_change
from .inputs import (
    DEFAULT_MAP,
    GROUPS,
    SEED_FILE,
    TESTING_DIR,
    discover,
    opening_seed,
    prepare_seed,
    seed_areas,
    sha256,
    zone_lookup,
)
from .outputs import initialize_cells, initialize_ledger, write_flows, write_stock
from .transitions import (
    advance,
    group_stock,
    pressure_stock,
    reconcile,
    reported_flows,
    weighted_change,
)

MODES = ("global-pooled", "aez-pooled", "global-taxon")
AUDIT_COLUMNS = (
    "start_year",
    "end_year",
    "reported_km2",
    "inferred_km2",
    "max_group_residual_km2",
    "cells_over_tolerance",
    "max_pressure_fraction_error",
    "natural_outflow_above_opening_km2",
)


def signatures(paths):
    return {str(p.resolve()): sha256(p) for p in paths}


def projection_coefficients(mode, pooled_file, followup):
    if mode not in MODES:
        raise ValueError(f"Supported projection modes: {', '.join(MODES)}")
    table = read_coefficients(mode, pooled_file, followup)
    if mode == "aez-pooled":
        # The fitter selects each component in AEZ, climate-group, global order.
        # Retain the climate group's name alongside the selected source and support counts.
        zones = pd.read_csv(pooled_file, usecols=["aez", "aez_group"]).drop_duplicates()
        table["aez_group"] = table.aez.map(zones.set_index("aez").aez_group)
    return table


def run_product(product, args, mapping, areas, coefficients, common):
    years = list(product.snapshots)
    manifest = dict(
        common,
        scenario=product.scenario,
        years=years,
        classes={c: mapping[c] for c in product.classes},
        snapshots=signatures(product.snapshots.values()),
        flows=signatures(p for y, p in product.transitions.items() if y != 2010),
    )
    run_id = hashlib.sha256(json.dumps(manifest, sort_keys=True).encode()).hexdigest()[:16]
    parent = args.output / product.scenario
    target = parent / run_id
    if (target / "manifest.json").is_file():
        print(f"Already completed {target}", flush=True)
        return
    parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=parent, prefix=".working-") as temporary:
        staged = Path(temporary) / "result"
        staged.mkdir()
        used = coefficients.loc[
            coefficients.pressure_class.isin(
                ["primary_minimal", "secondary", "pasture", "plantation", "cropland"]
            )
        ]
        used.to_csv(staged / "selected_responses.csv", index=False)
        transition_effects(used).to_csv(staged / "transition_effects.csv", index=False)
        with (
            netCDF4.Dataset(staged / "cells.nc", "w") as ds,
            netCDF4.Dataset(staged / "transitions.nc", "w") as ledger,
        ):
            for dataset in (ds, ledger):
                dataset.scenario = product.scenario
                dataset.run_id = run_id
                dataset.clearing_order = args.clearing
                dataset.coefficient_mode = args.coefficients
            summary, audit = project(product, years, args, mapping, areas, coefficients, ds, ledger)
        with_baseline_change(pd.concat(summary, ignore_index=True)).to_csv(
            staged / "global_bii.csv", index=False
        )
        pd.DataFrame(audit, columns=AUDIT_COLUMNS).to_csv(staged / "interval_audit.csv", index=False)
        (staged / "manifest.json").write_text(json.dumps(manifest, indent=2, sort_keys=True) + "\n")
        try:
            staged.rename(target)
        except OSError:
            if not (target / "manifest.json").is_file():
                raise
    if audit:
        print(
            f"Reported transitions total {sum(v['reported_km2'] for v in audit):,.0f} km²; "
            f"additional inferred transitions total {sum(v['inferred_km2'] for v in audit):,.0f} km².",
            flush=True,
        )
    print(f"Completed {target}", flush=True)


def project(product, years, args, mapping, areas, coefficients, ds, ledger):
    base = read_stock(product, years[0])
    ids = np.flatnonzero(np.isfinite(base.region))
    area = CELL_AREA_BY_ROW[ids // LON.size]
    zones = zone_lookup(ids.astype("i8").tobytes())
    seed, sources = opening_seed(areas, ids, zones, base.land_fraction[ids] > 0)
    class_groups = {name: GROUPS.index(mapping[name]) for name in product.classes}
    opening = group_stock(base, ids, class_groups)
    primary = opening[:2] * seed
    pressures = pressure_stock(opening, primary)
    scorer = Scorer(coefficients, zones)
    aggregator = Aggregator(pd.DataFrame(index=ids), ("global",))
    initialize_cells(ds, years, ids, area, zones, sources, scorer.taxa)
    initialize_ledger(ledger)
    summary, audit = [], []
    for index, year in enumerate(years):
        if index:
            stock = read_stock(product, year)
            if not (
                np.array_equal(base.region, stock.region, equal_nan=True)
                and np.array_equal(base.basin, stock.basin, equal_nan=True)
            ):
                raise ValueError(f"Grid domain, region or basin changed in {year}")
            closing = group_stock(stock, ids, class_groups)
            recorded = reported_flows(product, year, stock, ids, class_groups, area, args.area_scale)
            inferred, residual = reconcile(opening, closing, recorded)
            discrepancy = np.max(np.abs(residual) * area, axis=0)
            if args.strict and discrepancy.max() > args.tolerance_km2:
                raise ValueError(
                    f"{product.scenario} {year}: stock-flow residual {discrepancy.max():.6g} km2 "
                    f"exceeds {args.tolerance_km2} km2"
                )
            flows = recorded[:2] + inferred[:2]
            outflow = flows.sum(axis=1) - flows[np.arange(2), np.arange(2)]
            primary, removed_share, opening_share = advance(
                opening[:2], primary, closing[:2], outflow, args.clearing
            )
            ending_pressure = pressure_stock(closing, primary)
            reconstructed = pressures.copy()
            for origin, flux in enumerate((recorded, inferred)):
                net = write_flows(ledger, year, origin, flux, removed_share, opening_share, ids, area)
                reconstructed += net
                change = weighted_change(net, scorer)
                prefix = ("reported", "inferred")[origin]
                for c, component in enumerate(("abundance", "composition")):
                    ds[f"{prefix}_{component}_numerator_change"][index] = np.ascontiguousarray(
                        change[:, :, c].T
                    )
            error = np.max(np.abs(reconstructed - ending_pressure))
            if error > 2e-12:
                raise ValueError(f"Tagged transition ledger fails to reproduce {year} pressures: {error:g}")
            audit.append(
                {
                    "start_year": years[index - 1],
                    "end_year": year,
                    "reported_km2": float(recorded.sum(axis=(0, 1)) @ area),
                    "inferred_km2": float(inferred.sum(axis=(0, 1)) @ area),
                    "max_group_residual_km2": float(discrepancy.max()),
                    "cells_over_tolerance": int((discrepancy > args.tolerance_km2).sum()),
                    "max_pressure_fraction_error": float(error),
                    "natural_outflow_above_opening_km2": float(
                        np.maximum(outflow - opening[:2], 0).sum(axis=0) @ area
                    ),
                }
            )
            opening, pressures = closing, ending_pressure
        scores = scorer.score(pressures, area)
        land_area = opening[:-1].sum(axis=0) * area
        classified_area = pressures.sum(axis=1) * area
        write_stock(ds, index, opening, primary, pressures, scores, land_area, classified_area)
        summary.append(
            aggregator.summarize(scores, land_area, classified_area, scorer.taxa, product.scenario, year)
        )
    return summary, audit


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    subs = parser.add_subparsers(dest="command", required=True)
    prep = subs.add_parser("prepare-luh2", help="extract the four required 2010 layers")
    prep.add_argument("--source", type=Path, default=LUH2)
    prep.add_argument("--output", type=Path, default=SEED_FILE)
    run = subs.add_parser(
        "run", help="project one or more scenario directories or delivery roots in sequence"
    )
    run.add_argument("inputs", type=Path, nargs="+")
    run.add_argument("--output", type=Path, help="default: testing/output/<coefficient mode>")
    run.add_argument("--luh2", type=Path, default=SEED_FILE if SEED_FILE.is_file() else LUH2)
    run.add_argument(
        "--class-map", type=Path, help="TOML [classes] table of Demeter labels to model land uses"
    )
    run.add_argument("--step", type=int, default=5, help="years between snapshots")
    run.add_argument("--clearing", choices=["proportional", "secondary-first"], default="proportional")
    run.add_argument(
        "--coefficients",
        choices=MODES,
        default="global-pooled",
        help="global pooled base case, AEZ pooled with climate-group/global fallback, or global by taxon",
    )
    run.add_argument("--predicts-output", type=Path, default=PREDICTS_OUTPUT)
    run.add_argument("--area-scale", type=float, default=0.995501558, help="binary km2 per spherical map km2")
    run.add_argument(
        "--snapshots-only", action="store_true", help="infer minimum net changes without binaries"
    )
    run.add_argument("--strict", action="store_true", help="reject intervals with a residual above tolerance")
    run.add_argument("--tolerance-km2", type=float, default=0.01, help="per cell and model land use")
    args = parser.parse_args()
    if args.command == "prepare-luh2":
        prepare_seed(args.source, args.output)
        print(args.output)
        return
    if args.output is None:
        args.output = TESTING_DIR / "output" / args.coefficients
    if args.step <= 0 or not np.isfinite(args.area_scale) or args.area_scale <= 0:
        parser.error("step and area scale must be positive")
    if not np.isfinite(args.tolerance_km2) or args.tolerance_km2 < 0 or (args.strict and args.snapshots_only):
        parser.error("tolerance must be nonnegative; strict mode requires reported flows")
    mapping = DEFAULT_MAP.copy()
    if args.class_map:
        with args.class_map.open("rb") as f:
            mapping.update(tomllib.load(f)["classes"])
    if set(mapping.values()) - set(GROUPS[:-1]):
        parser.error(f"class-map targets must be one of {GROUPS[:-1]}")
    followup = args.predicts_output / FOLLOWUP.name
    pooled = args.predicts_output / POOLED_RELATIVE_PATH
    coefficients = projection_coefficients(args.coefficients, pooled, followup)
    coeff_files = [followup / "global_response_coefficients.csv"]
    if args.coefficients == "aez-pooled":
        coeff_files.append(pooled)
    code = [
        *(TESTING_DIR / "code" / f"{name}.py" for name in ("workflow", "inputs", "outputs", "transitions")),
        *(
            TESTING_DIR.parent / "code" / f"{name}.py"
            for name in ("inputs", "crosswalk", "coefficients", "products")
        ),
    ]
    common = {
        "clearing": args.clearing,
        "coefficients": args.coefficients,
        "area_scale": args.area_scale,
        "snapshots_only": args.snapshots_only,
        "strict": args.strict,
        "tolerance_km2": args.tolerance_km2,
        "step": args.step,
        "luh2": signatures([args.luh2]),
        "coefficient_files": signatures(coeff_files),
        "aez_files": signatures(sorted(AEZ_SHAPEFILE.parent.glob(AEZ_SHAPEFILE.stem + ".*"))),
        "code": signatures(code),
        "python": platform.python_version(),
        "packages": {
            k: version(k)
            for k in ("numpy", "pandas", "netCDF4", "geopandas", "shapely", "scipy", "pyproj", "pyogrio")
        },
    }
    areas = seed_areas(args.luh2)
    for product in discover(args.inputs, mapping, args.step, args.snapshots_only):
        print(f"Projecting {product.scenario}", flush=True)
        run_product(product, args, mapping, areas, coefficients, common)

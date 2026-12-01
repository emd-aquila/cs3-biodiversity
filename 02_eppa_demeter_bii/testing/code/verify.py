"""Independently check the saved transition ledger, cell scores and global means."""

import argparse
from functools import partial
from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd

from ...code.coefficients import POOLED, TAXA
from ...code.crosswalk import CLASS_INDEX, CLASSES, UNASSIGNED, ZONES
from ...code.products import write_csv
from .inputs import GROUPS
from .workflow import MODES


def verify(folder):
    summary = pd.read_csv(folder / "global_bii.csv").set_index(["year", "taxon"])
    coefficients = pd.read_csv(folder / "selected_responses.csv")
    audit = pd.read_csv(folder / "interval_audit.csv").set_index("end_year")
    with netCDF4.Dataset(folder / "cells.nc") as ds, netCDF4.Dataset(folder / "transitions.nc") as ledger:
        ds.set_auto_mask(False)
        ledger.set_auto_mask(False)
        ids, area = ds["cell_id"][:], ds["cell_area_km2"][:]
        years, taxa = ds["year"][:], ds["taxon"][:]
        zones = ds["aez"][:]
        if ds.coefficient_mode in MODES:
            groups = TAXA if ds.coefficient_mode == "global-taxon" else [POOLED]
            geographies = [*ZONES, UNASSIGNED] if ds.coefficient_mode == "aez-pooled" else ["Global"]
            expected = pd.MultiIndex.from_product(
                [
                    geographies,
                    groups,
                    ["primary_minimal", "secondary", "plantation", "pasture", "cropland"],
                    ["abundance", "composition"],
                ],
                names=["aez", "taxon_group", "pressure_class", "component"],
            )
            actual = coefficients.set_index(expected.names).index
            if not actual.is_unique or not actual.sort_values().equals(expected.sort_values()):
                raise ValueError(f"Coefficient table disagrees with {ds.coefficient_mode}")
            if ds.coefficient_mode == "aez-pooled":
                local = coefficients.loc[coefficients.scope == "aez"]
                climate = coefficients.loc[coefficients.scope == "aez_group"]
                if not local.local_studies.ge(8).all() or not climate.climate_studies.ge(8).all():
                    raise ValueError("Selected AEZ or climate-group response lacks eight-study support")
                if "aez_group" in climate and climate.aez_group.isna().any():
                    raise ValueError("Climate-group fallback is missing its group name")
        lookups = []
        for (zone, taxon), rows in coefficients.groupby(["aez", "taxon_group"]):
            selected = np.arange(len(ids)) if zone == "Global" else np.flatnonzero(zones == zone)
            table = rows.set_index(["pressure_class", "component"])["response"].unstack()
            use = [CLASS_INDEX[key] for key in table.index]
            lookups.append(
                (selected, list(taxa).index(taxon), use, table[["abundance", "composition"]].to_numpy())
            )
        event_year = ledger["year"][:]
        if np.any(np.diff(event_year) < 0) or not np.isin(event_year, years[1:]).all():
            raise ValueError("Invalid interval years in ledger")
        if (ds.run_id, ds.scenario) != (ledger.run_id, ledger.scenario):
            raise ValueError("Stock and transition files belong to different runs")
        previous = {}
        for i, year in enumerate(years):
            pressure = ds["pressure_fraction"][i]
            cover = pressure.sum(axis=0)
            components = [ds[key][i] for key in ("abundance", "composition")]
            bii = ds["bii"][i]
            scored = ds["scored_area_km2"][i]

            check = partial(np.testing.assert_allclose, atol=1e-12, rtol=1e-12, err_msg=f"{folder} {year}")

            check(cover * area, ds["classified_land_area_km2"][i])
            check(cover + ds["other"][i] + ds["water"][i], 1, atol=1e-6)
            for cells, taxon, use, responses in lookups:
                for j, response in enumerate(responses.T):
                    shares = pressure[use][:, cells]
                    parts = np.where(shares > 0, shares * response[:, None], 0)
                    estimate = np.divide(
                        parts.sum(axis=0),
                        cover[cells],
                        out=np.full(len(cells), np.nan),
                        where=cover[cells] > 0,
                    )
                    check(estimate, components[j][taxon, cells])
            check(scored, np.where(np.isfinite(bii), cover * area, 0))
            by_taxon = slice(None, -1) if len(taxa) > 1 else slice(None)
            check(bii[by_taxon], (components[0] * components[1])[by_taxon])
            if len(taxa) > 1:
                check(bii[-1], bii[:-1].mean(axis=0))
            weights = scored.sum(axis=1)
            global_bii = np.divide(
                np.nansum(scored * bii, axis=1), weights, out=np.full(len(taxa), np.nan), where=weights > 0
            )
            check(global_bii, summary.loc[year].loc[taxa, "bii"].to_numpy())
            prim = np.stack([ds["primary_forest"][i], ds["primary_grassland"][i]])
            sec = np.stack([ds["secondary_forest"][i], ds["secondary_grassland"][i]])
            check(prim.sum(axis=0), pressure[CLASS_INDEX["primary_minimal"]])
            check(sec.sum(axis=0), pressure[CLASS_INDEX["secondary"]])
            if np.any(pressure < 0) or np.any(prim < 0) or np.any(sec < 0):
                raise ValueError("Negative mapped area")
            numerators = np.where(cover > 0, np.asarray(components) * cover, 0)
            if i:
                lo, hi = np.searchsorted(event_year, [year, year + 1])
                rows = slice(lo, hi)
                cells = ledger["cell_id"][rows]
                where = np.searchsorted(ids, cells)
                np.testing.assert_array_equal(ids[where], cells)
                km2 = ledger["area_km2"][rows]
                origins = ledger["origin"][rows]
                for label, code in (("reported", 0), ("inferred", 1)):
                    check(km2[origins == code].sum(), audit.loc[year, label + "_km2"])
                amounts = km2 / area[where]
                if not np.all(np.isfinite(amounts) & (amounts > 0)):
                    raise ValueError("Invalid event area")
                start, end = (ledger[name][rows] for name in ("from_pressure", "to_pressure"))
                source, target = (ledger[name][rows] for name in ("from_land_use", "to_land_use"))
                natural_entry = np.isin(target, [GROUPS.index("forest"), GROUPS.index("grassland")]) & (
                    source != target
                )
                if np.any(end[natural_entry] != CLASS_INDEX["secondary"]):
                    raise ValueError("New natural vegetation incorrectly labeled")
                # Reconstruct stocks independently from the serialized sparse records.
                dim = (len(CLASSES) + 1, len(ids))
                net = np.zeros(dim)
                np.add.at(net, (end, where), amounts)
                np.add.at(net, (start, where), -amounts)
                check(previous["pressure"] + net[:-1], pressure)
                for g in range(2):
                    loss = (source == g) & (start == CLASS_INDEX["primary_minimal"]) & (source != target)
                    removed = np.bincount(where[loss], weights=amounts[loss], minlength=len(ids))
                    check(previous["primary"][g] - removed, prim[g])
                changes = np.stack(
                    [
                        sum(ds[f"{origin}_{key}_numerator_change"][i] for origin in ("reported", "inferred"))
                        for key in ("abundance", "composition")
                    ]
                )
                delta = numerators - previous["numerators"]
                common = np.isfinite(delta) & np.isfinite(changes)
                check(delta[common], changes[common])
            previous = {"pressure": pressure, "primary": prim, "numerators": numerators}
        table = summary.reset_index().assign(
            run_id=ds.run_id, coefficient_mode=ds.coefficient_mode, clearing_order=ds.clearing_order
        )
        print(f"Verified {ds.scenario}, {years[0]}–{years[-1]}, {len(ids):,} grid cells", flush=True)
        return table


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directories", nargs="+", type=Path, help="completed run directories")
    parser.add_argument(
        "--summary", type=Path, help="write the verified scenario and taxon trajectories to CSV"
    )
    args = parser.parse_args()
    tables = [verify(directory) for directory in args.directories]
    if args.summary:
        combined = pd.concat(tables, ignore_index=True)
        if not combined.coefficient_mode.isin(MODES).all():
            parser.error(
                "The comparison includes a retired coefficient mode. Select current run directories."
            )
        write_csv(combined, args.summary)

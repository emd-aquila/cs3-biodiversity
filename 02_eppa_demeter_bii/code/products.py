"""Persist cell scores and aggregate them on reusable geographic groupings."""

import tempfile
from collections.abc import Iterator
from contextlib import contextmanager
from functools import partial
from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd

from .coefficients import Scores
from .crosswalk import CLASSES, Context
from .inputs import YEARS, Run

GEOGRAPHIES = ("global", "continent", "aez", "country", "eppa_region")
SUMMARY_AREAS = ("global", "continent", "aez")
SCORE_VARIABLES = ("abundance", "composition", "bii", "scored_area_km2")
GROUP_COLUMNS = {"continent": "continent", "aez": "aez", "country": "country", "eppa_region": "eppa_region_id"}


@contextmanager
def atomic_output(path: Path) -> Iterator[Path]:
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=path.parent, prefix=".writing-") as directory:
        temporary = Path(directory) / path.name
        yield temporary
        temporary.replace(path)


def write_csv(frame: pd.DataFrame, path: Path) -> None:
    with atomic_output(path) as temporary:
        frame.to_csv(temporary, index=False)


def _float_variable(ds: netCDF4.Dataset, name: str, axes: tuple[str, ...], units: str):
    sizes = {"year": 1, "taxon": 1, "pressure_class": 1, "cell": 8192}
    chunks = tuple(min(sizes[dim], len(ds.dimensions[dim])) for dim in axes)
    result = ds.createVariable(name, "f8", axes, zlib=True, complevel=2, shuffle=True,
                               chunksizes=chunks, fill_value=np.nan)
    result.units = units
    return result


@contextmanager
def score_file(path: Path, context: Context, run: Run, mode: str, taxa: tuple[str, ...], profile: str):
    with atomic_output(path) as temporary, netCDF4.Dataset(temporary, "w") as ds:
        ds.setncatts({
            "title": "EPPA–Demeter PREDICTS land-use BII",
            "scenario": run.scenario,
            "demeter_delivery": run.delivery,
            "source_run_directory": run.directory.name,
            "coefficient_mode": mode,
            "crosswalk": profile,
            "reference_vegetation": "primary_minimal",
            "geographic_crs": "EPSG:4326",
            "area_basis": "spherical 6371 km radius; only modeled land contributes to area",
            "description": "Raw BII is a ratio to the reference. Composition coefficients are capped at one. "
                           "The combined taxon band is the arithmetic mean of taxon BII on common coverage; "
                           "its component columns are descriptive taxon means.",
        })
        for dim, length in (("year", len(YEARS)), ("taxon", len(taxa)),
                            ("cell", context.ids.size), ("pressure_class", len(CLASSES))):
            ds.createDimension(dim, length)
        ds.createVariable("year", "i2", ("year",))[:] = YEARS
        ds.createVariable("taxon", str, ("taxon",))[:] = np.asarray(taxa, dtype=object)
        ds.createVariable("pressure_class", str, ("pressure_class",))[:] = np.asarray(CLASSES, dtype=object)
        for name in ("cell_id", "latitude", "longitude", "cell_area_km2", "eppa_region_id"):
            values = context.cells[name].to_numpy()
            ds.createVariable(name, "i4" if values.dtype.kind == "i" else "f8", ("cell",))[:] = values
        for name in ("continent", "aez", "country"):
            ds.createVariable(name, str, ("cell",))[:] = context.cells[name].to_numpy(dtype=object)
        for name in SCORE_VARIABLES:
            _float_variable(ds, name, ("year", "taxon", "cell"), "km2" if name.endswith("km2") else "1")
        for name in ("modeled_land_area_km2", "classified_land_area_km2"):
            _float_variable(ds, name, ("year", "cell"), "km2")
        _float_variable(ds, "pressure_fraction", ("year", "pressure_class", "cell"), "1").long_name = (
            "Share of whole cell mapped to the PREDICTS pressure class"
        )
        yield ds


def save_year(ds: netCDF4.Dataset, index: int, scores: Scores,
              land_area: np.ndarray, classified: np.ndarray, fractions: np.ndarray) -> None:
    for name, values in zip(SCORE_VARIABLES, (scores.abundance, scores.composition, scores.bii, scores.scored_area)):
        ds[name][index] = values.T
    ds["modeled_land_area_km2"][index] = land_area
    ds["classified_land_area_km2"][index] = classified
    ds["pressure_fraction"][index] = fractions.T


def load_year(ds: netCDF4.Dataset, index: int) -> tuple[Scores, np.ndarray, np.ndarray]:
    scores = Scores(*(ds[name][index].filled(np.nan).T for name in SCORE_VARIABLES))
    return scores, ds["modeled_land_area_km2"][index].filled(np.nan), ds["classified_land_area_km2"][index].filled(np.nan)


class Aggregator:
    def __init__(self, cells: pd.DataFrame, geographies: tuple[str, ...]):
        self.groups = {}
        for geographic_level in geographies:
            labels = (np.repeat("Global", len(cells)) if geographic_level == "global"
                      else cells[GROUP_COLUMNS[geographic_level]].astype(str).to_numpy())
            codes, names = pd.factorize(labels, sort=True)
            if (codes < 0).any():
                raise ValueError(f"Missing geography for {geographic_level}")
            self.groups[geographic_level] = (codes, names)

    def summarize(self, scores: Scores, land_area: np.ndarray, classified: np.ndarray,
                  taxa: tuple[str, ...], scenario: str, year: int) -> pd.DataFrame:
        tables = []
        for geographic_level, (codes, names) in self.groups.items():
            count = len(names)
            sums = partial(np.bincount, codes, minlength=count)
            area = sums(land_area)
            classified_area = sums(classified)
            cells = np.bincount(codes, minlength=count)
            for i, taxon in enumerate(taxa):
                scored = scores.scored_area[:, i]
                denominator = sums(scored)
                data = {
                    "scenario": scenario, "year": year, "geography": geographic_level, "region": names,
                    "taxon": taxon, "modeled_land_km2": area, "classified_land_km2": classified_area,
                    "scored_land_km2": denominator, "scored_share": denominator / area,
                    "cells": cells,
                    "scored_cells": sums(scored > 0).astype(int),
                }
                for metric, values in (("bii", scores.bii), ("abundance", scores.abundance),
                                       ("composition", scores.composition)):
                    numerator = sums(np.where(scored > 0, values[:, i], 0) * scored)
                    data[metric] = np.divide(numerator, denominator, out=np.full(count, np.nan),
                                             where=denominator > 0)
                tables.append(pd.DataFrame(data))
        return pd.concat(tables, ignore_index=True)


def with_baseline_change(table: pd.DataFrame) -> pd.DataFrame:
    keys = ["scenario", "geography", "region", "taxon"]
    baseline = table.loc[table["year"] == YEARS[0], [*keys, "bii"]].rename(columns={"bii": "bii_2010"})
    result = table.merge(baseline, on=keys, how="left", validate="many_to_one", sort=False)
    result["bii_change_pp_from_2010"] = 100 * (result["bii"] - result["bii_2010"])
    return result


def reaggregate(files: list[Path], geographies: tuple[str, ...]) -> pd.DataFrame:
    tables = []
    for file in files:
        with netCDF4.Dataset(file) as ds:
            cells = {name: ds[name][:] for name in ("continent", "aez", "country", "eppa_region_id")}
            aggregator = Aggregator(pd.DataFrame(cells), geographies)
            taxa = tuple(ds["taxon"][:])
            for i, year in enumerate(ds["year"][:]):
                scores, land_area, classified = load_year(ds, i)
                tables.append(aggregator.summarize(scores, land_area, classified, taxa, ds.scenario, int(year)))
    if not tables:
        raise ValueError("No completed score files to aggregate")
    return with_baseline_change(pd.concat(tables, ignore_index=True))


def export_year(file: Path, year: int, cell_ids: list[int] | None) -> pd.DataFrame:
    with netCDF4.Dataset(file) as ds:
        index = int(np.flatnonzero(ds["year"][:] == year).item())
        all_ids = ds["cell_id"][:]
        select = np.isin(all_ids, cell_ids) if cell_ids else slice(None)
        if cell_ids and len(np.unique(cell_ids)) != np.count_nonzero(select):
            raise ValueError("One or more requested cell IDs are outside the modeled land domain")
        names = ("cell_id", "latitude", "longitude", "aez", "country", "continent", "eppa_region_id")
        cells = {name: ds[name][:][select] for name in names}
        scores = {name: ds[name][index].filled(np.nan)[:, select] for name in SCORE_VARIABLES}
        baseline = ds["bii"][0].filled(np.nan)[:, select]
        return pd.concat([
            pd.DataFrame({
                "scenario": ds.scenario, "year": year, "coefficient_mode": ds.coefficient_mode,
                "crosswalk": ds.crosswalk, "taxon": taxon,
                **cells, **{name: values[i] for name, values in scores.items()},
                "modeled_land_area_km2": ds["modeled_land_area_km2"][index][select],
                "classified_land_area_km2": ds["classified_land_area_km2"][index][select],
                "bii_change_pp_from_2010": 100 * (scores["bii"][i] - baseline[i]),
            })
            for i, taxon in enumerate(ds["taxon"][:])
        ], ignore_index=True)

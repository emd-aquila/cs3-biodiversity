"""Read and reconcile Kanishka's Demeter snapshots and transition records."""

import re
from collections.abc import Iterator
from dataclasses import dataclass
from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd

PROJECT = Path(__file__).resolve().parents[1]
REPO = PROJECT.parent
LAND_ALLOCATION = REPO / "00_land_allocation"
DELIVERIES = {name: LAND_ALLOCATION / f"{name}_Demeter_runs" for name in ("initial", "updated")}
DEFAULT_DELIVERY = "updated"
INPUT = DELIVERIES[DEFAULT_DELIVERY]
OUTPUT = PROJECT / "output"
YEARS = tuple(range(2010, 2051, 5))
LAT = np.arange(89.75, -90, -0.5)
LON = np.arange(-179.75, 180, 0.5)
SHAPE = (LAT.size, LON.size)
CELL_COUNT = LAT.size * LON.size
PFTS = ("pdr", "wht", "gro", "v_f", "osd", "c_b", "pfb", "ocr", "grass", "fors", "other", "bio")
PFT_INDEX = {name: index for index, name in enumerate(PFTS)}
UPDATED_PFTS = (*PFTS[:10], "managed_forest", "grazed_pasture", *PFTS[10:])
DELIVERY_CLASSES = {"initial": PFTS, "updated": UPDATED_PFTS}
CELL_AREA_BY_ROW = (
    6371.0**2 * np.deg2rad(0.5)
    * (np.sin(np.deg2rad(LAT + 0.25)) - np.sin(np.deg2rad(LAT - 0.25)))
)
RUN_NAME = re.compile(r"lnd_area_proj_(\d{2})_.+")
RUN_TIMESTAMP = re.compile(r"_\d{4}-\d{2}-\d{2}_\d{2}h\d{2}m\d{2}s$")
# The column order and fixed-width strings come from the original converter.
TRANSITION_DTYPE = np.dtype([
    ("lat", "<f4"), ("lon", "<f4"), ("region_id", "<i4"), ("metric_id", "<i4"),
    ("sqkm_change", "<f4"), ("sce", "S32"), ("year", "<i4"), ("from_v", "S32"), ("to_v", "S32"),
])


@dataclass(frozen=True)
class Run:
    scenario: str
    number: str
    directory: Path
    delivery: str = "initial"

    @property
    def classes(self) -> tuple[str, ...]:
        return DELIVERY_CLASSES[self.delivery]

    def stock(self, year: int) -> Path:
        return self.directory / "spatial_landcover_netcdf" / f"_demeter_{self.scenario}_{year}.nc"

    def transition(self, year: int) -> Path:
        return self.directory / "transition_tabular" / f"lc_transitions_{year}_{self.scenario}.dat"


@dataclass(frozen=True)
class Stock:
    fractions: np.ndarray
    water: np.ndarray
    region: np.ndarray
    basin: np.ndarray
    max_closure_error: float
    classes: tuple[str, ...] = PFTS

    def fraction(self, class_name: str) -> np.ndarray:
        return self.fractions[self.classes.index(class_name)]

    @property
    def land_fraction(self) -> np.ndarray:
        return self.fractions.sum(axis=0)

    @property
    def land_cells(self) -> np.ndarray:
        return np.flatnonzero(self.land_fraction > 0)


def stock_fields(ds: netCDF4.Dataset) -> dict:
    metadata = {"latitude", "longitude", "basin_id", "region_id", "water"}
    layers = [layer for key, layer in ds.variables.items() if key not in metadata]
    fields = {getattr(layer, "long_name", layer.name): layer for layer in layers}
    if len(fields) != len(layers):
        raise ValueError(f"Duplicate Demeter class labels in {ds.filepath()}")
    return fields


def discover(root: Path = INPUT, delivery: str | None = None) -> list[Run]:
    runs = []
    for directory in sorted(root.glob("lnd_area_proj_*")):
        scenario = RUN_TIMESTAMP.sub("", directory.name)
        match = RUN_NAME.fullmatch(scenario)
        if not directory.is_dir() or not match:
            raise ValueError(f"Unexpected Demeter run directory {directory}")
        run = Run(scenario, match[1], directory)
        for suffix, getter in (("nc", run.stock), ("dat", run.transition)):
            expected = {getter(year) for year in YEARS}
            actual = set(next(iter(expected)).parent.glob(f"*.{suffix}"))
            if expected != actual:
                raise ValueError(f"{scenario} {suffix}: missing {sorted(expected - actual)}, extra {sorted(actual - expected)}")
        with netCDF4.Dataset(run.stock(YEARS[0])) as ds:
            fields = stock_fields(ds)
        detected = next((name for name, classes in DELIVERY_CLASSES.items() if fields.keys() == set(classes)), None)
        if detected is None or (delivery is not None and detected != delivery):
            raise ValueError(f"{scenario} has unexpected classes for {delivery or 'a Demeter delivery'}: {sorted(fields)}")
        delivery = detected
        runs.append(Run(scenario, run.number, directory, delivery))
    if not runs or len({run.number for run in runs}) != len(runs):
        raise ValueError(f"Expected one delivery per scenario number in {root}")
    return runs


def select_runs(runs: list[Run], selectors: list[str] | None) -> list[Run]:
    if not selectors:
        return runs
    selected = set()
    for value in selectors:
        match = next((run for run in runs if value in (run.number, run.scenario)), None)
        if match is None:
            raise ValueError(f"No scenario matches {value!r}. Use a two-digit number or the full scenario name.")
        selected.add(match)
    return [run for run in runs if run in selected]


def read_stock(run: Run, year: int) -> Stock:
    path = run.stock(year)
    with netCDF4.Dataset(path) as ds:
        if ds.scenario_name != run.scenario:
            raise ValueError(f"NetCDF scenario name disagrees with {path}")
        if not (np.array_equal(ds["latitude"][:], LAT) and np.array_equal(ds["longitude"][:], LON)):
            raise ValueError(f"Unexpected half-degree grid in {path}")
        fields = stock_fields(ds)
        if fields.keys() != set(run.classes):
            raise ValueError(f"Unexpected Demeter classes in {path}: {sorted(fields)}")

        def read(layer):
            if layer.dimensions != ("latitude", "longitude"):
                raise ValueError(f"Unexpected dimensions for {layer.name} in {path}")
            return layer[:].astype(np.float64).filled(np.nan).reshape(-1)

        fractions = np.stack([read(fields[class_name]) for class_name in run.classes])
        water = read(ds["water"])
        region = read(ds["region_id"])
        basin = read(ds["basin_id"])

    active = np.isfinite(region)
    if not active.any() or not (
        np.array_equal(np.isfinite(water), active)
        and np.array_equal(np.isfinite(basin), active)
        and np.all(np.isfinite(fractions) == active)
    ):
        raise ValueError(f"Inconsistent layer masks in {path}")
    if not all(np.all(values[active] == np.rint(values[active])) for values in (region, basin)):
        raise ValueError(f"Non-integer region or basin identifier in {path}")
    if min(fractions[:, active].min(), water[active].min()) < -1e-7:
        raise ValueError(f"Negative land or water fraction in {path}")
    fractions[:, ~active] = 0
    closure = np.max(np.abs(fractions[:, active].sum(axis=0) + water[active] - 1))
    if closure > 1e-6:
        raise ValueError(f"Land and water fractions fail area closure in {path}: {closure:g}")
    return Stock(np.maximum(fractions, 0), np.clip(water, 0, 1), region, basin, float(closure), run.classes)


def decode_transitions(path: Path, scenario: str, year: int, classes: tuple[str, ...] = PFTS) -> pd.DataFrame:
    if path.stat().st_size % TRANSITION_DTYPE.itemsize:
        raise ValueError(f"Partial transition record in {path}")
    raw = np.fromfile(path, dtype=TRANSITION_DTYPE)
    # The on-disk label may be truncated. The file pair supplies the full name.
    if len(raw) and not (np.all(raw["sce"] == scenario.encode("ascii")[:32]) and np.all(raw["year"] == year)):
        raise ValueError(f"Transition scenario or year disagrees with {path}")
    areas = raw["sqkm_change"].astype(np.float64)
    if not np.isfinite(areas).all() or np.any(areas < 0):
        raise ValueError(f"Invalid transition area in {path}")
    lat = raw["lat"].astype(np.float64)
    lon = raw["lon"].astype(np.float64)
    if not np.all(np.isfinite(lat) & np.isfinite(lon) & (np.abs(lat) <= 90) & (np.abs(lon) <= 180)):
        raise ValueError(f"Invalid transition coordinates in {path}")
    row = np.rint((LAT[0] - lat) * 2).astype(np.int32)
    col = np.rint((lon - LON[0]) * 2).astype(np.int32)
    if not (np.all((row >= 0) & (row < LAT.size) & (col >= 0) & (col < LON.size))
            and np.array_equal(LAT[row], lat) and np.array_equal(LON[col], lon)):
        raise ValueError(f"Off-grid transition coordinates in {path}")
    source = np.char.decode(raw["from_v"], "utf-8")
    target = np.char.decode(raw["to_v"], "utf-8")
    if np.any(source == target) or not set(np.unique(np.r_[source, target])) <= set(classes):
        raise ValueError(f"Unexpected transition endpoints in {path}")
    return pd.DataFrame({
        "scenario": scenario, "year": year, "cell_id": row * LON.size + col,
        "latitude": lat, "longitude": lon, "region_id": raw["region_id"],
        "metric_id": raw["metric_id"], "from_class": source, "to_class": target,
        "area_km2": areas,
    })


def pivot_transitions(transitions: pd.DataFrame) -> pd.DataFrame:
    """Kanishka's wide pivot with exact grid coordinates."""
    table = transitions.assign(transition=transitions["from_class"] + " to " + transitions["to_class"])
    return table.pivot_table(
        index=["latitude", "longitude"], columns="transition", values="area_km2",
        aggfunc="sum", fill_value=0,
    ).reset_index()


def transition_net(transitions: pd.DataFrame, stock: Stock) -> np.ndarray:
    cells = transitions["cell_id"].to_numpy()
    if not (np.array_equal(stock.region[cells], transitions["region_id"])
            and np.array_equal(stock.basin[cells], transitions["metric_id"])):
        raise ValueError("Transition geography disagrees with the paired NetCDF snapshot")
    areas = transitions["area_km2"].to_numpy()
    indices = {name: index for index, name in enumerate(stock.classes)}
    source = transitions["from_class"].map(indices).to_numpy() * CELL_COUNT + cells
    target = transitions["to_class"].map(indices).to_numpy() * CELL_COUNT + cells
    length = len(stock.classes) * CELL_COUNT
    delta = np.bincount(target.astype(int), weights=areas, minlength=length)
    delta -= np.bincount(source.astype(int), weights=areas, minlength=length)
    return delta.reshape(len(stock.classes), CELL_COUNT)


def transition_area_scale(reference: Run) -> float:
    """Use one BAU comparison to calibrate the binary area convention."""
    area = np.repeat(CELL_AREA_BY_ROW, LON.size)
    base = read_stock(reference, 2010)
    next_stock = read_stock(reference, 2015)
    reference_flows = decode_transitions(reference.transition(2015), reference.scenario, 2015, reference.classes)
    map_change = (next_stock.fractions - base.fractions) * area
    flow_change = transition_net(reference_flows, next_stock)
    factor = np.sum(map_change * flow_change) / np.sum(map_change**2)
    if not (0.98 <= factor <= 1.02):
        raise ValueError(f"Unexpected transition-to-map area scale: {factor:g}")
    return float(factor)


def audit(runs: list[Run], reference: Run) -> Iterator[tuple[dict, pd.DataFrame, pd.DataFrame]]:
    area = np.repeat(CELL_AREA_BY_ROW, LON.size)
    # Use the established grid-area factor for the updated delivery. Its
    # binary flows cannot calibrate against the full stock change.
    factor = transition_area_scale(reference) if reference.delivery == "initial" else 0.995501558
    flow_keys = ["scenario", "year", "region_id", "from_class", "to_class"]
    for run in runs:
        prior = None
        for year in YEARS:
            stock = read_stock(run, year)
            flows = decode_transitions(run.transition(year), run.scenario, year, run.classes)
            net = transition_net(flows, stock)
            gross = float(flows["area_km2"].sum())
            worst, relative = np.nan, np.nan
            status = "opening_stock_unavailable"
            by_class = pd.DataFrame({
                "delivery": run.delivery, "scenario": run.scenario, "year": year,
                "demeter_class": stock.classes, "stock_area_km2": stock.fractions @ area,
                "binary_net_km2": net.sum(axis=1),
                "snapshot_net_km2": np.nan,
                "max_abs_cell_residual_km2": np.nan,
                "l1_cell_residual_km2": np.nan,
            })
            if prior is not None:
                expected = (stock.fractions - prior.fractions) * (area * factor)
                residual = np.abs(expected - net)
                worst = float(residual.max())
                relative = float(residual.sum() / gross) if gross else float(residual.sum() > 0)
                by_class["snapshot_net_km2"] = expected.sum(axis=1)
                by_class["max_abs_cell_residual_km2"] = residual.max(axis=1)
                by_class["l1_cell_residual_km2"] = residual.sum(axis=1)
                status = "reconciled"
                if worst > 0.01 or relative > 1e-4:
                    status = "unreconciled"
                    if run.delivery == "initial":
                        raise ValueError(f"Transition reconciliation failed for {run.scenario} {year}: "
                                         f"max {worst:g} km², relative L1 {relative:g}")
            yield ({
                "delivery": run.delivery, "scenario": run.scenario, "year": year, "status": status,
                "records": len(flows), "gross_transition_km2": gross,
                "max_fraction_closure_error": stock.max_closure_error, "area_scale": factor,
                "max_abs_residual_km2": worst, "l1_residual_over_gross": relative,
                "modeled_land_km2": float(stock.land_fraction @ area),
                "other_land_km2": float(stock.fraction("other") @ area),
                "positive_land_cells": int(stock.land_cells.size),
            }, flows.groupby(flow_keys, as_index=False)["area_km2"].sum(), by_class)
            prior = stock

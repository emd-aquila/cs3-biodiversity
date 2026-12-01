"""Inputs for a sequence of independent, split-class Demeter products."""

import hashlib
import re
from dataclasses import dataclass
from functools import lru_cache
from pathlib import Path

import geopandas as gpd
import netCDF4
import numpy as np

from ...code.crosswalk import AEZ_SHAPEFILE, CROPS, mixture, unit_geography
from ...code.inputs import LAT, LON, SHAPE, stock_fields
from ...code.products import atomic_output

TESTING_DIR = Path(__file__).resolve().parents[1]
SEED_FILE = TESTING_DIR / "input" / "luh2_v2h_2010.nc"
LAYERS = ("primf", "secdf", "primn", "secdn")
GROUPS = ("forest", "grassland", "plantation", "pasture", "cropland", "other", "water")
DEFAULT_MAP = {
    **dict.fromkeys(CROPS, "cropland"),
    "fors": "forest",
    "grass": "grassland",
    "managed_forest": "plantation",
    "grazed_pasture": "pasture",
    "other": "other",
}


def sha256(path):
    with path.open("rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


@dataclass
class Product:
    scenario: str
    classes: tuple
    snapshots: dict
    transitions: dict

    def stock(self, year):
        return self.snapshots[year]


def discover(paths, mapping, step, snapshots_only):
    for path in paths:
        if not path.is_dir():
            raise ValueError(f"Missing input directory {path}")
        folders = (
            [path]
            if (path / "spatial_landcover_netcdf").is_dir()
            else sorted(p.parent for p in path.glob("*/spatial_landcover_netcdf") if p.is_dir())
        )
        if not folders:
            raise ValueError(f"No spatial_landcover_netcdf directory in {path} or its children")
        for folder in folders:
            snapshots = {}
            for file in sorted((folder / "spatial_landcover_netcdf").glob("*.nc")):
                match = re.search(r"(\d{4})\.nc$", file.name)
                if not match or int(match[1]) in snapshots:
                    raise ValueError(f"Expected one snapshot ending in a four-digit year per step: {file}")
                snapshots[int(match[1])] = file
            years = sorted(snapshots)
            if not years or years != list(range(2010, years[-1] + 1, step)):
                raise ValueError(
                    f"Expected snapshots starting in 2010 every {step} years in {folder}: {years}"
                )
            with netCDF4.Dataset(snapshots[2010]) as ds:
                name = ds.scenario_name
                classes = tuple(stock_fields(ds))
            if not re.fullmatch(r"[\w.-]+", name) or name in (".", ".."):
                raise ValueError(f"Unsafe scenario name {name!r} in {folder}")
            unknown = set(classes) - mapping.keys()
            if unknown:
                raise ValueError(f"Supply [classes] entries in --class-map for {sorted(unknown)}")
            groups = {mapping[c] for c in classes}
            if not {"forest", "grassland", "pasture", "plantation"} <= groups:
                raise ValueError(
                    f"{name} must identify natural forest/grassland and separate managed forest/pasture"
                )
            transitions = {}
            if not snapshots_only:
                for file in sorted((folder / "transition_tabular").glob("*.dat")):
                    match = re.fullmatch(r"lc_transitions_(\d{4})_.+\.dat", file.name)
                    if not match or int(match[1]) in transitions or int(match[1]) not in snapshots:
                        raise ValueError(f"Unexpected or duplicate transition file {file}")
                    transitions[int(match[1])] = file
                missing = set(years[1:]) - transitions.keys()
                if missing:
                    raise ValueError(
                        f"Missing ending-year transition files for {name}: {sorted(missing)}. "
                        "Use --snapshots-only to infer net changes for the entire run."
                    )
            yield Product(name, classes, dict(sorted(snapshots.items())), transitions)


def read_seed(path):
    with netCDF4.Dataset(path) as ds:
        time = ds["time"]
        origin = re.fullmatch(r"years since (\d+)-01-01(?: .*)?", time.units)
        if not origin:
            raise ValueError(f"Unrecognized annual LUH2 time axis in {path}")
        indexes = np.flatnonzero(time[:] + int(origin[1]) == 2010)
        if indexes.size != 1:
            raise ValueError(f"Expected one 2010 LUH2 layer in {path}")
        lat, lon = ds["lat"][:], ds["lon"][:]
        if not (
            np.array_equal(lat, (LAT[:, None] + [0.125, -0.125]).ravel())
            and np.array_equal(lon, (LON[:, None] + [-0.125, 0.125]).ravel())
        ):
            raise ValueError("Expected LUH2 quarter-degree cells nested inside the Demeter half-degree grid")
        layers = {}
        for key in LAYERS:
            var = ds[key]
            if var.dimensions != ("time", "lat", "lon"):
                raise ValueError(f"Unexpected LUH2 dimensions for {key}")
            values = var[indexes[0]].astype("f8")
            data = values.compressed()
            if not np.all(np.isfinite(data) & (data >= 0) & (data <= 1.000001)):
                raise ValueError(f"Invalid LUH2 {key} fraction")
            layers[key] = values
        masks = [np.ma.getmaskarray(v) for v in layers.values()]
        if any(not np.array_equal(masks[0], mask) for mask in masks[1:]):
            raise ValueError("Inconsistent LUH2 vegetation layer masks")
        return lat, lon, layers


def prepare_seed(source, output):
    if source.resolve() == output.resolve():
        raise ValueError("Choose a different destination for the four-layer 2010 extract")
    lat, lon, layers = read_seed(source)
    with atomic_output(output) as path, netCDF4.Dataset(path, "w") as ds:
        ds.source_file = source.name
        ds.source_sha256 = sha256(source)
        ds.source_url = "https://luh.umd.edu/LUH2/LUH2_v2h/states.nc"
        for axis, values in (("time", [0]), ("lat", lat), ("lon", lon)):
            ds.createDimension(axis, len(values))
            ds.createVariable(axis, "f8", (axis,))[:] = values
        ds["time"].units = "years since 2010-01-01"
        ds["lat"].units, ds["lon"].units = "degrees_north", "degrees_east"
        for key, values in layers.items():
            var = ds.createVariable(key, "f4", ("time", "lat", "lon"), zlib=True, fill_value=1e20)
            var.units = "1"
            var[0] = values


def seed_areas(path):
    lat, _, layers = read_seed(path)
    band = np.sin(np.deg2rad(lat + 0.125)) - np.sin(np.deg2rad(lat - 0.125))
    # Constant longitude width and Earth-radius factors cancel in all ratios.
    return np.stack(
        [
            (layers[key].filled(0) * band[:, None]).reshape(SHAPE[0], 2, SHAPE[1], 2).sum(axis=(1, 3))
            for key in LAYERS
        ]
    )


@lru_cache(maxsize=2)
def zone_lookup(ids_bytes):
    ids = np.frombuffer(ids_bytes, dtype="i8")
    row, col = np.divmod(ids, LON.size)
    points = gpd.GeoDataFrame(geometry=gpd.points_from_xy(LON[col], LAT[row]), crs=4326)
    zones = gpd.read_file(AEZ_SHAPEFILE, columns=["AEZ"]).to_crs(4326).rename(columns={"AEZ": "aez"})
    zones.geometry = zones.geometry.make_valid()
    return unit_geography(points, zones, "aez")[0]


def opening_seed(areas, ids, zones, land):
    shares = np.zeros((2, len(ids)))
    sources = np.full((2, len(ids)), "no_opening_land", dtype=object)
    if not land.any():
        return shares, sources
    for group, pair in enumerate((areas[:2], areas[2:])):
        domain = ids[land]
        if pair.reshape(2, -1)[:, domain].sum() <= 1e-15:
            # Regional products can contain no matching LUH2 class at all.
            # Pool globally as a last resort, retaining neighborhood estimates.
            world = np.arange(pair[0].size)
            world_zones = np.full(world.size, "Unassigned", dtype=object)
            seed = mixture(pair, world, world_zones)
            shares[group, land] = seed.shares[domain, 0]
            labels = seed.source[domain]
            sources[group, land] = np.where(labels == "domain", "global", labels)
            continue
        seed = mixture(pair, domain, zones[land])
        shares[group, land] = seed.shares[:, 0]
        sources[group, land] = seed.source
    return shares, sources

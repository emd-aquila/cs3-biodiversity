"""Self-describing cell stocks, scores and sparse directed transition records."""

import numpy as np

from ...code.crosswalk import CLASSES
from ...code.inputs import LAT, LON
from ...code.products import SCORE_VARIABLES, _float_variable, save_year
from .inputs import GROUPS
from .transitions import PRESSURES, UNSCORED, tagged_flows

NATURAL = ("primary_forest", "secondary_forest", "primary_grassland", "secondary_grassland")


def initialize_cells(ds, years, ids, area, zones, sources, taxa):
    for key, values in (("year", years), ("taxon", taxa), ("pressure_class", CLASSES)):
        ds.createDimension(key, len(values))
        dtype = "i4" if key == "year" else str
        ds.createVariable(key, dtype, (key,))[:] = np.array(values, dtype=int if key == "year" else object)
    ds.createDimension("cell", len(ids))
    row, col = np.divmod(ids, LON.size)
    for key, dtype, values in (
        ("cell_id", "i4", ids),
        ("latitude", "f8", LAT[row]),
        ("longitude", "f8", LON[col]),
        ("cell_area_km2", "f8", area),
        ("aez", str, zones),
        ("forest_seed_source", str, sources[0]),
        ("grassland_seed_source", str, sources[1]),
    ):
        ds.createVariable(key, dtype, ("cell",))[:] = values
    for name in (
        *NATURAL,
        "other",
        "water",
        "modeled_land_area_km2",
        "classified_land_area_km2",
        "pressure_fraction",
        *SCORE_VARIABLES,
        *(
            f"{origin}_{component}_numerator_change"
            for origin in ("reported", "inferred")
            for component in ("abundance", "composition")
        ),
    ):
        dims = ("year", "cell")
        if name == "pressure_fraction":
            dims = ("year", "pressure_class", "cell")
        elif name in SCORE_VARIABLES or name.endswith("_change"):
            dims = ("year", "taxon", "cell")
        var = _float_variable(ds, name, dims, "km2" if name.endswith("km2") else "1")
        if name in (*NATURAL, "other", "water", "pressure_fraction"):
            var.long_name = f"{name}, fraction of the whole Demeter cell"
        if name.endswith("_change"):
            var.long_name = "Interval change in the whole-cell fraction-weighted component numerator"


def write_stock(ds, index, totals, primary, pressures, scores, land_area, classified_area):
    for key, values in zip(NATURAL, (primary[0], totals[0] - primary[0], primary[1], totals[1] - primary[1])):
        ds[key][index] = values
    ds["other"][index] = totals[-2]
    ds["water"][index] = totals[-1]
    save_year(ds, index, scores, land_area, classified_area, pressures)


FIELDS = (
    "year",
    "cell_id",
    "origin",
    "from_land_use",
    "to_land_use",
    "from_pressure",
    "to_pressure",
    "area_km2",
)


def initialize_ledger(ds):
    ds.createDimension("event", None)
    for key in FIELDS:
        dtype = "f8" if key == "area_km2" else "i4" if key in ("year", "cell_id") else "i1"
        var = ds.createVariable(key, dtype, ("event",), zlib=True, complevel=2, chunksizes=(32768,))
        if key == "origin":
            meanings = ("reported", "inferred")
        elif key.endswith("land_use"):
            meanings = GROUPS
        elif key.endswith("pressure"):
            meanings = PRESSURES
        else:
            continue
        var.flag_values = np.arange(len(meanings), dtype="i1")
        var.flag_meanings = " ".join(meanings)
    ds["area_km2"].units = "km2"
    ds["year"].long_name = "End year of the interval"
    ds["area_km2"].long_name = "Transition area on the spherical Demeter snapshot area basis"


def write_flows(ds, year, origin, flows, removed_share, opening_share, ids, area):
    net = np.zeros((len(ids), len(CLASSES)))
    chunks = [[] for _ in FIELDS]
    for source, target, start, end, cells, amounts in tagged_flows(flows, removed_share, opening_share):
        if start != end:
            if start != UNSCORED:
                net[cells, start] -= amounts
            if end != UNSCORED:
                net[cells, end] += amounts
        columns = (year, ids[cells], origin, source, target, start, end, amounts * area[cells])
        for parts, values in zip(chunks, columns):
            parts.append(np.broadcast_to(values, len(cells)))
    if chunks[0]:
        offset = len(ds.dimensions["event"])
        for name, parts in zip(FIELDS, chunks):
            values = np.concatenate(parts)
            ds[name][offset : offset + len(values)] = values
    return net

"""Seed and track candidate primary forest through gross Demeter flows."""

from pathlib import Path

import netCDF4
import numpy as np
import pandas as pd

from .crosswalk import CROPS, LUH2, Context
from .inputs import (
    LAT,
    LON,
    PFT_INDEX,
    PFTS,
    YEARS,
    Run,
    decode_transitions,
    read_stock,
    transition_area_scale,
)
from .products import write_csv

FOREST = PFT_INDEX["fors"]


def luh2_primary_seed(cells: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Use the 1990–2010 minimum of modeled primary forest at 0.25°."""
    with netCDF4.Dataset(LUH2) as ds:
        latitude = ds["lat"][:].filled(np.nan)
        longitude = ds["lon"][:].filled(np.nan)
        if not (np.array_equal(latitude, (LAT[:, None] + [0.125, -0.125]).ravel())
                and np.array_equal(longitude, (LON[:, None] + [-0.125, 0.125]).ravel())
                and ds["time"].units.startswith("years since 850-01-01")):
            raise ValueError("LUH2 grid or time origin is incompatible with the forest-history baseline")
        time = ds["time"][:].filled(np.nan)
        indexes = np.flatnonzero((time >= 1990 - 850) & (time <= 2010 - 850))
        if not np.array_equal(time[indexes], np.arange(1990, 2011) - 850):
            raise ValueError("Forest-history seeding needs the 21 annual LUH2 snapshots from 1990 to 2010")

        def read(name, index):
            return ds[name][index].astype(np.float64).filled(0)

        primary = read("primf", indexes[0])
        persistent = primary.copy()
        for index in indexes[1:]:
            primary = read("primf", index)
            np.minimum(persistent, primary, out=persistent)
        secondary = read("secdf", indexes[-1])

    area = np.sin(np.deg2rad(latitude + 0.125)) - np.sin(np.deg2rad(latitude - 0.125))

    def aggregate(fractions):
        return (fractions * area[:, None]).reshape(LAT.size, 2, LON.size, 2).sum(axis=(1, 3)).ravel()[cells]

    numerator = aggregate(persistent)
    denominator = aggregate(primary + secondary)
    evidence = denominator > 1e-15
    share = np.divide(numerator, denominator, out=np.zeros_like(numerator), where=evidence)
    if not np.all(np.isfinite(share) & (0 <= share) & (share <= 1 + 1e-12)):
        raise ValueError("Invalid LUH2 primary forest fraction")
    source = np.where(evidence, "luh2_1990_2010", "no_luh2_forest_area").astype(object)
    return np.minimum(share, 1), source


def forest_seed(cells: np.ndarray, external_file: Path | None) -> tuple[np.ndarray, np.ndarray]:
    shares, sources = luh2_primary_seed(cells)
    if external_file is None:
        return shares, sources
    data = pd.read_csv(external_file)
    if not {"cell_id", "primary_share"} <= set(data):
        raise ValueError("Primary forest seed must contain cell_id and primary_share")
    index = pd.Index(cells).get_indexer(data["cell_id"])
    overrides = pd.to_numeric(data["primary_share"], errors="coerce").to_numpy()
    if (index < 0).any() or pd.Index(index).has_duplicates:
        raise ValueError("Primary forest seed has unknown or repeated cell IDs")
    if not np.all(np.isfinite(overrides) & (0 <= overrides) & (overrides <= 1)):
        raise ValueError("Primary forest seed shares must be finite and between zero and one")
    shares[index] = overrides
    sources[index] = f"external:{external_file.name}"
    return shares, sources


def advance_forest(opening_forest: np.ndarray, opening_primary: np.ndarray, clearing: np.ndarray,
                   inflow: np.ndarray, ending_forest: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Clearing removes opening stock proportionally. All new forest is secondary."""
    total_clearing = clearing.sum(axis=1)
    stock_residual = np.abs(opening_forest + inflow - total_clearing - ending_forest)
    if not np.all(stock_residual <= 0.01):
        raise ValueError(f"Forest flow does not reconcile to the snapshot: {stock_residual.max():g} km²")
    exposure = np.maximum(opening_forest, total_clearing)
    share = np.divide(opening_primary, exposure, out=np.zeros_like(opening_primary), where=exposure > 0)
    total_primary_loss = total_clearing * share
    # Reconcile minor differences in the recorded area convention when all
    # closing forest is primary. Attribute roundoff only where there is outflow.
    closing = np.clip(opening_primary - total_primary_loss, 0, ending_forest)
    delta = opening_primary - closing
    if not np.all((delta <= total_clearing + 0.01) & (closing <= opening_primary)):
        raise ValueError("Primary-forest stock violated the clearing balance")
    adjusted_share = np.divide(delta, total_clearing, out=np.zeros_like(delta), where=total_clearing > 0)
    primary_clearing = clearing * np.minimum(adjusted_share, 1)[:, None]
    if not np.allclose(primary_clearing.sum(axis=1), delta, rtol=0, atol=0.01):
        raise ValueError("Primary forest loss could not be attributed to recorded clearing")
    return closing, primary_clearing


def _forest_flows(run: Run, year: int, cells: np.ndarray, scale: float) -> tuple[np.ndarray, np.ndarray]:
    flows = decode_transitions(run.transition(year), run.scenario, year)
    to_forest = flows.loc[flows["to_class"] == "fors"]
    from_forest = flows.loc[flows["from_class"] == "fors"]
    new = to_forest.groupby("cell_id")["area_km2"].sum().reindex(cells, fill_value=0).to_numpy()
    cleared = from_forest.groupby(["cell_id", "to_class"])["area_km2"].sum().unstack(fill_value=0)
    cleared = cleared.reindex(index=cells, columns=PFTS, fill_value=0).to_numpy()
    return cleared / scale, new / scale


def _summarize(cells: pd.DataFrame, values: dict[str, np.ndarray]) -> pd.DataFrame:
    data = pd.DataFrame(values)
    tables = [pd.DataFrame({"region": ["Global"], **{k: [v.sum()] for k, v in values.items()}})
              .assign(geography="global")]
    for key in ("aez", "country"):
        grouped = data.groupby(cells[key].rename("region"), sort=True).sum().reset_index()
        tables.append(grouped.assign(geography=key))
    return pd.concat(tables, ignore_index=True)


def _clearing_records(context: Context, clearing: np.ndarray, primary: np.ndarray,
                      scenario: str, year: int) -> pd.DataFrame:
    row, destination = np.nonzero(clearing > 0)
    pft = np.asarray(PFTS)[destination]
    primary_out = primary[row, destination]
    return pd.DataFrame({
        "scenario": scenario, "year": year, "cell_id": context.ids[row], "to_demeter_class": pft,
        "to_predicts_class": np.select(
            (np.isin(pft, CROPS), pft == "grass"), ("cropland", "pasture"), default="unscored",
        ),
        "primary_minimal_to_km2": primary_out,
        "secondary_to_km2": clearing[row, destination] - primary_out,
    })


def _regional_clearing(cells: pd.DataFrame, ledger: pd.DataFrame) -> pd.DataFrame:
    fields = ["scenario", "year", "to_demeter_class", "to_predicts_class"]
    measures = ["primary_minimal_to_km2", "secondary_to_km2"]
    with_geography = ledger.merge(cells[["cell_id", "aez", "country"]], on="cell_id", validate="many_to_one")
    tables = [ledger.groupby(fields, as_index=False)[measures].sum().assign(geography="global", region="Global")]
    for key in ("aez", "country"):
        table = with_geography.groupby([*fields, key], as_index=False)[measures].sum()
        tables.append(table.rename(columns={key: "region"}).assign(geography=key))
    return pd.concat(tables, ignore_index=True)


def track_forest(context: Context, runs: list[Run], reference: Run, output: Path,
                 seed_file: Path | None) -> dict[str, np.ndarray]:
    seeds, sources = forest_seed(context.ids, seed_file)
    write_csv(pd.DataFrame({"cell_id": context.ids, "primary_share": seeds, "seed_source": sources}),
              output / "forest" / "opening_primary_share.csv")
    scale = transition_area_scale(reference)
    histories = {}
    stocks, ledgers = [], []
    for run in runs:
        print(f"Tracking primary forest · {run.scenario}", flush=True)
        opening_forest = read_stock(run, YEARS[0]).fractions[FOREST, context.ids] * context.cell_area
        opening_primary = opening_forest * seeds
        history = [opening_primary / context.cell_area]
        run_flows = []
        stocks.append(_summarize(context.cells, {
            "primary_forest_km2": opening_primary,
            "secondary_forest_km2": opening_forest - opening_primary,
        }).assign(scenario=run.scenario, year=YEARS[0]))
        for year in YEARS[1:]:
            ending_forest = read_stock(run, year).fractions[FOREST, context.ids] * context.cell_area
            clearing, influx = _forest_flows(run, year, context.ids, scale)
            ending_primary, primary_clearing = advance_forest(
                opening_forest, opening_primary, clearing, influx, ending_forest,
            )
            history.append(ending_primary / context.cell_area)
            stocks.append(_summarize(context.cells, {
                "primary_forest_km2": ending_primary,
                "secondary_forest_km2": ending_forest - ending_primary,
            }).assign(scenario=run.scenario, year=year))
            run_flows.append(_clearing_records(context, clearing, primary_clearing, run.scenario, year))
            opening_forest, opening_primary = ending_forest, ending_primary
        histories[run.scenario] = np.stack(history)
        ledger = pd.concat(run_flows, ignore_index=True)
        write_csv(ledger, output / "forest" / "clearing_cells" / f"{run.scenario}.csv.gz")
        ledgers.append(_regional_clearing(context.cells, ledger))
    write_csv(pd.concat(stocks, ignore_index=True), output / "forest" / "stocks_by_region.csv")
    write_csv(pd.concat(ledgers, ignore_index=True), output / "forest" / "clearing_by_origin_and_destination.csv")
    return histories

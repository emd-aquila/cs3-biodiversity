"""Georeferenced cell maps and comparable publication previews."""

from pathlib import Path

import geopandas as gpd
import netCDF4
import numpy as np
import pandas as pd
import rasterio
from rasterio.transform import from_origin

from .coefficients import ALL_TAXA, POOLED
from .crosswalk import PROFILE_LABELS, geography_polygons
from .inputs import CELL_COUNT, SHAPE, YEARS, Run
from .products import atomic_output

HEADLINES = (ALL_TAXA, POOLED)
NODATA = -9999.0
MODE_LABELS = {
    "aez-taxon": "Eight-study AEZ coefficients · taxon-specific",
    "aez-pooled": "Eight-study AEZ coefficients · pooled taxa",
    "global-taxon": "Global coefficients · taxon-specific",
    "global-pooled": "Global coefficients · pooled taxa",
}
SCENARIO_LABELS = {
    "00": "Business as usual", "01": "Low trade", "02": "Low climate · crops",
    "03": "Low climate · crops and livestock", "04": "Low yield constraint",
    "05": "Low meat demand elasticity", "06": "Low population growth", "07": "Low GDP growth",
    "08": "All low assumptions", "09": "High trade", "10": "High climate · crops",
    "11": "High climate · crops and livestock", "12": "High yield constraint",
    "13": "High meat demand elasticity", "14": "High population growth", "15": "High GDP growth",
    "16": "All high assumptions",
}


def scenario_label(scenario: str) -> str:
    number = scenario.split("_")[3]
    return SCENARIO_LABELS.get(number, scenario)


def write_raster(path: Path, values: np.ndarray, cells: np.ndarray, taxa: tuple[str, ...],
                 scenario: str, year: int, mode: str, crosswalk: str) -> None:
    surface = np.full((len(taxa), CELL_COUNT), NODATA, dtype=np.float32)
    surface[:, cells] = np.where(np.isfinite(values.T), values.T, NODATA)
    with atomic_output(path) as temporary, rasterio.open(
        temporary, "w", driver="GTiff", width=SHAPE[1], height=SHAPE[0],
        count=len(taxa), dtype="float32", crs="EPSG:4326", transform=from_origin(-180, 90, 0.5, 0.5),
        nodata=NODATA, compress="deflate", predictor=3, tiled=True, blockxsize=128, blockysize=128,
    ) as ds:
        ds.write(surface.reshape(len(taxa), *SHAPE))
        ds.descriptions = taxa
        ds.update_tags(scenario=scenario, year=year, coefficient_mode=mode, crosswalk=crosswalk, units="BII ratio",
                       reference="minimally used primary vegetation")


def _head_index(taxa: tuple[str, ...]) -> int:
    return next(index for index, name in enumerate(taxa) if name in HEADLINES)


def _plot_settings():
    import matplotlib.pyplot as plt

    plt.switch_backend("Agg")
    plt.rcParams.update({
        "font.family": "DejaVu Sans", "font.size": 10, "axes.titlesize": 12,
        "axes.spines.top": False, "axes.spines.right": False, "figure.facecolor": "white",
        "text.color": "#172a34", "axes.labelcolor": "#172a34",
    })
    return plt


def _save(figure, path: Path) -> None:
    with atomic_output(path) as temporary:
        figure.savefig(temporary, dpi=160, facecolor="white")


def figure_scale(mode_directories: list[Path]) -> tuple[float, float]:
    low, high = np.inf, -np.inf
    for file in (p for folder in mode_directories for p in (folder / "scores").glob("*.nc")):
        with netCDF4.Dataset(file) as ds:
            head = _head_index(tuple(ds["taxon"][:]))
            values = ds["bii"][:, head, :]
            low = min(low, float(values.min()))
            high = max(high, float(values.max()))
    if not np.isfinite([low, high]).all():
        raise ValueError("No finite modeled BII for map scale")
    return np.floor(low * 20) / 20, max(1.0, np.ceil(high * 20) / 20)


def _map_window(ax) -> None:
    ax.set_xlim(-180, 180)
    ax.set_ylim(-58, 85)
    ax.set_aspect("equal")
    ax.set_axis_off()


def map_series(file: Path, directory: Path, countries: gpd.GeoDataFrame,
               limits: tuple[float, float], global_summary: pd.DataFrame) -> None:
    from matplotlib.collections import LineCollection

    plt = _plot_settings()
    with netCDF4.Dataset(file) as ds:
        head = _head_index(tuple(ds["taxon"][:]))
        cell_ids = ds["cell_id"][:]
        scenario, mode, crosswalk = ds.scenario, ds.coefficient_mode, ds.crosswalk
        years = ds["year"][:]
        values = ds["bii"][:, head, :].filled(np.nan)
    global_rows = global_summary.loc[(global_summary["scenario"] == scenario)
                                     & global_summary["taxon"].isin(HEADLINES)].set_index("year")
    boundaries = countries.geometry.boundary.explode(index_parts=False)
    lines = [np.asarray(shape.coords) for shape in boundaries if shape.geom_type == "LineString"]
    fig, axes = plt.subplots(3, 3, figsize=(14, 8.4))
    fig.subplots_adjust(top=0.85, bottom=0.17, wspace=0.08, hspace=0.22)
    fig.text(0.09, 0.94, scenario_label(scenario), fontweight="bold", fontsize=24)
    fig.text(0.09, 0.90, f"{MODE_LABELS[mode]}   |   {PROFILE_LABELS[crosswalk]}   |   {years[0]}–{years[-1]}",
             fontsize=11, color="#45616c")
    low, high = limits
    image = None
    for i, (ax, year) in enumerate(zip(axes.flat, years)):
        grid = np.full(CELL_COUNT, np.nan)
        grid[cell_ids] = values[i]
        ax.imshow(grid.reshape(SHAPE), extent=(-180, 180, -90, 90), interpolation="nearest",
                  cmap="cividis", vmin=low, vmax=high, origin="upper")
        ax.add_collection(LineCollection(lines, linewidths=0.19, colors="#83969d", alpha=0.75))
        image = ax.images[0]
        level = global_rows.loc[year, "bii"]
        share = global_rows.loc[year, "scored_share"]
        ax.set_title(f"{year}   |   {level:.2%} BII   |   {share:.1%} coverage", fontsize=9.5)
        _map_window(ax)
    color_axis = fig.add_axes([0.25, 0.106, 0.50, 0.017])
    bar = fig.colorbar(image, cax=color_axis, orientation="horizontal", format=lambda v, _: f"{v:.0%}")
    bar.set_label("Biodiversity Intactness Index relative to minimally used primary vegetation", fontsize=9)
    fig.text(0.09, 0.022, "White areas have no projected score. Geographic cells are 0.5° in latitude and longitude.",
             fontsize=8.5, color="#45616c")
    _save(fig, directory / f"{scenario}.png")
    plt.close(fig)


def global_trajectories(table: pd.DataFrame, mode: str, path: Path, crosswalk: str,
                        limits: tuple[float, float]) -> None:
    from matplotlib.ticker import MaxNLocator

    plt = _plot_settings()
    # Each shock family shares a hue. Solid and dashed lines distinguish its
    # low and high settings. The right panel identifies every individual line.
    colors = ("#775bb0", "#ba7407", "#a93c6a", "#2a77a6", "#507121", "#915444", "#47797a", "#c44429")
    fig, (ax, key) = plt.subplots(1, 2, figsize=(14.4, 6.8), gridspec_kw={"width_ratios": [1.8, 1.15]})
    fig.subplots_adjust(left=0.08, right=0.97, bottom=0.14, top=0.82, wspace=0.16)
    headline = table.loc[table["taxon"].isin(HEADLINES)]
    series = []
    for scenario, group in headline.groupby("scenario", sort=False):
        group = group.sort_values("year")
        number = int(scenario.split("_")[3])
        color = "#20353f" if number == 0 else colors[(number - 1) % len(colors)]
        style = "--" if number > 8 else "-"
        change = group["bii_change_pp_from_2010"]
        ax.plot(group["year"], change, color=color, linestyle=style,
                linewidth=2.5 if number == 0 else 1.55, alpha=0.96, zorder=4 if number == 0 else 3)
        series.append((scenario_label(scenario), color, style, float(group["bii"].iloc[-1]), float(change.iloc[-1])))
    ax.axhline(0, color="#87999e", linewidth=0.9, zorder=2)
    ax.set_xticks(YEARS)
    ax.set_ylim(*limits)
    ax.yaxis.set_major_locator(MaxNLocator(6))
    ax.set_ylabel("Change from 2010 (percentage points)")
    ax.grid(axis="y", color="#e0e6e9", linewidth=0.7)
    key.set_axis_off()
    key.set_xlim(0, 1)
    key.set_ylim(-0.3, len(series) + 1.1)
    key.text(0.12, len(series) + 0.35, "Scenario", fontweight="bold", fontsize=9.5)
    key.text(0.83, len(series) + 0.35, "2050 BII", ha="right", fontweight="bold", fontsize=9.5)
    key.text(1.0, len(series) + 0.35, "Change", ha="right", fontweight="bold", fontsize=9.5)
    for i, (label, color, style, level, change) in enumerate(sorted(series, key=lambda row: row[-1], reverse=True)):
        y = len(series) - 1 - i + 0.57
        key.plot([0, 0.09], [y, y], linewidth=2.0, color=color, linestyle=style)
        key.text(0.12, y, label, fontsize=8.1, va="center")
        key.text(0.83, y, f"{level:.2%}", ha="right", va="center", fontsize=8.4)
        key.text(1.0, y, f"{change:+.3f}", ha="right", va="center", fontsize=8.4)
    coverage = headline["scored_share"]
    minimum, maximum = f"{coverage.min():.1%}", f"{coverage.max():.1%}"
    coverage_text = minimum if minimum == maximum else f"{minimum}–{maximum}"
    fig.text(0.08, 0.94, "Global biodiversity intactness by scenario", fontsize=22, fontweight="bold")
    fig.text(0.08, 0.89, f"{MODE_LABELS[mode]}   |   {PROFILE_LABELS[crosswalk]}",
             fontsize=10, color="#45616c")
    fig.text(0.08, 0.047, f"Scored share of Demeter land {coverage_text}. Changes are in percentage points.",
             color="#45616c", fontsize=9)
    _save(fig, path)
    plt.close(fig)


def regional_comparison(table: pd.DataFrame, mode: str, path: Path, limits: tuple[float, float],
                        aez: gpd.GeoDataFrame, countries: gpd.GeoDataFrame, runs: list[Run],
                        crosswalk: str) -> None:
    from matplotlib.cm import ScalarMappable
    from matplotlib.colors import Normalize

    plt = _plot_settings()
    focus = [r for r in runs if r.number in {"00", "08", "16"}]
    focus = focus or runs[:3]
    if not focus:
        return
    headline = table.loc[(table["year"] == 2050) & table["taxon"].isin(HEADLINES)]
    fig, axes = plt.subplots(2, len(focus), figsize=(max(6, len(focus) * 4.6), 5.6), squeeze=False)
    fig.subplots_adjust(top=0.80, bottom=0.20, wspace=0.08, hspace=0.25)
    fig.text(0.08, 0.94, "Regional biodiversity intactness in 2050", fontsize=20, fontweight="bold")
    fig.text(0.08, 0.89, f"{MODE_LABELS[mode]}   |   {PROFILE_LABELS[crosswalk]}",
             fontsize=10, color="#45616c")
    for i, (key, geometry) in enumerate((("continent", countries), ("aez", aez))):
        for j, run in enumerate(focus):
            ax = axes[i, j]
            values = headline.loc[(headline["scenario"] == run.scenario)
                                  & (headline["geography"] == key)].set_index("region")
            drawn = geometry.assign(bii=geometry[key].map(values["bii"]))
            drawn.plot(ax=ax, column="bii", cmap="cividis", vmin=limits[0], vmax=limits[1],
                       linewidth=0.18, edgecolor="#fafafa", missing_kwds={"color": "#e8edef"})
            label = "Continent" if key == "continent" else "Agro-ecological zone"
            ax.set_title(f"{scenario_label(run.scenario)} · {label}", fontsize=9)
            _map_window(ax)
    color_axis = fig.add_axes([0.27, 0.10, 0.46, 0.022])
    bar = fig.colorbar(ScalarMappable(norm=Normalize(*limits), cmap="cividis"),
                       cax=color_axis, orientation="horizontal", format=lambda v, _: f"{v:.0%}")
    bar.set_label("Area-weighted BII over scored land", fontsize=9)
    _save(fig, path)
    plt.close(fig)


def render(mode_directories: list[Path], runs: list[Run], crosswalk: str, trajectories_only: bool = False) -> None:
    scenarios = {run.scenario for run in runs}
    tables = {}
    for folder in mode_directories:
        table = pd.read_csv(folder / "tables" / "global.csv")
        tables[folder] = table.loc[table["scenario"].isin(scenarios)]
    changes = pd.concat(t.loc[t["taxon"].isin(HEADLINES), "bii_change_pp_from_2010"] for t in tables.values())
    change_limits = (min(-0.05, float(changes.min()) - 0.04), max(0.05, float(changes.max()) + 0.04))
    for folder, table in tables.items():
        global_trajectories(table, folder.name, folder / "figures" / "global_trajectories.png", crosswalk, change_limits)
    if trajectories_only:
        return

    aez, countries = geography_polygons()
    for layer in (aez, countries):
        layer.geometry = layer.geometry.simplify(0.35, preserve_topology=True)
    aez = aez.dissolve(by="aez", as_index=False)
    limits = figure_scale(mode_directories)
    for folder in mode_directories:
        mode = folder.name
        print(f"Rendering {mode} on a common scale of {limits[0]:.0%} to {limits[1]:.0%}", flush=True)
        directory = folder / "figures"
        table = tables[folder]
        for run in runs:
            file = folder / "scores" / f"{run.scenario}.nc"
            map_series(file, directory, countries, limits, table)
        regions = pd.concat([pd.read_csv(folder / "tables" / f"{level}.csv") for level in ("continent", "aez")])
        regional_comparison(regions, mode, directory / "regions_2050.png", limits, aez, countries, runs, crosswalk)

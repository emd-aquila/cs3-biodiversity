"""Publication figure from the manuscript's retained population.

Run after prepare_sampling_coverage.R using the project's Python environment.
Circle radius is exactly k * log10(retained abundance records at an SSBS site).
Singletons use a separate cross symbol because log10(1) = 0.
"""
from pathlib import Path
import json
import os

ROOT = Path(__file__).resolve().parents[2]
OUT = ROOT / "predicts_modeling/output/11_sampling_coverage"
TMP = ROOT / "predicts_modeling/tmp/sampling_coverage"
TMP.mkdir(parents=True, exist_ok=True)
os.environ.setdefault("MPLCONFIGDIR", str(TMP / "matplotlib"))
import geopandas as gpd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle
import numpy as np
import pandas as pd

COLORS = [
    "#f2d3a4", "#d5ad5c", "#bc7a36", "#a95235", "#8f343d", "#6b2244",
    "#deebb8", "#b1d388", "#79b272", "#48916d", "#2c6d60", "#174a4b",
    "#d5e5ef", "#accce1", "#78a9cf", "#5281b5", "#4c5b91", "#403667",
]
RADIUS_PT_PER_LOG10 = 0.68
ALPHA = 0.32
FONT = "DejaVu Sans"


def circle_area(n):
    # Matplotlib's circle path has radius 0.5 and is scaled by sqrt(s).
    # Therefore s=(2*r)^2 gives the required radius in points.
    return (2 * RADIUS_PT_PER_LOG10 * np.log10(np.asarray(n))) ** 2


def main():
    OUT.mkdir(parents=True, exist_ok=True)
    sites = pd.read_csv(OUT / "retained_sites.csv")
    counts = pd.read_csv(OUT / "aez_sample_site_counts.csv")
    assert sites.site_id.is_unique and len(sites) == 29913
    assert sites.samples.sum() == 3500868
    assert counts.sites.sum() == len(sites)
    assert counts.samples.sum() == sites.samples.sum()
    assert np.isclose(np.sqrt(circle_area(1000) / circle_area(10)), 3)
    aez = gpd.read_file(ROOT / "00_spatial_data/aez/AEZ_shp_file.shp").to_crs(4326)
    countries = gpd.read_file(ROOT / "00_spatial_data/naturalearth_10m_countries/ne_10m_admin_0_countries.shp").to_crs(4326)
    # Simplify the display coastline only. The AEZs and lookup geometries are
    # unaltered; the native AEZ mosaic retains its original polygon detail.
    countries = countries[countries.geometry.bounds.maxy > -60].copy()
    land = countries.geometry.make_valid().union_all()
    land = land.simplify(0.035, preserve_topology=True)

    plt.rcParams.update({
        "font.family": FONT, "font.size": 7.5,
        "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none",
        "axes.linewidth": .4, "savefig.facecolor": "white",
        "hatch.linewidth": .3,
    })
    # 180 mm width: two-column figure. WGS84 geographic layout matches Fig. 1.
    fig = plt.figure(figsize=(180 / 25.4, 123 / 25.4), facecolor="white")
    ax = fig.add_axes([0.058, 0.324, 0.907, 0.596])
    ax.set_facecolor("white")
    gpd.GeoSeries([land], crs=4326).plot(ax=ax, color="#f1f1ee", edgecolor="none", zorder=1)
    aez.plot(ax=ax, color=[COLORS[int(x[3:]) - 1] for x in aez.AEZ],
             edgecolor="none", linewidth=0, antialiased=False, zorder=2)
    gpd.GeoSeries([land], crs=4326).boundary.plot(ax=ax, color="#737873", linewidth=.17, zorder=3)
    ax.set_xlim(-180, 180)
    ax.set_ylim(-60, 85)
    ax.set_aspect("equal")
    ax.set_xticks([-180, -120, -60, 0, 60, 120, 180],
                  ["180°", "120°W", "60°W", "0°", "60°E", "120°E", "180°"])
    ax.set_yticks([-60, -30, 0, 30, 60], ["60°S", "30°S", "0°", "30°N", "60°N"])
    ax.tick_params(length=2.0, width=.35, labelsize=6.3, pad=2, colors="#4e5656")
    ax.set_axisbelow(True)
    for spine in ax.spines.values():
        spine.set_edgecolor("#a9afaf")
        spine.set_linewidth(.35)
    # Do not aggregate co-located SSBS sites, jitter, thin, or clip symbol sizes.
    many = sites[sites.samples > 1].sort_values("samples", ascending=False)
    ax.scatter(many.longitude, many.latitude, s=circle_area(many.samples),
               marker="o", c="#101821", alpha=ALPHA, edgecolors="none", zorder=4)
    one = sites[sites.samples == 1]
    ax.scatter(one.longitude, one.latitude, s=1.8, marker="+", c="#101821",
               linewidths=.28, alpha=.65, zorder=5)

    fig.text(.035, .965, "PREDICTS sampling coverage", fontsize=10, weight="bold", va="top")
    fig.text(.965, .96, "29,913 sites  |  3,500,868 abundance records", fontsize=7.1,
             color="#424b50", ha="right", va="top")

    # 18 distinct AEZ swatches, ordered down columns; no unverified climate labels.
    legend = fig.add_axes([.035, .032, .55, .245])
    legend.set_xlim(0, 1); legend.set_ylim(0, 1); legend.axis("off")
    legend.text(0, 1, "Agro-ecological zone", fontsize=7.5, weight="bold", va="top")
    for idx, color in enumerate(COLORS):
        col, row = divmod(idx, 6)
        x, y = col * .335, .79 - row * .133
        legend.add_patch(Rectangle((x, y - .035), .053, .065,
                                   facecolor=color, edgecolor="#6d7373", linewidth=.2))
        legend.text(x + .075, y, f"AEZ{idx + 1}", va="center", fontsize=7)

    size_ax = fig.add_axes([.64, .034, .325, .245])
    size_ax.set_xlim(0, 1); size_ax.set_ylim(0, 1); size_ax.axis("off")
    size_ax.text(0, 1, "Abundance records per site", fontsize=7.5, weight="bold", va="top")
    size_ax.text(0, .83, r"Circle radius $\propto\ \log_{10}(n)$", fontsize=7, va="top")
    for x, n in zip([.065, .34, .615, .89], [2, 10, 100, 1000]):
        size_ax.scatter([x], [.56], s=circle_area(n), color="#101821", alpha=ALPHA, edgecolor="none")
        size_ax.text(x, .41, f"{n:,}", fontsize=7, ha="center", va="center")
    size_ax.scatter([.025], [.21], s=1.8, marker="+", color="#101821", linewidths=.28, alpha=.65)
    size_ax.text(.09, .21, "1 record (977 sites)", fontsize=6.6, va="center")
    size_ax.text(0, .025, "WGS84 geographic coordinates", fontsize=6.4, color="#566063", va="bottom")

    stem = OUT / "predicts_sampling_aez"
    for ext in ("pdf", "svg", "png", "tiff"):
        kwargs = {"dpi": 600}
        if ext == "tiff":
            kwargs["pil_kwargs"] = {"compression": "tiff_lzw"}
        fig.savefig(stem.with_suffix(f".{ext}"), **kwargs)
    fig.savefig(OUT / "predicts_sampling_aez_preview.png", dpi=200)
    plt.close(fig)
    metadata = {
        "sites": len(sites), "records": int(sites.samples.sum()),
        "studies": int(sites.study_id.nunique()),
        "unique_coordinate_pairs": len(sites[["longitude", "latitude"]].drop_duplicates()),
        "singleton_sites": len(one), "circle_sites": len(many),
        "circle_radius_points": f"{RADIUS_PT_PER_LOG10} * log10(samples)",
        "circle_alpha": ALPHA, "singleton_marker": "cross (+)",
        "coordinate_reference_system": "EPSG:4326",
        "figure_width_mm": 180, "figure_height_mm": 123, "raster_dpi": 600,
        "aez_colors": {f"AEZ{i + 1}": c for i, c in enumerate(COLORS)},
        "python": __import__("sys").version,
        "packages": {"geopandas": gpd.__version__, "matplotlib": matplotlib.__version__, "pandas": pd.__version__},
    }
    (OUT / "figure_metadata.json").write_text(json.dumps(metadata, indent=2) + "\n")
    print(json.dumps({k: v for k, v in metadata.items() if k != "aez_colors"}, indent=2))


if __name__ == "__main__":
    main()

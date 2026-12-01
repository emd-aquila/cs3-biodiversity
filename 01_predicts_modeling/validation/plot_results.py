"""Plot the paired change in held-out error relative to global pooled."""

import argparse
from pathlib import Path

import matplotlib

matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

FOLDER = Path(__file__).resolve().parents[1] / "output" / "15_balanced_bray_curtis" / "14_heldout_validation"
LABELS = {
    "aez_policy": "AEZ with fallback",
    "direct_aez": "Direct AEZ only",
    "global_taxon": "Global taxon-specific",
}


def plot_results(folder: Path, projection_cap: bool = False) -> None:
    filename = "performance_projection_cap.csv" if projection_cap else "performance.csv"
    results = pd.read_csv(folder / filename)
    summary = results.loc[results["stratum"].isin(["all", "projected_classes"])].copy()
    for column in ("mae_delta", "mae_delta_lower", "mae_delta_upper"):
        summary[column] *= 100
    extents = summary[["mae_delta_lower", "mae_delta_upper"]].to_numpy()
    extent = np.nanmax(abs(extents)) * 1.19
    colors = {"all": "#295979", "projected_classes": "#af5929"}

    fig, axs = plt.subplots(1, 2, figsize=(11.9, 4.1), sharey=True)
    fig.subplots_adjust(left=.19, right=.97, top=.70, bottom=.24, wspace=.13)
    for ax, component in zip(axs, ("abundance", "composition"), strict=True):
        ax.axvline(0, color="#667783", linewidth=1)
        ax.set_title("Relative abundance" if component == "abundance" else "Compositional similarity",
                     fontweight="bold", loc="left", fontsize=11)
        ax.set_xlim(-extent, extent)
        ax.set_ylim(-.5, len(LABELS) - .5)
        ax.spines[["top", "right", "left"]].set_visible(False)
        ax.grid(axis="x", linewidth=.6, color="#e3e8ed")
        ax.tick_params(axis="y", length=0)
        ax.set_yticks(list(reversed(range(len(LABELS)))), LABELS.values(), fontsize=9)
        by_component = summary.loc[summary["component"] == component].set_index(["comparison", "stratum"])
        for i, comparison in enumerate(LABELS):
            for stratum, offset in (("all", .12), ("projected_classes", -.12)):
                row = by_component.loc[comparison, stratum]
                pos = len(LABELS) - 1 - i + offset
                color = colors[stratum]
                ax.plot([row.mae_delta_lower, row.mae_delta_upper], [pos, pos], color=color,
                        linewidth=1.65, solid_capstyle="round", zorder=3)
                ax.scatter(row.mae_delta, pos, color=color, s=26, zorder=4,
                           label="All six reference contrasts" if stratum == "all" else "Cropland, pasture and secondary")
        if component == "composition":
            handles, labels = ax.get_legend_handles_labels()
            fig.legend(handles[:2], labels[:2], loc="upper right", bbox_to_anchor=(.966, .87),
                       ncols=2, columnspacing=1, fontsize=8.5, frameon=False)

    fig.text(.10, .93, "Land-use response accuracy in held-out PREDICTS studies",
             fontsize=16, fontweight="bold", color="#172a34")
    subtitle = "Five publication-grouped folds · Each study has equal weight"
    if projection_cap:
        subtitle = "Five publication-grouped folds · Predicted relative similarity capped at 1"
    fig.text(.10, .84, subtitle,
             fontsize=9, color="#46616d")
    fig.text(.57, .096, "Change in mean absolute error vs global pooled, in contrast points",
             ha="center", fontsize=9)
    fig.text(.57, .044, "Negative values indicate lower error. Bars show 95% publication-bootstrap intervals.",
             ha="center", fontsize=8.5, color="#46616d")
    suffix = "_capped" if projection_cap else ""
    fig.savefig(folder / f"heldout_model_comparison{suffix}.png", dpi=180, facecolor="white")
    plt.close(fig)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", nargs="?", type=Path, default=FOLDER)
    parser.add_argument("--projection-cap", action="store_true", help="plot the projection-capped comparison")
    args = parser.parse_args()
    plot_results(args.directory, args.projection_cap)

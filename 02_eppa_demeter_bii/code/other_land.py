"""Compare global 'other' land stocks and binary flows in the two Demeter audits."""

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from matplotlib.ticker import MaxNLocator

from .inputs import DELIVERIES, OUTPUT, YEARS, discover


def other_by_year(delivery):
    base = OUTPUT / "balanced_bray_curtis"
    audit = (base / "updated" if delivery == "updated" else base) / "audit"
    keys = ["scenario", "year"]
    stocks = pd.read_csv(audit / "stocks_and_net_flows_by_class.csv")
    other = stocks.loc[stocks.demeter_class == "other"].drop(columns="demeter_class")
    other = other.set_index(keys).sort_index()
    runs = discover(DELIVERIES[delivery], delivery)
    expected = pd.MultiIndex.from_product([[r.scenario for r in runs], YEARS], names=keys)
    if not other.index.equals(expected) or not other.delivery.eq(delivery).all():
        raise ValueError(f"Rebuild the complete {delivery} audit before comparing deliveries")

    inventory = pd.read_csv(audit / "inventory.csv").set_index(keys)
    other["binary_to_map_area_ratio"] = inventory["area_scale"]
    other["all_classes_audit_status"] = inventory["status"]
    flows = pd.read_csv(audit / "flows_by_pair_region.csv")
    for endpoint, column in (("to_class", "inflow_km2"), ("from_class", "outflow_km2")):
        amounts = flows.loc[flows[endpoint] == "other"].groupby(keys)["area_km2"].sum()
        other[column] = amounts.reindex(other.index, fill_value=0)
    np.testing.assert_allclose(other.inflow_km2 - other.outflow_km2, other.binary_net_km2, atol=1e-7)

    other["stock_change_km2"] = other.groupby(level="scenario").stock_area_km2.diff()
    np.testing.assert_allclose(other.stock_change_km2 * other.binary_to_map_area_ratio,
                               other.snapshot_net_km2, atol=1e-6, equal_nan=True)
    other["snapshot_minus_binary_net_km2"] = other.snapshot_net_km2 - other.binary_net_km2
    return other.reset_index().rename(columns={"snapshot_net_km2": "stock_change_on_binary_area_basis_km2"})


def plot(data, path):
    fig, (absolute, detail) = plt.subplots(2, 1, figsize=(9, 6.8), sharex=True,
                                           gridspec_kw={"height_ratios": [1.5, 1]})
    fig.subplots_adjust(left=.11, right=.96, top=.85, bottom=.10, hspace=.48)
    fig.suptitle("Global area mapped as ‘other’ land", x=.11, y=.97, ha="left",
                 fontsize=20, fontweight="bold")
    fig.text(.11, .905, "Demeter land-cover snapshots  ·  17 scenarios  ·  2010–2050", color="#455767")
    for ax in (absolute, detail):
        ax.spines[["top", "right", "left"]].set_visible(False)
        ax.spines["bottom"].set_color("#98a4ad")
        ax.grid(axis="y", color="#dde3e6", linewidth=.8)
        ax.set_axisbelow(True)
        ax.tick_params(length=0, labelcolor="#334452", pad=5)
    for delivery, color in (("initial", "#855026"), ("updated", "#006f72")):
        subset = data.loc[data.delivery == delivery]
        areas = subset.pivot(index="year", columns="scenario", values="stock_area_km2")
        bau = areas["lnd_area_proj_00_BAU"]
        absolute.plot(areas.index, areas / 1e6, color=color, linewidth=.7, alpha=.3)
        absolute.plot(bau.index, bau / 1e6, color=color, linewidth=2, marker="o", markersize=4,
                      label=f"{delivery.title()} maps")
        if delivery == "updated":
            flows = subset.loc[subset.scenario == bau.name].set_index("year").loc[bau.index]
            net = flows.binary_net_km2 / flows.binary_to_map_area_ratio
            implied = bau.iloc[0] + net.where(net.index != bau.index[0], 0).cumsum()
            absolute.plot(implied.index, implied / 1e6, color="#48577c", linestyle="--",
                          label="Updated BAU implied by flows from 2010", linewidth=1.6)
            difference = areas.sub(bau, axis=0) / 1000
            detail.plot(areas.index, difference, color=color, linewidth=1, alpha=.55)
            detail.axhline(0, color="#35424b", linewidth=.9, linestyle=":")
    absolute.set(ylabel="Million km²", ylim=(0, 39))
    absolute.legend(loc="center left", frameon=False, fontsize=9)
    detail.set_title("Updated scenarios relative to business as usual", loc="left", fontsize=12, fontweight="bold")
    detail.set(ylabel="Thousand km²\nabove or below BAU", xlabel="Snapshot year", xticks=YEARS)
    detail.yaxis.set_major_locator(MaxNLocator(nbins=5, integer=True))
    fig.savefig(path, dpi=180, facecolor="white")
    plt.close(fig)


def main():
    data = pd.concat([other_by_year(name) for name in DELIVERIES], ignore_index=True)
    out = OUTPUT / "other_land"
    out.mkdir(parents=True, exist_ok=True)
    data.to_csv(out / "other_land_by_scenario_year.csv", index=False)
    plot(data, out / "other_land_by_year.png")


if __name__ == "__main__":
    main()

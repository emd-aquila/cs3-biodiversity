"""Screen PREDICTS site habitat text and compare it with LUH2 potential forest."""

import argparse
from pathlib import Path
import re

import netCDF4
import numpy as np
import pandas as pd


ROOT = Path(__file__).resolve().parents[2]
SITES = ROOT / "00_biodiversity_data/predicts/predicts_site_summaries_raw.csv"
STATIC = ROOT / "archive/bii_hansen/input/luh2/raw/luh2_v2h_static_quarterdeg.nc"
COLUMNS = [
    "SSBS", "Source_ID", "SS", "Reference", "Site_name", "Predominant_land_use",
    "Use_intensity", "Habitat_as_described", "Sample_midpoint", "Coordinates_method",
    "Latitude", "Longitude", "Biome", "Ecoregion",
]
STATUS = {
    "Primary vegetation": "primary",
    **{f"{age} secondary vegetation": "secondary"
       for age in ("Young", "Intermediate", "Mature")},
    "Secondary vegetation (indeterminate age)": "secondary",
}
FOREST = re.compile(r"\b(?:forests?|rainforests?)\b", re.I)
OPEN = re.compile(r"\b(?:grasslands?|prairies?|meadows?|tundra|heathlands?)\b", re.I)
REVIEW = re.compile(
    r"\b(?:woodlands?|savannas?|shrublands?|wetlands?|peatlands?|marsh(?:es)?|"
    r"mosaics?|edges?|ecotones?|matrix|plantations?|deforested|cleared|"
    r"formerly|previously|adjacent|near|surround\w*|"
    r"non[ -]?forest|no[ -]+forest|forest[ -]steppe)\b", re.I,
)


def screen_habitat(text):
    if pd.isna(text) or not text.strip():
        return "missing"
    forest, open_cover = FOREST.search(text), OPEN.search(text)
    if REVIEW.search(text) or (forest and open_cover):
        return "review"
    if forest:
        return "forest"
    if open_cover:
        return "nonforest"
    return "unresolved"


def potential_forest(sites, path):
    """Sample containing 0.25-degree cells and skip invalid or ice/water-only cells."""
    lat = sites.Latitude.to_numpy(dtype=float)
    lon = sites.Longitude.to_numpy(dtype=float)
    valid = (np.abs(lat) <= 90) & (np.abs(lon) <= 180)
    out = np.full(len(sites), "unavailable", dtype=object)
    rows = np.minimum(((90 - lat[valid]) * 4).astype(int), 719)
    cols = np.minimum(((lon[valid] + 180) * 4).astype(int), 1439)
    with netCDF4.Dataset(path) as ds:
        if not (
            np.array_equal(ds["lat"][:], 89.875 - np.arange(720) / 4)
            and np.array_equal(ds["lon"][:], -179.875 + np.arange(1440) / 4)
        ):
            raise ValueError("Expected the LUH2 quarter-degree coordinate grid")
        mask = ds["fstnf"][:].astype(float).filled(np.nan)[rows, cols]
        ice_water = ds["icwtr"][:].astype(float).filled(np.nan)[rows, cols]
    usable = (ice_water >= 0) & (ice_water < 1)
    out[np.flatnonzero(valid)[usable & (mask == 1)]] = "forest"
    out[np.flatnonzero(valid)[usable & (mask == 0)]] = "nonforest"
    return out


def audit(sites, static):
    if sites.SSBS.isna().any() or not sites.SSBS.is_unique:
        raise ValueError("Expected one row per PREDICTS SSBS site")
    status = sites.Predominant_land_use.map(STATUS)
    sites = sites.loc[status.notna()].copy()
    sites["vegetation_status"] = status.loc[sites.index]
    sites["text_candidate"] = sites.Habitat_as_described.map(screen_habitat)
    sites["luh2_potential"] = potential_forest(sites, static)
    comparable = sites.text_candidate.isin(["forest", "nonforest"]) & sites.luh2_potential.ne("unavailable")
    sites["comparison"] = np.where(
        comparable, np.where(sites.text_candidate.eq(sites.luh2_potential), "agree", "disagree"),
        "unresolved",
    )
    return sites


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--sites", type=Path, default=SITES)
    parser.add_argument("--static", type=Path, default=STATIC)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    records = pd.read_csv(args.sites, usecols=COLUMNS, dtype={"Habitat_as_described": str})
    sites = audit(records, args.static)
    args.output.mkdir(parents=True, exist_ok=True)
    sites.to_csv(args.output / "sites.csv", index=False)
    groups = ["vegetation_status", "text_candidate", "luh2_potential", "comparison"]
    sites.groupby(groups).agg(sites=("SSBS", "size"), studies=("SS", "nunique"),
                             sources=("Source_ID", "nunique")).to_csv(args.output / "agreement.csv")
    candidates = sites[sites.text_candidate.isin(["forest", "nonforest"])]
    for field in ("Biome", "Ecoregion"):
        coverage = pd.crosstab(sites[field], sites.text_candidate)
        coverage.to_csv(args.output / f"{field.lower()}_habitat_counts.csv")

    counts = candidates.groupby(["SS", "text_candidate", "vegetation_status"]).size()
    counts.rename("sites").to_csv(args.output / "study_support.csv")
    print(pd.crosstab(sites.vegetation_status, sites.text_candidate).to_string())
    print(pd.crosstab(sites.vegetation_status, sites.comparison).to_string())
    support = counts.unstack(fill_value=0).reindex(columns=["primary", "secondary"], fill_value=0)
    print("Studies with both primary and secondary candidates in the same structure")
    print((support.gt(0).all(axis=1)).groupby("text_candidate").sum().to_string())


if __name__ == "__main__":
    main()

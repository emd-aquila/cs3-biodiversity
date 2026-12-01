"""Regression cases for gross turnover, base-year overlap and scenario isolation."""

import importlib
import sys

import netCDF4
import numpy as np
import pandas as pd
import pytest

runner = importlib.import_module("02_eppa_demeter_bii.testing.code.workflow")
inputs = importlib.import_module("02_eppa_demeter_bii.testing.code.inputs")
flows = importlib.import_module("02_eppa_demeter_bii.testing.code.transitions")
verify = importlib.import_module("02_eppa_demeter_bii.testing.code.verify").verify
shared = importlib.import_module("02_eppa_demeter_bii.code.inputs")
ROW, COL = 20, 100
YEARS = (2010, 2015, 2020)


def test_clearing_order_and_excess_turnover():
    opening = np.array([1.0, 1.0, 1.0, 0.0])
    primary = np.array([0.25, 0.25, 0.25, 0.0])
    out = np.array([0.125, 0.875, 2.0, 0.0])
    ending = np.array([1.0, 0.125, 0.5, 1.0])
    for policy, expected in (
        ("proportional", [0.21875, 0.03125, 0, 0]),
        ("secondary-first", [0.25, 0.125, 0, 0]),
    ):
        result, share, opening_share = flows.advance(opening, primary, ending, out, policy)
        np.testing.assert_allclose(result, expected)
        np.testing.assert_allclose(result + share * out, primary)
        np.testing.assert_allclose(opening_share, [0.25, 0.25, 0.25, 0])


def seed_file(path):
    with netCDF4.Dataset(path, "w") as ds:
        for axis, values in (
            ("lat", (inputs.LAT[:, None] + [0.125, -0.125]).ravel()),
            ("lon", (inputs.LON[:, None] + [-0.125, 0.125]).ravel()),
            ("time", [159, 160]),
        ):
            ds.createDimension(axis, len(values))
            ds.createVariable(axis, "f8", (axis,))[:] = values
        ds["time"].units = "years since 1850-01-01"
        for key, value in zip(inputs.LAYERS, (0.25, 0.25, 0.125, 0.375)):
            field = ds.createVariable(key, "f4", ("time", "lat", "lon"), fill_value=1e20, zlib=True)
            field[1, 2 * ROW : 2 * ROW + 2, 2 * COL : 2 * COL + 2] = value
            # A different footprint with primary in the south quarter-cells only.
            field[1, 0:2, 0:2] = (
                [[0, 0], [0.5, 0.5]] if key == "primf" else ([[0.5, 0.5], [0, 0]] if key == "secdf" else 0)
            )


def test_area_weighting_and_extract(tmp_path):
    source, subset = tmp_path / "history.nc", tmp_path / "2010.nc"
    seed_file(source)
    inputs.prepare_seed(source, subset)
    areas = inputs.seed_areas(subset)
    np.testing.assert_array_equal(areas, inputs.seed_areas(source))
    shares, sources = inputs.opening_seed(
        areas, np.array([0, 1, ROW * 720 + COL]), np.array(["AEZ1"] * 3), np.array([True] * 3)
    )
    # Spherical area between 89.5 and 89.75 degrees vs the full polar half-degree.
    expected = (np.sin(np.deg2rad(89.75)) - np.sin(np.deg2rad(89.5))) / (1 - np.sin(np.deg2rad(89.5)))
    assert shares[0, 0] == pytest.approx(expected)
    assert sources[0, 1] == "neighborhood"
    np.testing.assert_allclose(shares[:, -1], [0.5, 0.25])


def product(root, name, forest=0.5, offset=0.0):
    maps = root / name / "spatial_landcover_netcdf"
    binaries = root / name / "transition_tabular"
    maps.mkdir(parents=True)
    binaries.mkdir()
    for year in YEARS:
        transfer = 0.25 if year == 2020 else 0
        with netCDF4.Dataset(maps / f"custom_{year}.nc", "w") as ds:
            ds.scenario_name = name
            for axis, values in (("latitude", shared.LAT), ("longitude", shared.LON)):
                ds.createDimension(axis, len(values))
                ds.createVariable(axis, "f8", (axis,))[:] = values
            change = offset if year == 2015 else 0
            fields = {
                "region_id": 1,
                "basin_id": 1,
                "water": 0,
                "natural_trees": forest - transfer - change,
                "grass": 0.25 + transfer,
                "new_crop": 0.625 - forest + change,
                "grazed_pasture": 0.0625,
                "managed_forest": 0.0625,
                "other": 0,
            }
            for key, value in fields.items():
                var = ds.createVariable(key, "f4", ("latitude", "longitude"), fill_value=np.nan, zlib=True)
                var[ROW, COL : COL + 2] = [value, 1 if key in ("region_id", "basin_id", "other") else 0]
        if year == 2010:
            continue
        records = (
            [("natural_trees", "new_crop", 0.125), ("new_crop", "natural_trees", 0.125)]
            if year == 2015
            else [("natural_trees", "grass", 0.25)]
        )
        area = shared.CELL_AREA_BY_ROW[ROW]
        rows = [
            (shared.LAT[ROW], shared.LON[COL], 1, 1, f * area, name.encode(), year, a.encode(), b.encode())
            for a, b, f in records
        ]
        np.array(rows, dtype=shared.TRANSITION_DTYPE).tofile(binaries / f"lc_transitions_{year}_{name}.dat")
    return root / name


def test_scenario_sequence_and_scoring(tmp_path, monkeypatch):
    a = product(tmp_path / "delivery", "example_alpha")
    b = product(tmp_path / "delivery", "example_beta", forest=0.375, offset=0.0625)
    coeff = tmp_path / "coeff" / runner.FOLLOWUP.name
    coeff.mkdir(parents=True)
    ratios = {
        "primary_minimal": (1, 1),
        "secondary": (0.75, 0.8),
        "cropland": (0.5, 0.4),
        "plantation": (0.7, 0.6),
        "pasture": (0.6, 0.5),
    }
    rows = [
        (key, component, "pooled", "Pooled", True, value)
        for key in flows.CLASSES
        for component, value in zip(("abundance", "composition"), ratios.get(key, (1, 1)))
    ]
    pd.DataFrame(
        rows, columns=["pressure_class", "component", "scope", "taxon_group", "estimable", "inference_ratio"]
    ).to_csv(coeff / "global_response_coefficients.csv", index=False)
    seed = tmp_path / "luh.nc"
    seed_file(seed)
    mapping = tmp_path / "classes.toml"
    mapping.write_text('[classes]\nnatural_trees="forest"\nnew_crop="cropland"\n')
    monkeypatch.setattr(runner, "zone_lookup", lambda _: np.array(["AEZ1", "AEZ1"]))
    monkeypatch.setattr(runner, "AEZ_SHAPEFILE", tmp_path / "unused.shp")
    base_args = [
        "test",
        "run",
        "--predicts-output",
        str(coeff.parent),
        "--class-map",
        str(mapping),
        "--luh2",
        str(seed),
        "--area-scale",
        "1",
    ]

    def run(path, out, *flags):
        monkeypatch.setattr(sys, "argv", [*base_args, "--output", str(out), *flags, str(path)])
        runner.main()

    out = tmp_path / "results"
    with pytest.raises(SystemExit) as rejected:
        run(a, out, "--coefficients", "aez-taxon")
    assert rejected.value.code == 2
    run(a.parent, out)
    run(a.parent, out)
    assert len(list(out.glob("*/*/manifest.json"))) == 2
    for folder in out.glob("*/*"):
        verify(folder)
    result = next((out / a.name).iterdir())
    with netCDF4.Dataset(result / "cells.nc") as ds:
        assert ds.coefficient_mode == "global-pooled"
        np.testing.assert_allclose(ds["primary_forest"][:, 0], [0.25, 0.1875, 0.09375], atol=2e-8)
        np.testing.assert_allclose(ds["primary_grassland"][:, 0], [0.0625] * 3)
        assert ds["bii"][:, 0, 1].mask.all()
        assert (ds["scored_area_km2"][:, 0, 1] == 0).all()
        base = np.array([0.3125, 0.4375, 0.125, 0.0625, 0.0625])
        coeffs = np.array(
            [ratios[k] for k in ("primary_minimal", "secondary", "cropland", "plantation", "pasture")]
        )
        assert ds["bii"][0, 0, 0] == pytest.approx(np.prod(base @ coeffs))
        assert ds["reported_abundance_numerator_change"][1, 0, 0] == pytest.approx(0.0625 * (0.75 - 1))
    with netCDF4.Dataset(next((out / b.name).glob("*/cells.nc"))) as ds:
        assert ds["primary_forest"][0, 0] == 0.1875
    audit = pd.read_csv(next((out / b.name).glob("*/interval_audit.csv")))
    assert (audit.cells_over_tolerance == 1).all()
    with pytest.raises(ValueError, match="stock-flow residual"):
        run(b, out, "--strict")
    assert len(list(out.glob("*/*/manifest.json"))) == 2
    run(a, tmp_path / "net-only", "--snapshots-only")
    with netCDF4.Dataset(next((tmp_path / "net-only").glob("*/*/cells.nc"))) as ds:
        assert ds["primary_forest"][1, 0] == 0.25
    # Reusing the same name after changing a supported input creates a distinct version.
    with netCDF4.Dataset(a / "spatial_landcover_netcdf/custom_2020.nc", "a") as ds:
        ds["new_crop"][ROW, COL] = 0.1875
        ds["other"][ROW, COL] = 0.0625
        ds["grass"][ROW, COL] = 0.375
    run(a, out)
    assert len(list((out / a.name).glob("*/manifest.json"))) == 2


def test_missing_interval_requires_explicit_net_only(tmp_path):
    folder = product(tmp_path, "partial_delivery")
    mapping = {**inputs.DEFAULT_MAP, "new_crop": "cropland", "natural_trees": "forest"}
    (folder / "transition_tabular/lc_transitions_2015_partial_delivery.dat").unlink()
    with pytest.raises(ValueError, match="Missing ending-year transition"):
        list(inputs.discover([folder], mapping, 5, False))
    (result,) = inputs.discover([folder], mapping, 5, True)
    assert result.transitions == {}
    (folder / "spatial_landcover_netcdf/custom_2015.nc").rename(
        folder / "spatial_landcover_netcdf/custom_2016.nc"
    )
    with pytest.raises(ValueError, match="every 5 years"):
        list(inputs.discover([folder], mapping, 5, True))


def test_regional_seed_without_local_evidence():
    areas = np.zeros((4, 3, 8))
    areas[:, 0, 0] = [3.0, 1.0, 1.0, 1.0]
    shares, sources = inputs.opening_seed(
        areas, np.array([7, 12]), np.array(["AEZ1", "AEZ1"]), np.array([True, True])
    )
    np.testing.assert_allclose(shares, [[0.75, 0.75], [0.5, 0.5]])
    np.testing.assert_array_equal(sources, [["neighborhood", "global"]] * 2)


def test_coefficient_designs_keep_the_selected_fallback(tmp_path, monkeypatch):
    assert set(runner.MODES) == {"global-pooled", "global-taxon", "aez-pooled"}
    source = pd.DataFrame(
        {
            "aez": ["AEZ1", "AEZ2", "AEZ3", "Unassigned"],
            "scope": ["aez", "aez_group", "global", "global_unassigned"],
            "response": [0.75, 0.65, 0.55, 0.55],
        }
    )
    pooled = tmp_path / "aez_pooled.csv"
    pd.DataFrame({"aez": ["AEZ1", "AEZ2", "AEZ3"], "aez_group": ["tropical"] * 3}).to_csv(pooled, index=False)
    monkeypatch.setattr(runner, "read_coefficients", lambda *args: source.copy())
    selected = runner.projection_coefficients("aez-pooled", pooled, None)
    pd.testing.assert_frame_equal(selected[source.columns], source)
    assert selected.loc[1, "aez_group"] == "tropical"
    assert pd.isna(selected.loc[3, "aez_group"])
    for excluded in ("aez-taxon", "aez_group"):
        with pytest.raises(ValueError, match="Supported projection modes"):
            runner.projection_coefficients(excluded, pooled, None)

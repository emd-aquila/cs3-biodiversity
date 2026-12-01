import netCDF4
import numpy as np
import pandas as pd
import pytest

from audit_vegetation_structure import audit, screen_habitat


@pytest.mark.parametrize(("description", "expected"), [
    ("old-growth tropical rainforest", "forest"),
    ("native prairie", "nonforest"),
    ("Forest fragment surrounded by a grassland matrix", "review"),
    ("Savanna woodland", "review"),
    ("abandoned field formerly forest", "review"),
    ("non-forest plot", "review"),
    ("control", "unresolved"),
    (None, "missing"),
])
def test_screen(description, expected):
    assert screen_habitat(description) == expected


def test_audit_preserves_status_and_keeps_evidence_separate(tmp_path):
    path = tmp_path / "static.nc"
    with netCDF4.Dataset(path, "w") as ds:
        for name, values in [
            ("lat", 89.875 - np.arange(720) / 4),
            ("lon", -179.875 + np.arange(1440) / 4),
        ]:
            ds.createDimension(name, len(values))
            ds.createVariable(name, "f8", (name,))[:] = values
        mask = np.zeros((720, 1440), dtype="i1")
        mask[0, :3] = [1, 0, 1]
        water = np.zeros((720, 1440), dtype="f4")
        water[0, 2] = 1
        ds.createVariable("fstnf", "i1", ("lat", "lon"))[:] = mask
        ds.createVariable("icwtr", "f4", ("lat", "lon"))[:] = water

    records = pd.DataFrame({
        "SSBS": list("abcde"),
        "Predominant_land_use": [
            "Primary vegetation", "Young secondary vegetation", "Primary vegetation",
            "Secondary vegetation (indeterminate age)", "Plantation forest",
        ],
        "Habitat_as_described": ["forest"] * 5,
        "Latitude": [89.875, 89.875, 89.875, np.nan, 89.875],
        "Longitude": [-179.875, -179.625, -179.375, 0, -179.875],
    })
    result = audit(records, path)
    assert result.SSBS.tolist() == list("abcd")
    assert result.vegetation_status.tolist() == ["primary", "secondary", "primary", "secondary"]
    assert result.Predominant_land_use.tolist() == records.Predominant_land_use.iloc[:4].tolist()
    assert result.luh2_potential.tolist() == ["forest", "nonforest", "unavailable", "unavailable"]
    assert result.comparison.tolist() == ["agree", "disagree", "unresolved", "unresolved"]
    with pytest.raises(ValueError, match="one row per"):
        audit(pd.concat([records, records]), path)

"""Export the updated Demeter .dat files as wide, gzip-compressed CSV tables.

Run this script with Python, NumPy and pandas. It finds scenarios alongside
itself and writes converted_transitions/<scenario>/<source stem>.csv.gz.
Each transition column gives the area in km² for a source/destination pair.
"""

import re
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path
from tempfile import NamedTemporaryFile

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
OUTPUT = ROOT / "converted_transitions"
TIMESTAMP = re.compile(r"_\d{4}-\d{2}-\d{2}_\d{2}h\d{2}m\d{2}s$")
RECORD = np.dtype([
    ("lat", "<f4"), ("lon", "<f4"), ("region_id", "<i4"), ("metric_id", "<i4"),
    ("sqkm_change", "<f4"), ("sce", "S32"), ("year", "<i4"),
    ("from_v", "S32"), ("to_v", "S32"),
])


def convert(source, scenario, year):
    if source.stat().st_size % RECORD.itemsize:
        raise ValueError(f"Incomplete binary record in {source}")
    records = np.fromfile(source, dtype=RECORD)
    if not (np.all(records["year"] == year) and np.all(records["sce"] == scenario.encode()[:32])):
        raise ValueError(f"Scenario or year disagrees with the filename in {source}")

    data = pd.DataFrame({
        "latitude": records["lat"],
        "longitude": records["lon"],
        "transition": np.char.decode(records["from_v"]) + " to " + np.char.decode(records["to_v"]),
        "area_km2": records["sqkm_change"].astype(np.float64),
    })
    if not np.isfinite(data[["latitude", "longitude", "area_km2"]]).all().all() or (data.area_km2 < 0).any():
        raise ValueError(f"Invalid coordinates or area in {source}")
    # Keep the supplied converter's cell-by-pair sum. Accumulate areas in
    # double precision so repeated records retain their original area.
    wide = data.pivot_table(index=["latitude", "longitude"], columns="transition",
                            values="area_km2", aggfunc="sum", fill_value=0)
    destination = OUTPUT / scenario / f"{source.stem}.csv.gz"
    destination.parent.mkdir(parents=True, exist_ok=True)
    with NamedTemporaryFile(dir=destination.parent, delete=False) as temp:
        temporary = Path(temp.name)
    try:
        wide.to_csv(temporary, compression={"method": "gzip", "compresslevel": 1, "mtime": 0})
        temporary.replace(destination)
    finally:
        temporary.unlink(missing_ok=True)


def convert_scenario(directory):
    scenario = TIMESTAMP.sub("", directory.name)
    sources = sorted((directory / "transition_tabular").glob("*.dat"))
    if not sources:
        raise FileNotFoundError(f"No binary transition files in {directory}")
    for source in sources:
        match = re.fullmatch(rf"lc_transitions_(\d{{4}})_{re.escape(scenario)}\.dat", source.name)
        if not match:
            raise ValueError(f"Unexpected transition filename in {directory}: {source.name}")
        convert(source, scenario, int(match[1]))
    return f"{scenario}: converted {len(sources)} files"


if __name__ == "__main__":
    directories = sorted(path for path in ROOT.glob("lnd_area_proj_*") if path.is_dir())
    if not directories:
        raise SystemExit(f"No Demeter scenario folders in {ROOT}")
    if len({TIMESTAMP.sub("", path.name) for path in directories}) != len(directories):
        raise SystemExit("Multiple folders would write to the same scenario output")
    with ProcessPoolExecutor(max_workers=min(3, len(directories))) as pool:
        for result in pool.map(convert_scenario, directories):
            print(result, flush=True)

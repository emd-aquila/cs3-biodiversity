"""Get the three NHM benchmarks used by the PREDICTS comparison analyses."""

import json
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory
import time

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from input_files import download, install_members, matches

BASE = "https://data.nhm.ac.uk/api/3/action/vds_download_queue"
BTE = "2876792f-98d9-4a8d-beee-7dc3e572e2b1"
BII = "c4c281c4-befa-4e1b-a162-ba2f25e5ae82"
JACCARD = "ef163d3f-444b-44d7-9127-dc685a33b310"


def dataset_url(resource):
    query = {"query": {"resource_ids": [resource], "query": {}}, "notifier": {"type": "none"},
             "file": {"format": "raw", "format_args": {"allow_non_datastore": True}}}
    curl = ["curl", "-fsSL", "--retry", "3", "--max-time", "90"]
    job = json.loads(subprocess.check_output([
        *curl, "-H", "Content-Type: application/json", "-d", json.dumps(query), BASE]))
    if not job["success"]:
        raise RuntimeError(f"NHM rejected request for {resource}: {job.get('error')}")
    status_url = job["result"]["status_json"]
    deadline = time.monotonic() + 900
    while time.monotonic() < deadline:
        result = json.loads(subprocess.check_output([*curl, status_url]))
        if result["status"] == "complete":
            return result["urls"]["direct"]
        if result["status"] in ("failed", "error", "cancelled"):
            raise RuntimeError(f"NHM download failed: {status_url}")
        time.sleep(3)
    raise TimeoutError(f"NHM download status: {status_url}")


def fetch_table(resource, destination, digest):
    if matches(destination, digest):
        return
    with TemporaryDirectory() as folder:
        package = Path(folder) / f"{resource}.zip"
        download(dataset_url(resource), package)
        install_members(package, {resource + ".csv": (destination, digest)})


def main():
    bte = HERE / "1970_to_2050_projections/long_data.csv"
    # The previously downloaded portal export contains the same records plus an _id column.
    if not matches(bte, "7891505356392b20f2a905decc2470c97adfacb7770d3551529d5fc1631dd83a"):
        fetch_table(BTE, bte, "43c304df7b8f7b1aad7156466f4e91c6d79dd8b53cf1703d722079d11e6b84fe")
    fetch_table(JACCARD, ROOT / "01_predicts_modeling/input/literature/newbold2016_jaccard.csv",
                "6393c264b7e8d83601602a3abbd8c6e0b1eb09dc1bca916a2bbd5ff599380f46")
    raster = HERE / "v2_1_1/extracted/bii-2015_v2-1-1.tif"
    digest = "97a0733bfc95a0db1c28f80c0624694e9b6718692bc71489842c3b00d9bc7b96"
    if not matches(raster, digest):
        with TemporaryDirectory() as folder:
            package = Path(folder) / "nhm.zip"
            nested = Path(folder) / f"{BII}.zip"
            download(dataset_url(BII), package)
            install_members(package, {nested.name: (
                nested, "4bcc68c57396a0e82670f5319fcaeb747d7a52f9d91b21d36ae6a88d099178d1")})
            install_members(nested, {raster.name: (raster, digest)})


if __name__ == "__main__":
    main()

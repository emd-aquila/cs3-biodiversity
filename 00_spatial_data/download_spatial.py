"""Fetch the AEZ and Natural Earth boundaries and the three LUH2 grids."""

import argparse
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "scripts"))
from input_files import install_file, install_zip

BOUNDARIES = {
    "aez": ("https://zenodo.org/records/18795106/files/AEZ_dataset.zip",
            "b08d27453308369767ef402fda9daed0f04d24c1cd950ea5e5e0b84a1596490d",
            "AEZ_dataset/spatial/"),
    "naturalearth_10m_countries": (
        "https://naturalearth.s3.amazonaws.com/5.1.1/10m_cultural/ne_10m_admin_0_countries.zip",
        "ce1ac7036499a0edd641fbc093cd209a98f96a49d2eca8480aaacad35138a7f6", ""),
}
LUH2 = {
    "luh2_v2h_states_850-2015.nc": (
        "LUH2_v2h/states.nc", "70faa2df4528338bca809a159e6b541c634c29f6fa8759efede8495ebc72363c"),
    "luh2_v2f_ssp245_states_2015-2100.nc": (
        "LUH2_v2f/MESSAGE/multiple-states_input4MIPs_landState_ScenarioMIP_UofMD-MESSAGE-ssp245-2-1-f_gn_2015-2100.nc",
        "352be4b2027c45e835421932298ee44be51cb37d637da3c7780b562fb4c5ae1a"),
    "luh2_v2h_static_quarterdeg.nc": (
        "LUH2_v2h/staticData_quarterdeg.nc", "282ee858d7aa43143c0f301c44c02dcbc451ecfc6983ed22dfcc97a51e30afab"),
}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("group", nargs="?", choices=("all", "boundaries", "luh2"), default="all")
    group = parser.parse_args().group
    if group in ("all", "boundaries"):
        for folder, (url, digest, prefix) in BOUNDARIES.items():
            members = {}
            for line in (HERE / "boundaries.sha256").read_text().splitlines():
                checksum, path = line.split("  ", 1)
                if Path(path).parent.name == folder:
                    members[prefix + Path(path).name] = (HERE / path, checksum)
            install_zip(url, digest, members)
    if group in ("all", "luh2"):
        for name, (remote, digest) in LUH2.items():
            install_file(f"https://luh.umd.edu/LUH2/{remote}", HERE / "luh2" / name, digest)


if __name__ == "__main__":
    main()

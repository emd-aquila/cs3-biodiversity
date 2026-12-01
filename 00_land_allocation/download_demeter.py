"""Fetch the original EPPA–Demeter deliveries from the project's data release."""

import argparse
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "scripts"))
from input_files import install_zip

RELEASE = "https://github.com/emd-aquila/cs3-biodiversity/releases/download/demeter-inputs-2026-11-25"


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--delivery", choices=("initial", "updated", "both"), default="both")
    parser.add_argument("--scenario", choices=[f"{i:02}" for i in range(17)])
    args = parser.parse_args()
    checksums = {}
    for line in (HERE / "demeter-checksums.sha256").read_text().splitlines():
        digest, name = line.split("  ", 1)
        checksums[name] = digest
    for name, digest in checksums.items():
        if not name.endswith(".zip"):
            continue
        delivery, scenario = Path(name).stem.split("-", 1)
        if args.delivery not in ("both", delivery):
            continue
        if args.scenario and scenario.split("_")[3] != args.scenario:
            continue
        directory = f"{delivery}_Demeter_runs/"
        members = {path.removeprefix(directory): (HERE / path, checksum)
                   for path, checksum in checksums.items()
                   if path.startswith(f"{directory}{scenario}/")}
        if len(members) != 18:
            raise ValueError(f"Incomplete scenario manifest for {name}")
        install_zip(f"{RELEASE}/{name}", digest, members)
        print(f"Verified {delivery} {scenario}", flush=True)


if __name__ == "__main__":
    main()

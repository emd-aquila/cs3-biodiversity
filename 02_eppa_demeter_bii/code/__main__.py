"""Command-line entry point for EPPA–Demeter projections."""

import argparse
import subprocess
from pathlib import Path

from .coefficients import MODES, POOLED_RELATIVE_PATH, PREDICTS_OUTPUT
from .crosswalk import FOREST_HISTORY_PROFILE, RUN_PROFILES, delivery_profiles
from .figures import render
from .inputs import (
    DEFAULT_DELIVERY,
    DELIVERIES,
    OUTPUT,
    YEARS,
    decode_transitions,
    discover,
    pivot_transitions,
    select_runs,
)
from .pipeline import fit_pooled, inventory, project, score_paths, verify
from .products import GEOGRAPHIES, export_year, reaggregate, write_csv


def _parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description="Project land-use biodiversity intactness onto the Demeter grid.")
    parser.add_argument("--delivery", choices=DELIVERIES, help=f"Demeter delivery (default: {DEFAULT_DELIVERY})")
    parser.add_argument("--input", type=Path, help="override the folder containing the scenario runs")
    parser.add_argument("--output", type=Path, help="override the delivery-specific output root")
    parser.add_argument("--predicts-output", type=Path, default=PREDICTS_OUTPUT,
                        help="PREDICTS output directory containing the coefficient exports")
    commands = parser.add_subparsers(dest="command", required=True)

    def with_scenarios(command, help_text):
        sub = commands.add_parser(command, help=help_text)
        sub.add_argument("--scenario", action="append", help="scenario number or full name; repeat to select several")
        return sub

    def with_crosswalk(sub):
        sub.add_argument("--crosswalk", choices=RUN_PROFILES)

    with_scenarios("audit", "check the run inventory and reconcile transition areas with land-cover snapshots")
    commands.add_parser("fit-pooled", help="fit pooled PREDICTS models and select the eight-study AEZ coefficients")
    for command, help_text in (
        ("run", "make scored cell files, summary tables, and GeoTIFFs"),
        ("figures", "make PNG maps and trajectories from the completed projections"),
        ("verify", "reconstruct summary tables and check every cell score and GeoTIFF"),
    ):
        sub = with_scenarios(command, help_text)
        sub.add_argument("--coefficients", choices=[*MODES, "all"], action="append",
                         help="coefficient mode, repeat to request several (default: aez-taxon)")
        with_crosswalk(sub)
        if command == "run":
            sub.add_argument("--primary-forest-seed", type=Path,
                             help="optional cell_id,primary_share CSV for the forest-history baseline")
        if command == "figures":
            sub.add_argument("--trajectories-only", action="store_true", help="render the all-scenario charts only")

    convert = commands.add_parser("convert", help="export a decoded Demeter transition file")
    convert.add_argument("--scenario", required=True)
    convert.add_argument("--year", type=int, choices=YEARS, required=True)
    convert.add_argument("--format", choices=("long", "wide"), default="long")
    convert.add_argument("--file", type=Path, required=True, help="CSV path (can end in .csv.gz)")

    aggregate = with_scenarios("aggregate", "summarize saved cell scores by geographic grouping")
    aggregate.add_argument("--coefficients", choices=MODES, default="aez-taxon")
    with_crosswalk(aggregate)
    aggregate.add_argument("--by", choices=GEOGRAPHIES, action="append", required=True)
    aggregate.add_argument("--file", type=Path, required=True)

    export = commands.add_parser("export", help="export saved cell scores for a given scenario and year")
    export.add_argument("--scenario", required=True)
    export.add_argument("--year", type=int, choices=YEARS, required=True)
    export.add_argument("--cell-id", action="append", type=int, help="repeat to export selected cells")
    export.add_argument("--coefficients", choices=MODES, default="aez-taxon")
    with_crosswalk(export)
    export.add_argument("--file", type=Path, required=True, help="CSV path (can end in .csv.gz)")
    return parser


def main() -> None:
    parser = _parser()
    args = parser.parse_args()
    try:
        predicts_output = args.predicts_output.resolve()
        pooled_file = predicts_output / POOLED_RELATIVE_PATH
        if args.command == "fit-pooled":
            fit_pooled(pooled_file.parent, predicts_output)
            return
        source = args.input or DELIVERIES[args.delivery or DEFAULT_DELIVERY]
        available = discover(source, args.delivery)
        delivery = available[0].delivery
        profiles = delivery_profiles(delivery)
        crosswalk = getattr(args, "crosswalk", None) or profiles[0]
        if crosswalk not in profiles:
            raise ValueError(f"{delivery} delivery supports these crosswalks: {", ".join(profiles)}")
        default_output = OUTPUT / "balanced_bray_curtis"
        if delivery == "updated":
            default_output /= delivery
        base = (args.output or default_output).resolve()
        output = base if crosswalk == profiles[0] else base / crosswalk
        selectors = args.scenario
        if isinstance(selectors, str):
            selectors = [selectors]
        selected = select_runs(available, selectors)
        reference = next((run for run in available if run.number == "00"), available[0])
        mode = getattr(args, "coefficients", None) or "aez-taxon"
        requested = mode if isinstance(mode, list) else [mode]
        modes = list(MODES) if "all" in requested else list(dict.fromkeys(requested))
        if args.command == "audit":
            inventory(selected, reference, output)
        elif args.command == "run":
            if args.primary_forest_seed is not None and crosswalk != FOREST_HISTORY_PROFILE:
                raise ValueError("A primary forest seed requires the forest-history crosswalk")
            if "aez-pooled" in modes and not pooled_file.exists():
                fit_pooled(pooled_file.parent, predicts_output)
            project(selected, reference, modes, pooled_file, output, crosswalk, args.primary_forest_seed,
                    predicts_output / "06_meeting_followup")
        elif args.command == "figures":
            for name in modes:
                score_paths(selected, output / name)
            render([output / name for name in modes], selected, crosswalk, args.trajectories_only)
        elif args.command == "verify":
            verify(selected, modes, output)
        elif args.command == "convert":
            run = selected[0]
            flows = decode_transitions(run.transition(args.year), run.scenario, args.year, run.classes)
            write_csv(pivot_transitions(flows) if args.format == "wide" else flows, args.file)
        elif args.command == "aggregate":
            files = score_paths(selected, output / mode)
            write_csv(reaggregate(files, tuple(dict.fromkeys(args.by))), args.file)
        elif args.command == "export":
            file = score_paths(selected, output / mode)[0]
            write_csv(export_year(file, args.year, args.cell_id), args.file)
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        parser.exit(1, f"Demeter BII: {error}\n")


if __name__ == "__main__":
    main()

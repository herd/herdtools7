#!/usr/bin/env python3
"""Assemble the simulator frontend with a built herd-www runtime."""

import argparse
from pathlib import Path
import subprocess
import sys
import tempfile

from package_simulator import prepare_public
from simulator_files import check_separate, publish


def check_paths(source, runtime, output, stage_runtime_only=False):
    # Development staging owns only the generated public/ directory in source.
    inputs = [] if stage_runtime_only and output == source / "public" else [source]
    if not stage_runtime_only or output != runtime:
        inputs.append(runtime)
    check_separate(output, inputs)
    if Path(__file__).resolve().is_relative_to(output):
        raise ValueError("Output must not contain the assembly script")


def stage(source, runtime, output, license_file, books, ui_revision=None, runtime_revision=None):
    check_paths(source, runtime, output, stage_runtime_only=True)
    if runtime == output:
        prepare_public(source, runtime, output, license_file, books, ui_revision, runtime_revision)
        return
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".simulator-", dir=output.parent) as temporary:
        work = Path(temporary)
        public = work / "public"
        prepare_public(source, runtime, public, license_file, books, ui_revision, runtime_revision)
        publish(public, output, work)
    print(f"Simulator runtime staged in {output}")


def build(source, runtime, output, license_file, books, ui_revision, runtime_revision, npm="npm"):
    check_paths(source, runtime, output)
    stage(source, runtime, source / "public", license_file, books, ui_revision, runtime_revision)
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".simulator-", dir=output.parent) as temporary:
        work = Path(temporary)
        dist = work / "dist"
        subprocess.run([npm, "ci", "--no-audit", "--no-fund"], cwd=source, check=True)
        subprocess.run([npm, "run", "build", "--", "--outDir", str(dist)], cwd=source, check=True)
        if not (dist / "index.html").is_file():
            raise FileNotFoundError(f"Frontend build did not produce {dist / 'index.html'}")
        publish(dist, output, work)
    print(f"Simulator site assembled in {output}")


def main():
    here = Path(__file__).resolve().parent
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", type=Path, default=here / "frontend")
    parser.add_argument("--runtime", type=Path, default=here / "frontend/public")
    parser.add_argument("--output", type=Path, default=here / "simulator")
    parser.add_argument("--license", type=Path, default=here.parent / "LICENSE.txt")
    parser.add_argument("--book", action="append", required=True)
    parser.add_argument("--npm", default="npm", help="npm executable name or absolute path")
    parser.add_argument("--stage-runtime", action="store_true",
                        help="Stage runtime assets into --output, allowing --source/public")
    parser.add_argument("--ui-revision")
    parser.add_argument("--runtime-revision")
    args = parser.parse_args()
    try:
        if args.output.is_symlink():
            raise ValueError("Output must not be a symlink")
        if args.stage_runtime:
            stage(args.source.resolve(), args.runtime.resolve(), args.output.resolve(),
                  args.license.resolve(), list(dict.fromkeys(args.book)),
                  args.ui_revision, args.runtime_revision)
        else:
            build(args.source.resolve(), args.runtime.resolve(), args.output.resolve(),
                  args.license.resolve(), list(dict.fromkeys(args.book)),
                  args.ui_revision, args.runtime_revision, args.npm)
    except (OSError, ValueError, KeyError, IndexError, subprocess.CalledProcessError) as error:
        print(f"Simulator assembly failed: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

#!/usr/bin/env python3
"""Prepare a buildable frontend project from a built herd-www runtime."""

import argparse
import json
from pathlib import Path
import shutil
import sys
import tempfile

from catalogue_metadata import write_json
from simulator_files import (check_separate, copy_frontend, copy_frontend_notices,
                             publish, stage_runtime, validate_runtime, write_runtime_metadata)


def prepare_public(source, runtime, public, license_file, books, ui_revision=None, runtime_revision=None):
    if runtime == public:
        validate_runtime(runtime)
        write_runtime_metadata(public, license_file, books)
        # This generated directory can retain books from a previous BOOKS selection.
        for path in (public / "catalogue").iterdir():
            if path.is_dir() and path.name not in books:
                shutil.rmtree(path)
    else:
        stage_runtime(runtime, public, license_file, books)
    copy_frontend_notices(source, public / "notices")
    build_info = {
        "frontend": {"revision": ui_revision}, "runtime": {"revision": runtime_revision},
        "catalogues": books,
    }
    write_json(public / "build-info.json", build_info)


def prepare_project(source, runtime, project, license_file, books, ui_revision=None, runtime_revision=None):
    """Portable project layout used only for source archives."""
    copy_frontend(source, project)
    public = project / "public"
    if public.exists():
        shutil.rmtree(public)
    prepare_public(project, runtime, public, license_file, books, ui_revision, runtime_revision)
    package = json.loads((project / "package.json").read_text())
    info = {
        "frontend": {"name": package["name"], "version": package["version"], "revision": ui_revision},
        "runtime": {"revision": runtime_revision},
    }
    (project / "bundle-info.json").write_text(json.dumps(info, indent=2) + "\n")
    return info


def prepare(source, www, license_file, books, ui_revision=None, runtime_revision=None):
    check_separate(www, [source])
    with tempfile.TemporaryDirectory(prefix=".simulator-", dir=www.parent) as temporary:
        work = Path(temporary)
        staged = work / "www"
        # Replace only our generated source/manifest; retain all other runtime assets.
        shutil.copytree(www, staged, ignore=lambda directory, names:
                        ["frontend", "bundle-info.json"] if Path(directory) == www else [])
        info = prepare_project(source, staged, staged / "frontend", license_file, books,
                               ui_revision, runtime_revision)
        publish(staged, www, work)
    print(f"Frontend project prepared in {www / 'frontend'}")
    return info


def prepare_output(source, runtime, output, license_file, books, ui_revision=None, runtime_revision=None):
    check_separate(output, [source, runtime, Path(__file__).resolve()])
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix=".simulator-", dir=output.parent) as temporary:
        work = Path(temporary)
        project = work / "frontend"
        info = prepare_project(source, runtime, project, license_file, books, ui_revision, runtime_revision)
        publish(project, output, work)
    print(f"Frontend project prepared in {output}")
    return info


def main():
    here = Path(__file__).resolve().parent
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", type=Path, default=here / "frontend")
    parser.add_argument("--www", type=Path, help="Legacy: prepare frontend/ inside an existing runtime")
    parser.add_argument("--runtime", type=Path, default=here / "frontend/public")
    parser.add_argument("--output", type=Path, default=here / "packages/frontend")
    parser.add_argument("--book", action="append", required=True)
    parser.add_argument("--license", type=Path, default=here.parent / "LICENSE.txt")
    parser.add_argument("--ui-revision")
    parser.add_argument("--runtime-revision")
    args = parser.parse_args()
    try:
        if args.www is not None:
            prepare(args.source.resolve(), args.www.resolve(), args.license.resolve(),
                    args.book, args.ui_revision, args.runtime_revision)
        else:
            if args.output.is_symlink():
                raise ValueError("Output must not be a symlink")
            prepare_output(args.source.resolve(), args.runtime.resolve(), args.output.resolve(),
                           args.license.resolve(), args.book, args.ui_revision, args.runtime_revision)
    except (OSError, ValueError, KeyError, IndexError) as error:
        print(f"Simulator preparation failed: {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

#!/usr/bin/env python3
"""Lint repository shelf structure and file references using the standard library."""

import argparse
import json
from pathlib import Path
import sys

from catalogue_metadata import shelf_defaults
from catalogue_to_json import read_shelf


def lint_shelf(path):
    shelf = read_shelf(path) if path.suffix == ".py" else json.loads(path.read_text())
    errors = []

    # Keep these focused checks aligned with shelf.schema.json.
    def files(field, names, required=False):
        if not isinstance(names, list) or (required and not names):
            errors.append(f"{field}: expected {'a nonempty' if required else 'a'} list of files")
        elif any(not isinstance(name, str) or not name or any(c in name for c in "\\:?#%")
                 for name in names):
            errors.append(f"{field}: invalid file path")
        elif len(names) != len(set(names)):
            errors.append(f"{field}: duplicate files")

    if not isinstance(shelf, dict):
        return ["shelf: expected an object"]
    record = shelf.get("record")
    if not isinstance(record, str) or not record.strip():
        errors.append("record: expected a nonempty label")
    for field in ("cats", "cfgs", "illustrative_tests"):
        files(field, shelf.get(field), required=True)
    if shelf.get("bells") is not None:
        files("bells", shelf["bells"])
    compatibilities = shelf.get("compatibilities")
    if compatibilities is not None:
        if not isinstance(compatibilities, list):
            errors.append("compatibilities: expected a list")
        else:
            for index, compatibility in enumerate(compatibilities):
                field = f"compatibilities/{index}"
                if not isinstance(compatibility, dict) or compatibility.keys() - {"cats", "bells", "litmuses"}:
                    errors.append(f"{field}: expected an object with cats, bells or litmuses")
                    continue
                for name, names in compatibility.items():
                    files(f"{field}/{name}", names)
    if errors:
        return errors
    for field in ("cats", "cfgs", "illustrative_tests", "bells"):
        for name in shelf.get(field) or []:
            if not (path.parent / name).is_file():
                errors.append(f"{field}: missing file {name}")
    if "defaults" in shelf and shelf["defaults"] != shelf_defaults(shelf):
        errors.append("defaults must select the first model, configuration and test")
    for compatibility in shelf.get("compatibilities") or []:
        for field, source in (("cats", "cats"), ("bells", "bells"), ("litmuses", "illustrative_tests")):
            for name in compatibility.get(field, []):
                if name not in (shelf.get(source) or []):
                    errors.append(f"compatibilities/{field}: file is not in the shelf: {name}")
    return errors


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shelves", type=Path, nargs="+")
    args = parser.parse_args()
    failed = False
    for path in args.shelves:
        try:
            errors = lint_shelf(path)
        except (OSError, ValueError, TypeError, SyntaxError) as error:
            errors = [str(error)]
        for error in errors:
            print(f"{path}: {error}", file=sys.stderr)
            failed = True
    return int(failed)


if __name__ == "__main__":
    sys.exit(main())

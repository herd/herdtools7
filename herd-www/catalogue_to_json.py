#!/usr/bin/env python3
"""Convert a repository catalogue shelf to browser JSON."""

import argparse
import json
import os
from pathlib import Path
import runpy

from catalogue_metadata import shelf_defaults


def read_shelf(path):
    path = path.resolve()
    previous = Path.cwd()
    try:
        # Some repository shelves discover tests with relative glob patterns.
        os.chdir(path.parent)
        values = runpy.run_path(str(path))
    finally:
        os.chdir(previous)
    fields = ("record", "cats", "cfgs", "illustrative_tests", "bells", "compatibilities")
    return {name: values[name] for name in fields if name in values}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("shelf", type=Path, nargs="?", default=Path("shelf.py"))
    args = parser.parse_args()
    shelf = read_shelf(args.shelf)
    shelf["cats"] = shelf["cats"] + sorted(
        cat.relative_to(args.shelf.parent).as_posix()
        for cat in args.shelf.parent.glob("cats/*/aarch64.cat")
    )
    shelf["defaults"] = shelf_defaults(shelf)
    print(json.dumps(shelf))


if __name__ == "__main__":
    main()

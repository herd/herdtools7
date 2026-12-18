#!/usr/bin/env python3
"""Generate the browser catalogue index from runtime shelves."""

import argparse
import json
from pathlib import Path


def write_json(path, value):
    text = json.dumps(value, indent=2) + "\n"
    if not path.is_file() or path.read_text() != text:
        path.write_text(text)


def shelf_defaults(shelf):
    return {"cat": shelf["cats"][0], "cfg": shelf["cfgs"][0], "test": shelf["illustrative_tests"][0]}


def write_catalogue_index(catalogue_dir, books):
    books = list(books)
    if not books:
        raise ValueError("At least one catalogue must be selected")
    catalogues = []
    for book in books:
        shelf = json.loads((catalogue_dir / book / "shelf.json").read_text())
        catalogues.append(
            {
                "id": book,
                "label": shelf["record"],
                "shelf": f"catalogue/{book}/shelf.json",
                # First entries are the defaults by convention.
                "defaults": shelf_defaults(shelf),
            }
        )
    index = {"defaultCatalogue": books[0], "catalogues": catalogues}
    write_json(catalogue_dir / "index.json", index)
    return index


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--catalogue", type=Path, required=True)
    parser.add_argument("--book", action="append", required=True)
    args = parser.parse_args()
    write_catalogue_index(args.catalogue, args.book)

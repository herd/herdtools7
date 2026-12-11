"""Contract tests for generated simulator catalogue metadata."""

import json
from pathlib import Path
import sys
import tempfile
import unittest


HERD_WWW = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(HERD_WWW))

from catalogue_metadata import write_catalogue_index  # noqa: E402


class CatalogueMetadataTests(unittest.TestCase):
    def setUp(self):
        self.tempdir = tempfile.TemporaryDirectory()
        self.addCleanup(self.tempdir.cleanup)
        self.catalogue = Path(self.tempdir.name) / "catalogue"
        self.catalogue.mkdir()

    def write_shelf(self, book):
        directory = self.catalogue / book
        directory.mkdir(parents=True, exist_ok=True)
        shelf = {
            "record": f"Models for {book}",
            "cats": [f"cats/{book}.cat", "cats/other.cat"],
            "cfgs": ["cfgs/web.cfg", "cfgs/other.cfg"],
            "illustrative_tests": ["tests/MP.litmus", "tests/other.litmus"],
        }
        shelf_path = directory / "shelf.json"
        shelf_path.write_text(json.dumps(shelf, indent=2) + "\n")
        return shelf_path

    def test_selected_books_keep_their_order_and_use_first_entry_defaults(self):
        self.write_shelf("aarch64")
        shelf = self.write_shelf("x86")
        before = shelf.read_bytes()
        self.write_shelf("linux")
        index_path = self.catalogue / "index.json"
        index_path.write_text("old index must not be read")
        index = write_catalogue_index(self.catalogue, books=["x86", "aarch64"])
        self.assertEqual([entry["id"] for entry in index["catalogues"]],
                         ["x86", "aarch64"])
        self.assertEqual(index["defaultCatalogue"], "x86")
        self.assertEqual(index["catalogues"][0], {
            "id": "x86", "label": "Models for x86", "shelf": "catalogue/x86/shelf.json",
            "defaults": {"cat": "cats/x86.cat", "cfg": "cfgs/web.cfg", "test": "tests/MP.litmus"},
        })
        self.assertEqual(json.loads(index_path.read_text()), index)
        self.assertEqual(shelf.read_bytes(), before)

    def test_books_are_required(self):
        with self.assertRaisesRegex(ValueError, "At least one catalogue"):
            write_catalogue_index(self.catalogue, books=[])
        self.assertFalse((self.catalogue / "index.json").exists())

    def test_bad_shelf_does_not_publish_a_partial_index(self):
        self.write_shelf("aarch64")
        self.write_shelf("x86").write_text("not JSON")
        index_path = self.catalogue / "index.json"
        index_path.write_text("previous index")
        with self.assertRaises(ValueError):
            write_catalogue_index(self.catalogue, books=["aarch64", "x86"])
        self.assertEqual(index_path.read_text(), "previous index")


if __name__ == "__main__":
    unittest.main()

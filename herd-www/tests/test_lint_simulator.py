"""Check the dependency-free shelf lint contract."""

import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


HERD_WWW = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(HERD_WWW))

from lint_simulator import lint_shelf  # noqa: E402


class LintSimulatorTests(unittest.TestCase):
    def setUp(self):
        self.tempdir = tempfile.TemporaryDirectory()
        self.addCleanup(self.tempdir.cleanup)
        self.root = Path(self.tempdir.name)
        self.shelf_path = self.root / "shelf.json"
        self.shelf = {
            "record": "Example", "cats": ["model.cat"], "cfgs": ["run.cfg"],
            "illustrative_tests": ["test.litmus"], "bells": ["model.bell"],
        }
        for name in ("model.cat", "run.cfg", "test.litmus", "model.bell"):
            (self.root / name).write_text("")

    def lint(self, shelf=None):
        self.shelf_path.write_text(json.dumps(self.shelf if shelf is None else shelf))
        return lint_shelf(self.shelf_path)

    def test_valid_shelf_allows_empty_configuration_files(self):
        self.assertEqual(self.lint(), [])

    def test_schema_rejects_missing_wrong_empty_and_duplicate_fields(self):
        for field, value in (
            ("record", " "), ("cats", "model.cat"), ("cats", []),
            ("cfgs", []), ("illustrative_tests", []), ("bells", 42),
            ("cats", ["model.cat", "model.cat"]), ("cfgs", [False]),
            ("cats", ["bad:name.cat"]), ("compatibilities", [{}, "wrong"]),
        ):
            with self.subTest(field=field, value=value):
                errors = self.lint({**self.shelf, field: value})
                self.assertTrue(any(field in error for error in errors), errors)
        del self.shelf["record"]
        self.assertTrue(any("record" in error for error in self.lint()))

    def test_non_object_shelves_are_rejected(self):
        for shelf in (None, [], "wrong", 42):
            with self.subTest(shelf=shelf):
                self.shelf_path.write_text(json.dumps(shelf))
                self.assertTrue(lint_shelf(self.shelf_path))

    def test_optional_fields_allow_null_and_empty_values(self):
        for value in (None, []):
            with self.subTest(value=value):
                self.assertEqual(self.lint({**self.shelf, "bells": value, "compatibilities": value}), [])
        self.assertEqual(self.lint({**self.shelf, "compatibilities": [{}]}), [])

    def test_defaults_and_compatibility_shapes_are_rejected(self):
        defaults = {"cat": "model.cat", "cfg": "run.cfg", "test": "test.litmus"}
        for field, values in (
            ("defaults", (None, [], {}, {**defaults, "extra": "model.cat"}, {**defaults, "cat": 42})),
            ("compatibilities", ({}, "wrong", [None], [{"unknown": []}], [{"cats": None}],
                                 [{"cats": ["model.cat", "model.cat"]}], [{"cats": [["model.cat"]]}])),
        ):
            for value in values:
                with self.subTest(field=field, value=value):
                    self.assertTrue(any(field in error for error in self.lint({**self.shelf, field: value})))

    def test_missing_references_are_reported_for_each_file_kind(self):
        for field in ("cats", "cfgs", "illustrative_tests", "bells"):
            with self.subTest(field=field):
                errors = self.lint({**self.shelf, field: ["missing"]})
                self.assertIn(f"{field}: missing file missing", errors)

    def test_defaults_and_compatibility_references_must_match_the_shelf(self):
        self.shelf["defaults"] = {"cat": "model.cat", "cfg": "run.cfg", "test": "test.litmus"}
        self.shelf["compatibilities"] = [{"cats": ["model.cat"], "bells": ["model.bell"], "litmuses": ["test.litmus"]}]
        self.assertEqual(self.lint(), [])
        (self.root / "other.cat").touch()
        self.shelf["cats"].append("other.cat")
        self.shelf["defaults"]["cat"] = "other.cat"
        self.assertTrue(any("defaults" in error for error in self.lint()))
        self.shelf.pop("defaults")
        (self.root / "unlisted.cat").touch()
        self.shelf["compatibilities"][0]["cats"] = ["unlisted.cat"]
        self.assertTrue(any("compatibilities/cats" in error for error in self.lint()))

    def test_python_shelves_use_their_own_directory_for_globs(self):
        shelf = self.root / "shelf.py"
        shelf.write_text(
            "import glob\nrecord='Example'\ncats=['model.cat']\ncfgs=['run.cfg']\n"
            "illustrative_tests=glob.glob('*.litmus')\n"
        )
        previous = Path.cwd()
        self.assertEqual(lint_shelf(shelf), [])
        self.assertEqual(Path.cwd(), previous)
        result = subprocess.run(
            [sys.executable, "-B", str(HERD_WWW / "lint_simulator.py"), str(shelf)],
            capture_output=True, text=True, check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        shelf.write_text("record='Example'\ncats='wrong'\ncfgs=[]\nillustrative_tests=[]\n")
        result = subprocess.run(
            [sys.executable, "-B", str(HERD_WWW / "lint_simulator.py"), str(shelf)],
            capture_output=True, text=True, check=False,
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("cats", result.stderr)

    def test_git_lint_rejects_force_added_ignored_source_files(self):
        subprocess.run(["git", "init", "-q", str(self.root)], check=True)
        web = self.root / "herd-www"
        web.mkdir()
        shutil.copy2(HERD_WWW / "Makefile", web / "Makefile")
        (self.root / ".gitignore").write_text("*.log\n")
        (web / "build.log").write_text("local output")
        command = ["make", "lint-simulator-source"]
        result = subprocess.run(command, cwd=web, capture_output=True, text=True, check=False)
        self.assertEqual(result.returncode, 0, result.stderr)
        subprocess.run(["git", "-C", str(self.root), "add", "-f", "herd-www/build.log"], check=True)
        result = subprocess.run(command, cwd=web, capture_output=True, text=True, check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("build.log", result.stdout)


if __name__ == "__main__":
    unittest.main()

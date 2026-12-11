"""Assembly orchestration; source selection and metadata have their own suites."""

import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


TESTS = Path(__file__).resolve().parent
ASSEMBLER = TESTS.parent / "assemble_simulator.py"


def write_files(root, files):
    for name, data in files.items():
        path = root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)


def snapshot(root):
    return {p.relative_to(root): p.read_bytes() for p in root.rglob("*") if p.is_file()}


class AssembleSimulatorTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.source = self.root / "UI source with spaces"
        self.runtime = self.root / "runtime with spaces"
        self.output = self.root / "assembled site"
        self.license = self.root / "LICENSE.txt"
        self.npm = self.root / "fake npm"
        self.npm_log = self.root / "npm.jsonl"
        self.license.write_bytes(b"herdtools licence\n")
        self.npm.write_text(f"#!{sys.executable}\n" + (TESTS / "fixtures/fake_npm.py").read_text())
        self.npm.chmod(0o755)
        write_files(self.source, {
            "package.json": b'{"name":"herd-simulator","version":"0.1.0"}',
            "package-lock.json": b'{"lockfileVersion":3}',
            "index.html": b"<main></main>",
            "src/main.js": b"export default 1;",
        })
        write_files(self.runtime, {
            "jerd.js": b"runtime",
            "weblib/model.cat": b"library model",
            "catalogue/aarch64/model.cat": b"model",
            "catalogue/aarch64/run.cfg": b"configuration",
            "catalogue/aarch64/test.litmus": b"test",
            "catalogue/aarch64/shelf.json": json.dumps({
                "record": "AArch64", "cats": ["model.cat"], "cfgs": ["run.cfg"],
                "illustrative_tests": ["test.litmus"],
            }).encode(),
            "catalogue/linux/shelf.json": b'{"record":"Linux"}',
        })

    def run_assembler(self, *extra, fail_npm="", missing_index=False):
        return subprocess.run(
            [sys.executable, "-B", str(ASSEMBLER), "--source", str(self.source),
             "--runtime", str(self.runtime), "--output", str(self.output),
             "--license", str(self.license), "--book", "aarch64", "--npm", str(self.npm), *extra],
            capture_output=True, text=True, timeout=120,
            env={**os.environ, "SIMULATOR_NPM_LOG": str(self.npm_log),
                 "SIMULATOR_FAIL_NPM": fail_npm, "SIMULATOR_SKIP_INDEX": "1" if missing_index else ""},
        )

    def npm_calls(self):
        return [json.loads(line) for line in self.npm_log.read_text().splitlines()]

    def test_build_uses_source_project_and_publishes_selected_runtime(self):
        source_before, runtime_before = snapshot(self.source), snapshot(self.runtime)
        write_files(self.output, {"stale.html": b"previous site"})
        result = self.run_assembler("--ui-revision", "ui-1", "--runtime-revision", "rt-2")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.output / "index.html").read_text(), "<html>built</html>")
        self.assertEqual((self.output / "jerd.js").read_bytes(), b"runtime")
        self.assertTrue((self.output / "catalogue/aarch64/shelf.json").is_file())
        self.assertFalse((self.output / "catalogue/linux").exists())
        self.assertFalse((self.output / "stale.html").exists())
        self.assertEqual(json.loads((self.output / "build-info.json").read_text()), {
            "frontend": {"revision": "ui-1"}, "runtime": {"revision": "rt-2"},
            "catalogues": ["aarch64"],
        })
        authored = {name: data for name, data in snapshot(self.source).items() if name.parts[0] != "public"}
        self.assertEqual(authored, source_before)
        self.assertEqual((self.source / "public/jerd.js").read_bytes(), b"runtime")
        self.assertFalse((self.source / "bundle-info.json").exists())
        self.assertEqual(snapshot(self.runtime), runtime_before)
        calls = self.npm_calls()
        self.assertEqual(calls[0]["args"], ["ci", "--no-audit", "--no-fund"])
        self.assertEqual(calls[1]["args"][:4], ["run", "build", "--", "--outDir"])
        self.assertTrue(Path(calls[1]["args"][4]).is_absolute())
        self.assertEqual(Path(calls[0]["cwd"]), self.source.resolve())
        self.assertEqual(calls[0]["cwd"], calls[1]["cwd"])

    def test_rebuild_uses_generated_public_runtime_with_existing_dist(self):
        public = self.source / "public"
        shutil.copytree(self.runtime, public)
        write_files(self.source / "dist", {"keep.txt": b"separate frontend output"})
        authored_before = {name: data for name, data in snapshot(self.source).items() if name.parts[0] != "public"}
        for runtime in (b"first runtime", b"updated runtime"):
            with self.subTest(runtime=runtime):
                (public / "jerd.js").write_bytes(runtime)
                write_files(self.output, {"stale.html": b"previous site"})
                result = self.run_assembler("--runtime", str(public))
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual((self.output / "jerd.js").read_bytes(), runtime)
                self.assertFalse((self.output / "stale.html").exists())
                self.assertFalse((public / "catalogue/linux").exists())
                authored = {name: data for name, data in snapshot(self.source).items() if name.parts[0] != "public"}
                self.assertEqual(authored, authored_before)
        self.assertEqual(len(self.npm_calls()), 4)

    def test_stage_runtime_replaces_only_public_without_running_npm(self):
        before = snapshot(self.source)
        public = self.source / "public"
        write_files(public, {"stale.txt": b"previous asset"})
        result = self.run_assembler("--stage-runtime", "--output", str(public))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((public / "jerd.js").read_bytes(), b"runtime")
        self.assertFalse((public / "stale.txt").exists())
        self.assertFalse(self.npm_log.exists())
        remaining = {name: data for name, data in snapshot(self.source).items() if name.parts[0] != "public"}
        self.assertEqual(remaining, before)

    def test_preparation_failure_preserves_site_and_development_assets(self):
        (self.runtime / "catalogue/aarch64/shelf.json").write_text("not JSON")
        public = self.source / "public"
        write_files(public, {"keep.txt": b"previous development asset"})
        public_before = snapshot(public)
        for mode, output in (((), self.output), (("--stage-runtime",), self.source / "public")):
            with self.subTest(mode=mode):
                write_files(output, {"keep.txt": b"previous artifact"})
                before = snapshot(output)
                result = self.run_assembler(*mode, "--output", str(output))
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("Simulator assembly failed", result.stderr)
                self.assertEqual(snapshot(output), before)
                self.assertEqual(snapshot(public), before if output == public else public_before)
                self.assertFalse(self.npm_log.exists())

    def test_npm_failure_preserves_output(self):
        write_files(self.output, {"keep.txt": b"previous artifact"})
        before = snapshot(self.output)
        for command, count in (("ci", 1), ("build", 2)):
            with self.subTest(command=command):
                self.npm_log.unlink(missing_ok=True)
                result = self.run_assembler(fail_npm=command)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(command, result.stderr)
                self.assertEqual(snapshot(self.output), before)
                self.assertEqual(len(self.npm_calls()), count)

    def test_successful_npm_without_index_preserves_output(self):
        write_files(self.output, {"keep.txt": b"previous artifact"})
        before = snapshot(self.output)
        result = self.run_assembler(missing_index=True)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Frontend build did not produce", result.stderr)
        self.assertIn("dist/index.html", result.stderr)
        self.assertEqual(snapshot(self.output), before)
        self.assertEqual(self.npm_calls()[-1]["args"][:4], ["run", "build", "--", "--outDir"])

    def test_output_cannot_overlap_inputs(self):
        for mode, output in (
            ((), self.source / "public"), ((), self.runtime / "site"), ((), self.root),
            (("--stage-runtime",), self.source / "src"),
            (("--stage-runtime",), self.runtime / "public"),
        ):
            with self.subTest(mode=mode, output=output):
                result = self.run_assembler(*mode, "--output", str(output))
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("overlap", result.stderr)
        result = self.run_assembler("--stage-runtime", "--runtime", str(self.source),
                                    "--output", str(self.source / "public"))
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("overlap", result.stderr)
        self.assertFalse(self.npm_log.exists())

    def test_output_cannot_replace_a_file(self):
        self.output.write_bytes(b"existing file")
        for mode in ((), ("--stage-runtime",)):
            with self.subTest(mode=mode):
                result = self.run_assembler(*mode)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("Output must be a directory", result.stderr)
                self.assertEqual(self.output.read_bytes(), b"existing file")


if __name__ == "__main__":
    unittest.main()

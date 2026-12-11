"""Exercise source preparation and the real Make/tar distribution workflow."""

import hashlib
import json
import os
from pathlib import Path
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import unittest


HERD_WWW = Path(__file__).resolve().parents[1]


def snapshot(root):
    return {p.relative_to(root): p.read_bytes() for p in root.rglob("*") if p.is_file()}


class PackageSimulatorTests(unittest.TestCase):
    def setUp(self):
        self.tempdir = tempfile.TemporaryDirectory()
        self.addCleanup(self.tempdir.cleanup)
        self.root = Path(self.tempdir.name)
        self.source = self.root / "source with spaces"
        self.www = self.root / "www"
        self.project = self.www / "frontend"
        self.output = self.root / "packages with spaces"
        self.license = self.root / "LICENSE.txt"
        self.license.write_bytes(b"Herdtools licence\n")
        self.source.mkdir()
        subprocess.run(["git", "init", "-q", str(self.source)], check=True)
        self.source_files = {
            ".gitignore": b"node_modules/\ndist/\npublic/\n.env*\n__pycache__/\n*.pyc\n",
            "package.json": b'{"name":"herd-simulator","version":"0.1.0"}',
            "package-lock.json": b'{"lockfileVersion":3}',
            "index.html": b'<div id="root"></div>',
            "src/main.tsx": b"export const simulator = true;\n",
            "NOTICE": b"Frontend notice\n",
        }
        for name, data in self.source_files.items():
            self.write(self.source / name, data)
        self.runtime_files = {
            "jerd.js": b"browser runtime\x00\xff",
            "weblib/model.cat": b"library\n",
            "catalogue/aarch64/model.cat": b"model\n",
            "catalogue/aarch64/run.cfg": b"",  # Empty configurations are valid.
            "catalogue/aarch64/test.litmus": b"litmus\n",
            "catalogue/aarch64/shelf.json": json.dumps({
                "record": "AArch64", "cats": ["model.cat"], "cfgs": ["run.cfg"],
                "illustrative_tests": ["test.litmus"],
            }).encode(),
            "notices/vendor/NOTICE": b"Runtime notice\n",
        }
        for name, data in self.runtime_files.items():
            self.write(self.www / name, data)
        self.write(self.www / "frontend/stale.txt", b"previous source")
        shutil.copy2(HERD_WWW / "Makefile", self.root / "Makefile")
        self.npm = self.root / "bin/npm"
        self.npm.parent.mkdir()
        self.npm.write_text(f"#!{sys.executable}\n" + (HERD_WWW / "tests/fixtures/fake_npm.py").read_text())
        self.npm.chmod(0o755)
        self.npm_log = self.root / "npm.jsonl"
        self.npm_env = {**os.environ, "PATH": str(self.npm.parent) + os.pathsep + os.environ["PATH"],
                        "SIMULATOR_NPM_LOG": str(self.npm_log), "SIMULATOR_FAIL_NPM": "",
                        "SIMULATOR_SKIP_INDEX": ""}

    def write(self, path, data):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)

    def prepare(self, www=None):
        return subprocess.run(
            [sys.executable, "-B", str(HERD_WWW / "package_simulator.py"),
             "--source", str(self.source), "--www", str(www or self.www),
             "--license", str(self.license), "--book", "aarch64"],
            capture_output=True, text=True, check=False, timeout=120,
        )

    def prepare_output(self, output, runtime=None):
        return subprocess.run(
            [sys.executable, "-B", str(HERD_WWW / "package_simulator.py"),
             "--source", str(self.source), "--runtime", str(runtime or self.www),
             "--output", str(output), "--license", str(self.license), "--book", "aarch64"],
            capture_output=True, text=True, check=False, timeout=120,
        )

    def archive(self):
        self.output.mkdir(exist_ok=True)
        output = Path(tempfile.mkdtemp(dir=self.output))
        (output / "frontend").symlink_to(self.project, target_is_directory=True)
        result = subprocess.run(
            ["make", "simulator-bundle", "-o", "simulator-project", f"SIMULATOR_PACKAGE_OUT={output}",
             f"PYTHON={sys.executable}"], cwd=self.root,
            capture_output=True, text=True, check=False, timeout=120,
            umask=0o077,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        archive, = output.glob("*.tar.gz")
        return archive

    def check_archive(self, archive, fail_npm=""):
        return subprocess.run(
            ["bash", str(HERD_WWW / "tests/check_simulator_bundle.sh"),
             str(archive), str(self.root / "check with spaces")],
            capture_output=True, text=True, check=False, timeout=120,
            env={**self.npm_env, "SIMULATOR_FAIL_NPM": fail_npm},
        )

    def test_prepares_project_layout_metadata_and_notices(self):
        result = self.prepare()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse((self.www / "frontend/stale.txt").exists())
        self.assertEqual((self.project / "src/main.tsx").read_bytes(), self.source_files["src/main.tsx"])
        self.assertEqual((self.project / "public/jerd.js").read_bytes(), self.runtime_files["jerd.js"])
        for name in ("package-lock.json", "index.html", "public/weblib/model.cat",
                     "public/catalogue/index.json", "public/catalogue/aarch64/shelf.json", "public/notices/vendor/NOTICE"):
            self.assertTrue((self.project / name).is_file(), name)
        self.assertFalse((self.project / ".git").exists())
        self.assertEqual({name: (self.www / name).read_bytes() for name in self.runtime_files}, self.runtime_files)
        self.assertEqual((self.project / "public/notices/herdtools7/LICENSE.txt").read_bytes(), self.license.read_bytes())
        self.assertEqual((self.project / "public/notices/frontend/NOTICE").read_bytes(), self.source_files["NOTICE"])
        info = json.loads((self.project / "bundle-info.json").read_text())
        self.assertEqual(info, {
            "frontend": {"name": "herd-simulator", "version": "0.1.0", "revision": None},
            "runtime": {"revision": None},
        })

    def test_working_tree_edits_new_files_and_deletions_define_the_source(self):
        self.assertEqual(self.prepare().returncode, 0)
        subprocess.run(["git", "-C", str(self.source), "add", "."], check=True)
        (self.source / "NOTICE").unlink()
        self.write(self.source / "src/main.tsx", b"edited tracked source")
        self.write(self.source / "src/new.ts", b"untracked source")
        self.write(self.source / ".env.local", b"ignored configuration")
        self.write(self.source / "public/old.js", b"generated asset")
        result = self.prepare()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse((self.www / "frontend/NOTICE").exists())
        self.assertFalse((self.project / "public/notices/frontend/NOTICE").exists())
        self.assertEqual((self.www / "frontend/src/main.tsx").read_bytes(), b"edited tracked source")
        self.assertEqual((self.www / "frontend/src/new.ts").read_bytes(), b"untracked source")
        self.assertFalse((self.project / ".env.local").exists())
        self.assertFalse((self.project / "public/old.js").exists())

    def test_archive_uses_project_root_and_names_finished_bytes(self):
        result = self.prepare()
        self.assertEqual(result.returncode, 0, result.stderr)
        # The archive must stand alone after the original inputs have gone away.
        shutil.rmtree(self.source)
        self.license.unlink()
        os.link(self.project / "public/weblib/model.cat", self.project / "public/weblib/hard-link.cat")
        (self.project / "public/weblib/symbolic-link.cat").symlink_to("model.cat")
        archive_path = self.archive()
        checksum_path = archive_path.with_name(archive_path.name + ".sha256")
        self.assertEqual(stat.S_IMODE(archive_path.stat().st_mode), 0o644)
        self.assertEqual(stat.S_IMODE(checksum_path.stat().st_mode), 0o644)
        digest = hashlib.sha256(archive_path.read_bytes()).hexdigest()
        self.assertEqual(archive_path.name, f"www-frontend-0.1.0.{digest[:12]}.tar.gz")
        self.assertEqual(checksum_path.read_text(),
                         f"{digest}  {archive_path.name}\n")
        with tarfile.open(archive_path) as archive:
            self.assertEqual(archive.extractfile("./package.json").read(), self.source_files["package.json"])
            self.assertEqual(archive.extractfile("./public/jerd.js").read(), self.runtime_files["jerd.js"])
            self.assertNotIn("./frontend", archive.getnames())
            for name in ("hard-link.cat", "symbolic-link.cat"):
                member = archive.getmember("./public/weblib/" + name)
                self.assertTrue(member.isfile())
                self.assertEqual(archive.extractfile(member).read(), self.runtime_files["weblib/model.cat"])

    def test_clean_exported_source_needs_no_git_metadata(self):
        shutil.rmtree(self.source / ".git")
        result = self.prepare()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.www / "frontend/src/main.tsx").read_bytes(), self.source_files["src/main.tsx"])

    def test_prepares_standalone_project_without_modifying_runtime(self):
        project = self.root / "standalone project"
        self.write(project / "stale.txt", b"previous project")
        runtime_before = snapshot(self.www)
        result = self.prepare_output(project)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((project / "src/main.tsx").read_bytes(), self.source_files["src/main.tsx"])
        self.assertEqual((project / "public/jerd.js").read_bytes(), self.runtime_files["jerd.js"])
        self.assertTrue((project / "public/catalogue/index.json").is_file())
        self.assertTrue((project / "public/notices/herdtools7/LICENSE.txt").is_file())
        self.assertTrue((project / "bundle-info.json").is_file())
        self.assertFalse((project / "stale.txt").exists())
        self.assertFalse((project / "frontend").exists())
        self.assertEqual(snapshot(self.www), runtime_before)
        self.project = project
        archive_path = self.archive()
        shutil.rmtree(self.source)
        shutil.rmtree(self.www)
        self.license.unlink()
        result = self.check_archive(archive_path)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual((self.root / "check with spaces/extracted/dist/jerd.js").read_bytes(),
                         self.runtime_files["jerd.js"])

    def test_standalone_project_refreshes_public_from_clean_export(self):
        shutil.rmtree(self.source / ".git")
        for name, data in self.runtime_files.items():
            self.write(self.source / "public" / name, data)
        self.write(self.source / "public/stale.txt", b"old generated asset")
        source_before = snapshot(self.source)
        project = self.root / "standalone project"
        result = self.prepare_output(project, runtime=self.source / "public")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((project / "public/jerd.js").read_bytes(), self.runtime_files["jerd.js"])
        self.assertFalse((project / "public/stale.txt").exists())
        self.assertTrue((project / "public/notices/frontend/NOTICE").is_file())
        self.assertEqual(snapshot(self.source), source_before)

    def test_failed_standalone_preparation_preserves_existing_project(self):
        project = self.root / "standalone project"
        self.assertEqual(self.prepare_output(project).returncode, 0)
        before = snapshot(project)
        self.write(self.source / "package.json", b'{"name":"herd-simulator"}')
        result = self.prepare_output(project)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("version", result.stderr)
        self.assertEqual(snapshot(project), before)

    def test_standalone_project_cannot_replace_runtime_or_source(self):
        for output in (self.source, self.source / "project", self.www, self.www / "project", self.root):
            with self.subTest(output=output):
                result = self.prepare_output(output)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("overlap", result.stderr)

    def test_empty_selection_and_git_errors_do_not_copy_ignored_files(self):
        before = snapshot(self.www)
        self.write(self.source / ".env.local", b"local-only marker")
        for path, contents in ((self.source / ".gitignore", b"*\n"),
                               (self.source / ".git/config", b"[invalid config\n")):
            with self.subTest(path=path):
                original = path.read_bytes()
                path.write_bytes(contents)
                result = self.prepare()
                path.write_bytes(original)
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("Git" if path.name == ".gitignore" else "config", result.stderr)
                self.assertEqual(snapshot(self.www), before)

    def test_failed_metadata_preparation_preserves_the_complete_bundle(self):
        self.assertEqual(self.prepare().returncode, 0)
        before = snapshot(self.www)
        self.write(self.source / "package.json", b'{"name":"herd-simulator"}')
        self.write(self.source / "src/main.tsx", b"changed source")
        self.license.write_bytes(b"changed notice")
        result = self.prepare()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("version", result.stderr)
        self.assertEqual(snapshot(self.www), before)

    def test_missing_runtime_and_overlapping_inputs_fail(self):
        result = self.prepare(www=self.source)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("overlap", result.stderr)
        (self.www / "jerd.js").unlink()
        result = self.prepare()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("Build the web runtime", result.stderr)
        (self.www / "jerd.js").touch()
        self.assertNotEqual(self.prepare().returncode, 0)
        self.write(self.www / "jerd.js", self.runtime_files["jerd.js"])
        (self.www / "weblib/model.cat").unlink()
        result = self.prepare()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("weblib", result.stderr)

    def test_ci_builds_supplied_files_and_retains_the_finished_archive(self):
        self.assertEqual(self.prepare().returncode, 0)
        # A supplied index must survive staging byte-for-byte, including its labels.
        index = (self.project / "public/catalogue/index.json").read_bytes().replace(b"AArch64", b"Custom label")
        (self.project / "public/catalogue/index.json").write_bytes(index)
        archive = self.archive()
        before = archive.read_bytes()
        shutil.rmtree(self.source)
        shutil.rmtree(self.www)
        self.license.unlink()
        result = self.check_archive(archive)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        check = self.root / "check with spaces"
        self.assertEqual(archive.read_bytes(), before)
        self.assertEqual((check / archive.name).read_bytes(), before)
        dist = check / "extracted/dist"
        self.assertEqual((dist / "catalogue/index.json").read_bytes(), index)
        self.assertEqual((dist / "jerd.js").read_bytes(), self.runtime_files["jerd.js"])
        calls = [json.loads(line) for line in self.npm_log.read_text().splitlines()]
        self.assertEqual([call["args"] for call in calls],
                         [["ci", "--no-audit", "--no-fund"], ["run", "build"]])
        self.assertTrue(all(
            Path(call["cwd"]).resolve() == (check / "extracted").resolve()
            for call in calls
        ))

    def test_ci_rejects_checksum_mismatch_before_extraction(self):
        self.assertEqual(self.prepare().returncode, 0)
        archive = self.archive()
        archive.write_bytes(archive.read_bytes() + b"changed archive")
        result = self.check_archive(archive)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("FAILED", result.stdout)
        self.assertFalse((self.root / "check with spaces/extracted").exists())
        self.assertFalse(self.npm_log.exists())

    def test_ci_rejects_missing_or_invalid_metadata_and_notices(self):
        for name, data in (("bundle-info.json", b"[]"),
                           ("public/notices/herdtools7/LICENSE.txt", b""), ("public/notices/frontend/NOTICE", None)):
            with self.subTest(name=name, data=data):
                self.assertEqual(self.prepare().returncode, 0)
                if data is None:
                    (self.project / name).unlink()
                else:
                    (self.project / name).write_bytes(data)
                result = self.check_archive(self.archive())
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(name, result.stderr)
                self.assertFalse(self.npm_log.exists())
                shutil.rmtree(self.root / "check with spaces")

    def test_ci_propagates_frontend_build_failure(self):
        self.assertEqual(self.prepare().returncode, 0)
        result = self.check_archive(self.archive(), fail_npm="build")
        self.assertEqual(result.returncode, 9)
        self.assertFalse((self.root / "check with spaces/extracted/dist").exists())

    def make_checkout(self):
        # The Makefile normally finds the licence in its parent directory.
        checkout = self.root / "checkout"
        checkout.mkdir()
        for name in ("Makefile", "package_simulator.py", "assemble_simulator.py",
                     "simulator_files.py", "catalogue_metadata.py"):
            shutil.copy2(HERD_WWW / name, checkout / name)
        self.write(checkout / "jerd.js", self.runtime_files["jerd.js"])
        for name, data in self.runtime_files.items():
            self.write(checkout / "frontend/public" / name, data)
        return checkout

    def run_make(self, checkout, *targets):
        result = subprocess.run(
            ["make", "-j2", *targets, "BOOKS=aarch64",
             "-o", "jerd.js", "-o", "weblib", "-o", "frontend/public/catalogue/aarch64/",
             "-o", "frontend/public/catalogue/aarch64/shelf.json", f"SIMULATOR_SRC={self.source}",
             f"SIMULATOR_OUT={self.root / 'site with spaces'}", f"SIMULATOR_PACKAGE_OUT={self.output}",
             f"PYTHON={sys.executable}", f"NPM={self.npm}"], cwd=checkout,
            capture_output=True, text=True, check=False, timeout=120, env=self.npm_env,
        )
        return result

    def test_make_site_does_not_prepare_a_source_project_or_www(self):
        checkout = self.make_checkout()
        result = self.run_make(checkout, "simulator")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.root / "site with spaces/index.html").read_text(), "<html>built</html>")
        self.assertFalse((checkout / "www").exists())
        self.assertFalse(self.output.exists())
        self.assertFalse((self.source / "bundle-info.json").exists())
        self.assertNotIn("Frontend project prepared in", result.stdout)

    def test_make_builds_site_and_bundle_with_one_runtime(self):
        checkout = self.make_checkout()
        result = self.run_make(checkout, "simulator", "simulator-bundle")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.count("Frontend project prepared in"), 1)
        site = self.root / "site with spaces"
        self.assertEqual((site / "index.html").read_text(), "<html>built</html>")
        self.assertEqual((site / "jerd.js").read_bytes(), self.runtime_files["jerd.js"])
        archive_path, = self.output.glob("*.tar.gz")
        with tarfile.open(archive_path) as archive:
            self.assertEqual(archive.extractfile("./src/main.tsx").read(), self.source_files["src/main.tsx"])
            self.assertEqual(archive.extractfile("./public/jerd.js").read(), (site / "jerd.js").read_bytes())
        self.assertFalse((checkout / "www").exists())
        self.assertTrue((self.output / "frontend/bundle-info.json").is_file())


if __name__ == "__main__":
    unittest.main()

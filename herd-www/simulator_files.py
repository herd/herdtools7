"""File operations shared by simulator preparation and site assembly."""

import filecmp
import os
import shutil
import subprocess

from catalogue_metadata import write_catalogue_index


def stage_runtime(runtime, public, license_file, books):
    validate_runtime(runtime)
    public.mkdir(parents=True)
    shutil.copy2(runtime / "jerd.js", public / "jerd.js")
    shutil.copytree(runtime / "weblib", public / "weblib")
    for book in books:
        shutil.copytree(runtime / "catalogue" / book, public / "catalogue" / book)
    if (runtime / "notices").is_dir():
        shutil.copytree(runtime / "notices", public / "notices")
    write_runtime_metadata(public, license_file, books)


def write_runtime_metadata(public, license_file, books):
    write_catalogue_index(public / "catalogue", books)
    notices = public / "notices" / "herdtools7"
    notices.mkdir(parents=True, exist_ok=True)
    copy_if_changed(license_file, notices / "LICENSE.txt")


def copy_if_changed(source, destination):
    if not destination.is_file() or not filecmp.cmp(source, destination, shallow=False):
        shutil.copy2(source, destination)


def git_paths(source):
    """Use Git's ignore rules, retaining working-tree edits and new source files."""
    result = subprocess.run(
        ["git", "-C", str(source), "ls-files", "-z", "--cached", "--others", "--exclude-standard"],
        capture_output=True, check=False, env={**os.environ, "LC_ALL": "C"},
    )
    if result.returncode:
        # Only Git's explicit "not a repository" result identifies a clean export.
        if result.stderr.startswith(b"fatal: not a git repository (or any"):
            return None
        raise ValueError(f"Cannot select frontend source: {os.fsdecode(result.stderr).strip()}")
    paths = [source / os.fsdecode(name) for name in sorted(set(result.stdout.split(b"\0"))) if name]
    return [path for path in paths if path.exists() or path.is_symlink()]


def copy_frontend(source, destination):
    paths = git_paths(source)
    if paths is None:
        # An extracted bundle is already a clean source tree, without Git metadata.
        shutil.copytree(source, destination)
        return
    if not paths:
        raise ValueError("Git selected no frontend source files")
    destination.mkdir()
    for path in paths:
        target = destination / path.relative_to(source)
        target.parent.mkdir(parents=True, exist_ok=True)
        if path.is_dir():
            shutil.copytree(path, target)
        else:
            shutil.copy2(path, target)


def copy_frontend_notices(source, notices):
    destination = notices / "frontend"
    selected = {path.name: path for path in source.iterdir()
                if path.is_file() and path.name.upper().startswith(("LICENSE", "LICENCE", "COPYING", "NOTICE"))}
    if destination.exists():
        for path in destination.iterdir():
            if path.name not in selected:
                if path.is_dir():
                    shutil.rmtree(path)
                else:
                    path.unlink()
    if selected:
        destination.mkdir(parents=True, exist_ok=True)
    for name, path in selected.items():
        copy_if_changed(path, destination / name)


def validate_runtime(runtime):
    program = runtime / "jerd.js"
    if not program.is_file() or program.stat().st_size == 0:
        raise ValueError("Build the web runtime first: missing or empty jerd.js")
    library = runtime / "weblib"
    if not library.is_dir() or not any(path.is_file() for path in library.rglob("*")):
        raise ValueError("Build the web runtime first: missing or empty weblib")


def check_separate(output, inputs):
    if output.exists() and not output.is_dir():
        raise ValueError("Output must be a directory")
    for path in inputs:
        if output.is_relative_to(path) or path.is_relative_to(output):
            raise ValueError("Output must not overlap its inputs")


def publish(staged, output, work):
    """Replace generated output after preparation succeeds, restoring it on failure."""
    previous = work / "previous"
    try:
        if output.exists():
            output.rename(previous)
        staged.rename(output)
    except BaseException:
        if previous.exists() and not output.exists():
            previous.rename(output)
        raise

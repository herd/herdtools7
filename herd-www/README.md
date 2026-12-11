herd-www provides the browser runtime and React interface for the herd memory model simulator.
It is part of the herdtools7 tool suite.

A live demo is available at http://diy.inria.fr/www/.
Contact: diy-devel@inria.fr.

## Local builds and downstream bundles

### Build dependencies

Runtime builds need Git, Python 3.9+, rsync, OCaml >= 5.1.0, opam and
dune >= 3.20.0 (required by js_of_ocaml >= 6.4.0), plus the remaining
dependencies in `herd-www.opam`.

Building the complete website also needs Node.js 22 (version 22.14 or later)
and npm 10 or newer, installed separately from opam. Node.js runs the tools that
build the browser interface; npm installs the JavaScript libraries they need.
These tools are only needed on the build machine. The finished website consists
of static files that can be copied to any web server.
If you use the nvm Node.js version manager, select Node 22 with `nvm install 22`
and `nvm use 22`.

Install the OCaml dependencies once:

```sh
(cd herd-www && opam install . --deps-only)
```

### Build and install the website

Run from the repository root:

```sh
opam exec -- make -C herd-www simulator
```

This builds the browser runtime and interface, installing the required npm
dependencies automatically, and writes the complete website to
`herd-www/simulator/`.

To install it, copy the whole `simulator/` directory to a location served by your
web server. For example, if `$HOME/public_html/diy/` is an existing directory
served by your server:

```sh
rsync -av herd-www/simulator "$HOME/public_html/diy/"
```

This installs the site in `$HOME/public_html/diy/simulator/`. Open its URL on your
web server, including the final `/`.

To keep the previous `www/` directory name, choose it as the build output and
copy it in the same way:

```sh
opam exec -- make -C herd-www simulator SIMULATOR_OUT=www
rsync -av herd-www/www "$HOME/public_html/diy/"
```

The installed site is then in `$HOME/public_html/diy/www/`.

For an optional local preview of the default build, run:

```sh
python3 -m http.server --directory herd-www/simulator 8000
```

Open `http://localhost:8000/`.

### Other build targets and options

The Make workflows are:

| Target | Output |
| --- | --- |
| `web` (default) | Browser runtime and catalogue metadata in `herd-www/frontend/public/` |
| `simulator` | Built React website in `herd-www/simulator/` |
| `simulator-project` | Portable source/runtime project in `herd-www/packages/frontend/` |
| `simulator-bundle` | Runtime and source archive in `herd-www/packages/` |
| `simulator-dev` | Refreshed runtime in `frontend/public/`, followed by the Vite development server |

`simulator-bundle` uses GNU `tar` and `sha256sum`.
It includes the runtime and frontend source for downstream consumers to compile; see
[frontend/DOWNSTREAM.md](frontend/DOWNSTREAM.md).
`opam exec -- make -C herd-www simulator simulator-bundle` produces both outputs
with one runtime build. Source preparation runs only for the project/archive
targets; website and development builds use `frontend/` directly. Packaging
needs no Node or npm.

Override `SIMULATOR_SRC`, `SIMULATOR_OUT`, or `SIMULATOR_PACKAGE_OUT` to select
another frontend source, website destination, or archive destination. The
prepared project is written to `SIMULATOR_PACKAGE_OUT/frontend/`. The runtime is
generated in `frontend/public/`; website and development builds stage it into a
custom source's `public/` directory when needed. Relative paths are resolved from `herd-www/`;
quote paths containing spaces. `BOOKS`
selects catalogues in display order. `PYTHON` and `NPM` select tool
executables. Run builds targeting the same generated directories serially.

For live frontend editing, use `opam exec -- make -C herd-www simulator-dev`.
See [the frontend setup](frontend/README.md#local-development-runtime).

## What the Python scripts do

- `catalogue_to_json.py` converts a repository `shelf.py` to browser JSON,
  adding available model releases and the first-entry defaults.
- `catalogue_metadata.py` writes the catalogue index for the selected books.
- `package_simulator.py` prepares a portable project with source, runtime assets
  in `public/`, notices and metadata. Make uses `packages/frontend/` and archives
  the contents of this project.
- `assemble_simulator.py` runs `npm ci` and `npm run build` in the frontend source
  directory, building into a temporary output before installing the finished
  website.
  `--stage-runtime` only stages development assets.
- `simulator_files.py` provides the shared Git selection, standard copying,
  notice staging and generated-output replacement operations.
- `lint_simulator.py` checks repository shelf structure and references separately
  from generation and packaging.

Source selection uses `git ls-files --cached --others --exclude-standard`.
Tracked working-tree edits and new unignored files are included; deleted files
are omitted. `.gitignore` owns the rules for dependencies, caches and build
output. Packaging has no separate exclusion list or filename policy. Catalogue
copies use the same Git rules, and shelf generation runs with Python bytecode
writing disabled.

A frontend source export supplied outside Git should be a clean export outside
any Git checkout. Generated runtime assets are supplied separately. Such exports
are copied in full: use a fresh clean export for packaging after direct builds
have generated npm dependencies or build output. An empty Git selection or a Git
error fails the operation. Standard
copy operations include symlink targets; optional pre-commit hooks check broken
links.
File reads, copies and build commands report ordinary failures. Output/input
overlap checks remain because these commands replace generated directories.
Project preparation stages source and metadata together before replacing its
output; a failed preparation leaves the previous project in place. Site assembly
also preserves its previous output on failure and requires the build to produce
`index.html` in its temporary output directory. It may refresh generated
`public/` assets and npm dependencies in the frontend source directory.
Both paths reject empty runtimes and existing output files.

Make invokes Dune to check runtime compilation dependencies on each build.
Runtime synchronisation compares file contents, removes stale generated files
and refreshes metadata for the selected `BOOKS` and their order. Unchanged
runtime files are retained. Cleanup is automatic; no manual deletion of site
assets is needed. By default, builds do not create or use `www/`.

## Existing runtime and archive commands

To prepare a portable project from an already-built runtime:

```sh
python3 -B herd-www/package_simulator.py \
  --runtime /absolute/path/to/runtime --output /absolute/path/to/project \
  --book aarch64 --book x86
```

The legacy `--www /absolute/path/to/www` mode remains available to prepare
`www/frontend/` inside an existing runtime export.

To prepare and archive in separate steps, run from `herd-www/`:

```sh
package_output=$(mktemp -d)
make simulator-project SIMULATOR_PACKAGE_OUT="$package_output"
make simulator-bundle -o simulator-project \
  SIMULATOR_PACKAGE_OUT="$package_output"
ls "$package_output"/www-frontend-*.tar.gz
```

`bundle-info.json` records the frontend name/version and optional source/runtime
revision labels. Make creates the complete archive under a temporary name,
computes its SHA-256, then renames it to
`www-frontend-<version>.<first-12-sha-characters>.tar.gz` and writes the full
checksum and filename to `<archive>.sha256`. The metadata contains neither an
archive name nor per-file hashes. Use a fresh output directory to identify the
new archive. Archives contain regular files and directories, including copied
link targets. File metadata and compression can change archive bytes and names;
reproducible compression is not promised.

To build a website from an existing runtime and a frontend source directory:

```sh
python3 -B herd-www/assemble_simulator.py \
  --runtime /absolute/path/to/runtime --source /absolute/path/to/frontend-source \
  --book aarch64 --book x86
```

Assembly stages an external runtime's `jerd.js`, `weblib/`, selected catalogues
and licence notices into the source directory's `public/`. With the default
frontend, Make uses the runtime already generated there. The first selected book
is the default; each shelf's first model, configuration and test are its defaults.
Both the source archive and website
contain the selected catalogues. An extracted archive is already prepared:
run `npm ci` and `npm run build` directly in its root directory.

`build-info.json` records source/runtime revision labels and selected catalogues
for the site build.
`SIMULATOR_UI_REVISION` and `SIMULATOR_RUNTIME_REVISION` supply optional labels
for both outputs; they default to null. The scripts also accept `--ui-revision`,
`--runtime-revision` and `--license`. They do not infer an artifact's provenance
from the checkout's current Git HEAD. Standard npm configuration and environment
overrides apply, including `npm_config_offline=true` when dependencies are cached.

## Lint and tests

The [GitHub Actions workflow](../.github/workflows/check-build-www.yml) tests the
simulator and builds and verifies the combined source/runtime archive. Manual
runs can also upload the website and archive as workflow artifacts.

Run lint and tests directly; the Python tooling uses only the standard library:

```sh
make -C herd-www lint-simulator
make -C herd-www test-simulator test-simulator-frontend
```

Shelf validation checks required fields, types, nonempty/unique file lists,
optional defaults and compatibility records, and referenced files. `make -C herd-www
lint-simulator-shelves` runs these checks alone for `BOOKS`; the same command
can lint generated JSON by passing it directly to `lint_simulator.py`.

`lint-simulator` also checks that tracked web/catalogue files do not match
`.gitignore`. Optional pre-commit hooks check JSON syntax,
case-conflicting/illegal Windows filenames and broken/destroyed symlinks.
These hooks are configured in `../.pre-commit-config.yaml`; simulator CI runs
the Make checks directly without pre-commit. Install the repository's commit
hook with `pre-commit install` if desired. The existing
OCaml shelf-reference hook remains available for other catalogue consumers.

Python tests exercise preparation, copying, invalid shelves and the real
Make/archive workflow using small runtime fixtures. Their `fixtures/fake_npm.py`
helper records npm commands and creates minimal build output, with controllable
installation/build failures and missing output. This tests command invocation
and preservation of existing output without installing dependencies. Frontend
tests run typechecking, unit tests and lint, including CSS lint.

After packaging, CI copies the finished archive and sidecar to a new directory,
verifies the checksum, extracts it, and checks packaged metadata and notices.
It runs `npm ci` and `npm run build` directly in the extracted project. The build validates catalogue structure,
defaults and advertised file references and checks frontend imports and types.
CI uploads the original archive only after this succeeds; it does not repair
metadata or notices, recreate the archive, or execute `jerd.js`.

To run the same check on an existing archive from the repository root:

```sh
check_root=$(mktemp -d)
bash herd-www/tests/check_simulator_bundle.sh \
  "/absolute/path/to/www-frontend-0.1.0.<hash>.tar.gz" "$check_root/check"
```

Replace the example archive path with the actual filename. Its sidecar must be
adjacent. The check directory must not already exist; the built site is retained
at `$check_root/check/extracted/dist/`. Remove `$check_root` when done.
This is a post-packaging check, not part of normal consumer builds. Browser
simulation remains a separate compatibility check.

## Credits and licence

The initial authors of herd-www are Jules Villard and Jade Alglave.
The authors of herdtools7 are Jade Alglave and Luc Maranget.

Copyright 2010 -- present: Institut National de Recherche en Informatique et
en Automatique, and the authors.

herdtools7 is released under the CeCILL-B licence; see [LICENSE.txt](../LICENSE.txt).
`public/notices/herdtools7/LICENSE.txt` preserves that notice in the project. Frontend `LICENSE*`,
`LICENCE*`, `COPYING*` and `NOTICE*` files are retained with the source and copied
to `public/notices/frontend/` during project preparation. The frontend licence
remains undecided and its package remains private; this build does not assign it
a licence.

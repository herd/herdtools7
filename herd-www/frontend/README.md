# Herd Simulator

A browser application for editing litmus tests and memory models, running
[Herdtools7](https://github.com/herd/herdtools7), and viewing the results and
execution graphs.

This directory is the public frontend source maintained in Herdtools7. It owns
the simulator behaviour, native React controls and public site presentation.
Downstream sites consume this source with their own adapters, content and assets
in separate repositories. Shared simulator changes belong here.

The Make targets generate the runtime in this directory's `public/`.
Website and development builds stage runtime assets into a custom source's
`public/` when needed and use that source directly. For an archive containing
the source and all web assets, run
`opam exec -- make -C herd-www simulator-bundle`; it builds the runtime first.
Source preparation is separate from website builds and writes a portable project
to `herd-www/packages/frontend/` for archiving. The Python preparation script can
also combine source with an existing runtime. See
[DOWNSTREAM.md](DOWNSTREAM.md) for extraction and adapter integration.

The package installs exclusively from public npm. Its source, configuration,
tests and lockfile are committed; `public/`, `dist/`, `node_modules/`, coverage
and local environment files are generated or machine-local and ignored by Git.
For packaging source outside Git, use a clean export; direct builds generate npm
dependencies and outputs, which a later full-directory export would include.

## Requirements and installation

Use Node.js 22 (22.14 or later) and npm 10 or newer. With nvm, `nvm use` selects
Node.js 22 from `.nvmrc`.

From this directory:

```bash
npm ci
npm run typecheck
npm test
npm run lint
```

Installation does not download Herdtools or install Git hooks. Type-checking,
unit tests and lint checks work without generated runtime assets.

## Tests and static checks

`npm test` runs the shared simulator and public UI tests from this directory's
`src/`, including both `.spec.ts` and `.spec.tsx` files. It also checks site HTML
generation under Node. Component tests use jsdom, with Monaco and Herdtools
mocked where needed; they do not prove real browser rendering or execution of
the generated Herdtools runtime.

```bash
npm test -- src/views/default/__tests__  # Focused tests
npm run test:watch
npm run test:coverage                   # Reports in coverage/
npm run lint                           # ESLint and Stylelint
npm run typecheck                      # Application, configs and tests
```

Tests and lint use package-local configuration and public dependencies. Lint
retains the existing warning levels for inherited simulator code; errors fail
the command. Private host component tests and deployment tooling are outside
this package's test scope.

Lint enforces the [downstream styling contract](DOWNSTREAM.md#styling-contract-checks):
neutral CSS tokens, adapter host hooks, and imports through the replaceable UI/site
boundaries. Three focused lint checks cover token names, class names and adapter
scope; component tests preserve host hooks and caller classes. These run in the
CI `test-simulator` job.

Stylelint also enforces lowercase kebab-case and BEM (`block__element--modifier`)
class names, including resolved nested selectors. Utility names support `lg:` and
`dark:` prefixes and fraction/percentage values, such as `u-gap-1/2` and
`u-height-100%`. All these violations are errors.

## Build the complete site

From the Herdtools7 repository root, after installing the web dependencies in
[the parent README](../README.md):

```bash
opam exec -- make Version.ml
opam exec -- make -C herd-www simulator
```

This checks and compiles the browser runtime as needed, refreshes generated assets
in `public/` and installs locked npm dependencies in this directory. It builds
directly from this source into a fresh temporary output, then replaces
`herd-www/simulator/` after success. A failed build preserves the previous site;
cleanup is automatic. To assemble a previously built runtime, call the Python
script from the repository root, selecting catalogues
with repeated `--book` arguments:

```bash
python3 -B herd-www/assemble_simulator.py \
  --runtime /absolute/path/to/runtime --book aarch64 --book x86
```

## Local development runtime

The application needs these generated Herdtools files:

```text
public/
├── jerd.js
├── catalogue/               # Includes generated index.json and per-book shelves
└── weblib/
```

For local development, select Node 22 and run this from the repository root:

```bash
opam exec -- make -C herd-www simulator-dev
```

This refreshes the runtime in this directory's `public/`, installs locked
npm dependencies and starts Vite. Website and development builds share these
runtime assets. On subsequent starts, from this directory, run:

```bash
npm run dev
```

Refresh the runtime without installing dependencies or starting Vite by running
`opam exec -- make -C herd-www web` from the repository root. Make checks runtime
dependencies, synchronises changed files, removes stale assets and updates
catalogue selection and order automatically. To stage a previously built runtime,
run from the repository root:

```bash
python3 -B herd-www/assemble_simulator.py --stage-runtime \
  --runtime /absolute/path/to/runtime --output herd-www/frontend/public \
  --book aarch64 --book x86
```

Set `--runtime` to use another runtime directory and repeat `--book` for each
catalogue to include. Staging replaces the
generated `public/` directory after validation succeeds, removing stale assets.
Keep authored assets under `src/`. After staging, `npm run build` and
`npm run preview` build and serve `dist/` locally. The distributable site target
continues to write to `herd-www/simulator/`.

The application does not search outside `public/` or fetch missing files.
For distributable output, use the parent
assembly target, which generates the catalogue index, stages notices and excludes other web
shells and unselected catalogues.

Development and production builds validate the catalogue index, each
advertised shelf, default selections and referenced files. The parent assembly
also checks safe paths and runtime integrity. To upgrade a previously generated
runtime for local development, run `opam exec -- make -C herd-www web`
from the repository root; the web build refreshes the generated index and assets.

## Development and build

Once the runtime assets are present:

```bash
npm run dev
npm run build
npm run preview
```

The development server binds to localhost by default. The production bundle is
written to `dist/`. It uses relative asset URLs; serve the directory over HTTP
at `/` or a path ending in `/`, for example `/simulator/`. A fixed hosting path
can be selected with `npm run build -- --base /simulator/`.

## Site content and components

`src/editions/open/content.ts` holds the public name, introduction, disclaimer,
footer, links and favicon reference. It uses the plain `SiteContent` type in
`src/editions/types.ts`, so HTML generation and React components share the same
content without loading browser components in the build configuration.

The public logo and favicon are bundled from `src/editions/open/tournesol.jpeg`. Fonts and
controls use local styles and system fonts.

The application uses these build-time boundaries:

- `@herd/ui`: native React controls in `src/ui/open/`.
- `@herd/ui/styles`: their local stylesheet.
- `@herd/site`: the public site components, theme initialisation and content.

These aliases select the public implementation here. A downstream site's build
consumes this repository's `herd-www/frontend/src/` and supplies its own aliases
for those boundaries, matching the shared component exports and types.
It also supplies its own styles, content, assets and build configuration. Keep
host-specific additions in that consumer repository and shared fixes here.
Simulator content such as the Graphviz documentation link belongs to the shared
application; it is not repeated in each site's content configuration.

## Source and licensing

The initial import came from the standalone public shell of `herd7-simulator`.
Public UI and simulator development now takes place in this directory. Its
catalogue list and defaults come from the generated runtime metadata,
independent of the hosting URL.

The source audit left the frontend licence undecided; confirm it before public
release. Herdtools and model files retain their own licences.

## Catalogue metadata

`catalogue/index.json` is the contract between runtime packaging and the
frontend. It contains a `defaultCatalogue` ID and an ordered
`catalogues` array. Each entry has `id`, `label`, `shelf` (a site-relative URL such
as `catalogue/x86/shelf.json`) and `defaults` with `cat`, `cfg` and `test` paths
relative to that catalogue. Defaults are the first entries in the shelf's `cats`,
`cfgs` and `illustrative_tests` lists respectively. Generated shelves include the
same defaults.

Declare labels and order the lists in `catalogue/<book>/shelf.py`. The selected `BOOKS`
list supplies the catalogue order, with its first entry as the default. Assembly
and bundle preparation generate the index from that explicit list; catalogue
directories are never discovered automatically. Existing label-based and ID-based share links remain
supported. `bells` and `compatibilities` remain optional shelf fields. The frontend
build checks that referenced files exist and that compatibility references are valid.
Bell configuration continues to come from the selected configuration file.

The frontend's metadata types are inferred from its validating parsers, shared
by the browser and Vite. Unit tests use metadata fixtures and do not require
generated runtime assets.

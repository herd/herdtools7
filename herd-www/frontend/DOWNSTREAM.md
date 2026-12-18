# Downstream frontend bundles

This archive contains the shared simulator source, public UI defaults, build
configuration, tests and lockfile. The consumer compiles this source with its own
UI/site adapters, styles, content and assets. The combined `www-frontend` archive
also supplies the Herd browser runtime, including `jerd.js`, `catalogue/` and
`weblib/`, so one download supplies both inputs. No runtime download runs during
installation. Node 22.14+ within Node 22 and npm 10+ are required to build the UI.

The archive is a development handoff. The frontend licence remains undecided and
`package.json` remains private; this is not a public npm release. Its version and
archive checksum identify the snapshot, including uncommitted source changes.
The archive does not claim that those bytes correspond to the current Git HEAD.

## Combined source and runtime archive

`opam exec -- make -C herd-www simulator-bundle` builds the runtime, prepares a
portable project at `herd-www/packages/frontend/` and creates a checksummed
archive of its contents, without a `frontend/` wrapper. The prepared project
already contains the runtime under `public/`. Website and development builds
use `herd-www/frontend/` directly and do not prepare this source copy.
`simulator-project` prepares the portable project without creating an archive.
`SIMULATOR_PACKAGE_OUT` selects the output directory, with the prepared project
under `frontend/`. The runtime is generated in `herd-www/frontend/public/`.
Packaging uses GNU `tar` and `sha256sum`, without Node or npm.
Source exports outside Git must be clean;
use a fresh export when repackaging after direct builds have generated dependencies
or output.
To prepare and archive in separate steps, run from `herd-www/`:

```sh
package_output=$(mktemp -d)
make simulator-project SIMULATOR_PACKAGE_OUT="$package_output"
make simulator-bundle -o simulator-project \
  SIMULATOR_PACKAGE_OUT="$package_output"
ls "$package_output"/www-frontend-*.tar.gz
```

The archive has this layout at the root:

```text
package.json
package-lock.json
index.html
src/
config/
public/
  jerd.js
  catalogue/                  # Includes index.json
  weblib/
  notices/
...                           # Remaining discovered project files
bundle-info.json
```

Extract into a new directory, keeping the runtime and source together. Replace
`<hash>` with the supplied archive's actual name:

```sh
sha256sum -c "www-frontend-0.1.0.<hash>.tar.gz.sha256"
mkdir /tmp/herd-www-bundle
tar -xzf "www-frontend-0.1.0.<hash>.tar.gz" -C /tmp/herd-www-bundle
cd /tmp/herd-www-bundle
npm ci
npm run build
```

No file rearrangement is needed. The compiled public simulator is in `dist/`. Preserve
`public/catalogue/index.json`: it supplies the catalogue selector and default selections
for this runtime. Builds validate its advertised shelves and files.
The bundle contains the source HTML entry; the deployable HTML is produced by the build.
`bundle-info.json` records the frontend name/version and any explicitly supplied
source/runtime revision labels. It contains no archive name or per-file hash
inventory. The archive filename contains the first 12 characters of the finished
archive's SHA-256; the sibling checksum contains the full digest. This identifies
archive bytes, including file metadata, without promising reproducible compression.
Upstream CI verifies and builds a copy of this finished archive before publishing
it. Consumers verify the whole-archive checksum and build their own integration;
the upstream CI check does not need to run in consumer builds.

For a downstream site, extract the complete project outside the site's served
directory and point the adapter build at its source and `public/` assets.
Importers for the old archive layout must remove their frontend-flattening and
runtime-moving steps before selecting this archive.

## Consumer adapter contract

Keep the extracted source unchanged and implement these boundaries in the
consumer repository. Use that repository's adapter build to verify integration;
an unrelated host build does not establish compatibility with the bundle.

For a separately named source directory, update the dedicated build's HTML entry,
TypeScript include/extends paths and theme alias together. The boundaries are:

| Input | Consumer supplies |
| --- | --- |
| `src/main.tsx` | HTML entry and `#root`; it mounts the application. |
| `@herd/ui` | UI adapter matching the shared component exports, props and events. |
| `@herd/ui/styles` | Host control styles, utilities and the token/host-class bridge. |
| `@herd/site` | `Navigation`, `Header`, `Footer`, `Disclaimer`, `initializeTheme` and `edition`. |
| Theme | Host components must use the same `src/providers/theme.tsx` module as the shared application. |
| Runtime | `jerd.js`, `catalogue/`, `weblib/` and their notices at the served site path. |

The UI adapter exports neutral component names such as `Button`, `Select`,
`HorizontalTabs` and `Modal`; the complete export list is in `src/ui/open/index.tsx`.
File inputs use `FileSelectCustomEvent<FileSelectEvent>`. The shared theme provider
exposes `uiTheme` (`dark` or `default`), `appTheme` and `monacoTheme`, with `UiTheme`
and `toUiTheme` available for control adapters.

Shared styles use `--ui-*` for palette, typography and control settings, and
`--herd-*` for application theme values. Shared selectors use `.open-*` host
hooks; their spelling is retained for compatibility. The consumer maps
palette values into the shared variables, and shared control settings into its
own controls at their hosts. It imports the original application styles instead
of copying layouts, media queries or modal dimensions. Hydration must not rewrite
identifiers or styles in the verified source.

### Styling contract checks

Upstream `npm run lint` and `npm test` enforce these source boundaries in CI:

- SCSS custom-property declarations and `var()` references use `--ui-*` or
  `--herd-*`. Application tokens such as `--herd-black` are defined in the shared
  theme. Host-specific token translation stays downstream.
- CSS classes use kebab-case, BEM or supported utility names. Styles target
  native HTML/SVG elements or classes.
- Shared styles and JSX may use the five control host hooks below, plus the
  existing caller-applied `open-default-dropdown` helper. Other `open-*` classes
  belong to the public UI/site implementation. Shared styles must not target
  control internals through `::part` or `::slotted`.
- Shared UI/site imports use `@herd/ui`, `@herd/ui/styles` and `@herd/site` so
  consumers can supply their own implementations.

| Component | Required class on the control host |
| --- | --- |
| `Button` | `open-button` |
| `Select` | `open-select` |
| `Dropdown` | `open-dropdown` |
| `FileSelect` | `open-file-select` |
| `HorizontalTabs` | `open-tabs` |

Component tests pin these hook names and require the caller's classes on the
same host. Renaming a hook or adding a new shared hook is a contract change that
requires coordinated adapter updates, documentation and check changes.

These checks validate authored source and the public implementation. Runtime
class values and the downstream adapter's token support, DOM and rendering still
need consumer integration tests. Run those against the selected bundle; upstream
checks do not install or validate a host design system.

### Other adapter integration requirements

The Graphviz documentation link is owned by the shared configuration view.
Consumers no longer need `siteContent.links.graphviz`; an export used only for
that link can be removed. Public shell metadata remains in
`src/editions/open/content.ts`, using `src/editions/types.ts` locally.

Match Vite aliases with TypeScript paths and deduplicate `react` and `react-dom`.
The downstream `@herd/theme` alias can point at the extracted theme provider;
header/footer imports must actually use it. A host import of its own copied theme
provider creates a second context even if the build succeeds.

This is the source-directory contract from the extraction plan. Adapter selection
happens during the consumer build. A compiled library API and runtime replacement
of an already-built site's controls are not provided by this archive.

After compilation, check theme switching, catalogue selection, nested CAT includes,
real simulation output and graphs, repeated runs, and the intended hosting path
in a browser. Typechecking and bundle generation alone do not verify these flows.

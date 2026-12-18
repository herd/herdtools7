# herd7 JSON output

## Usage

With `herd7 -output-format json`, the JSON document contains:
- The litmus test itself (architecture, init, instructions, post conditions, etc.)
- The execution result (final states, verdict, etc.)
- Execution graphs as filtered by various `-show`, `-doshow`, and `-through` options.

With `-o <directory>`, each test produces a `.json` file and the usual text
report on stdout. With `-o -`, stdout contains one JSON document per reported
test and can be piped directly to `jq`.

Each document records its `schema_version` (currently `1`). Each checkout
supports a single [JSON schema](schema.json). To validate older output, use a
revision of the repository whose schema matches the document's `schema_version`.
Optional fields may be absent or `null`.

## Implementation

The test and result JSON is implemented in [cli.ml](../../cli.ml). The execution
graph JSON is implemented in [Pretty.ml](../../Pretty.ml).

## Schema validation

The Dune test suite runs every fixture through `herd7` and validates each
document with the OCaml `jsonschema` package. Install the test dependencies
with `opam install . --deps-only --with-test`. To run the JSON output tests:

```sh
dune runtest herd/tests/json-output
```

For individual runs, invoke the same OCaml executable from the repository root.

```sh
dune exec herd/tests/json-output/validate_schema.exe -- \
  herd/tests/json-output/fixtures/self-modifying.litmus -- -variant self -show all
```

With no litmus path, the validator recursively discovers `.litmus` files under
`fixtures/` and supplies their variant options. For a single file, pass any
required variant explicitly. Additional arguments after `--` go to `herd7`.
The validator always requests JSON on standard output.

Use `--herd7 EXE` to override the checkout's executable and `-v` or
`--verbose` to print each fixture name after it passes validation.

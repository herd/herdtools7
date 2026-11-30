# herd7 JSON output

## Usage

With `herd7 -output-format json`, in addition to the normal output, the
following content are output as JSON:
- The litmus test itself (architecture, init, instructions, post conditions, etc.)
- The execution result (final states, verdict, etc.)
- Execution graphs as filtered by various `-show`, `-doshow`, and `-through` options.

With `-o <directory>`, each test produces a `.json` file. With `-o -`, JSON is
printed between `JSONBEGIN <name>` and `JSONEND <name>` lines in stdout, along
with the usual output.

The intended design is that `-output-format json` uses the latest schema
version, while `-output-format json.1` uses `schema-v1.json` and so on. This is
not implemented yet.

## Schema versions

Across the schema, optional fields may be absent or `null`.

- [Version 1 Schema](schema-v1.json)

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
dune exec herd/tests/json-output/validate_schema.exe -- --schema-version 1 \
  herd/tests/json-output/fixtures/self-modifying.litmus -- -variant self -show all
```

With no litmus path, the validator recursively discovers `.litmus` files under
`fixtures/` and supplies their variant options. For a single file, pass any
required variant explicitly. Additional arguments after `--` go to `herd7`.
The validator always requests JSON on standard output.

The default schema is `schema-v1.json`. Use `--schema-version N` to select
`schema-vN.json`, or `--herd7 EXE` to override the checkout's executable.

Use `-v` or `--verbose` to print each fixture name after it passes validation.

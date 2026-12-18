Reject event structure dumps with JSON output in either option order.

  $ herd7 -dumpes true -output-format json -o - fixtures/C14.litmus
  Error: -dumpes true and -output-format json cannot be used together.
  [2]
  $ herd7 -output-format json -dumpes true fixtures/C14.litmus
  Error: -dumpes true and -output-format json cannot be used together.
  [2]

Explicitly disabling event structure dumps still allows JSON output.

  $ herd7 -set-libdir ../../libdir -dumpes false -output-format json -o - fixtures/C14.litmus | grep '"schema_version":'
    "schema_version": 1,

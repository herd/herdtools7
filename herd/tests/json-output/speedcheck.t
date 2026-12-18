With speed checking, the observation depends on which states were skipped.
The text and JSON reports must agree for both universal and existential tests.

  $ report () { herd7 -set-libdir ../../libdir -speedcheck "$@" fixtures/C14.litmus fixtures/static-poi-pagealign.litmus; }
  $ report true | grep '^Observation'
  Observation C14 Always 0 0
  Observation static-poi-pagealign Sometimes 1 0
  $ report true -output-format json -o - | grep '"observation":'
      "observation": "Always",
      "observation": "Sometimes",
  $ report fast -output-format json -o - | grep '"observation":'
      "observation": "Always",
      "observation": "Sometimes",

The loader inserts a branch for page alignment, so the next source instruction
has static_poi 2. Only labels after .pagealign belong to that instruction.
Trailing labels are emitted in source order without an instruction or static_poi.

  $ herd7 -set-libdir ./libdir -show none -o - -output-format json fixtures/static-poi-pagealign.litmus | sed -n '/"program": \[/,/"init":/p'
      "program": [
        {
          "proc": 0,
          "function": "main",
          "source_instructions": [
            { "static_poi": 0, "source_instruction": "MOV W0,#1" },
            { "labels": [ "before" ] },
            {
              "static_poi": 2,
              "source_instruction": "ADD W0,W0,#1",
              "labels": [ "first", "second" ]
            },
            { "labels": [ "end_first", "end_second" ] }
          ]
        }
      ],
      "init": "",

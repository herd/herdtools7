Without a post-condition, the requested locations still appear in the test.

  $ report () { herd7 -set-libdir ../../libdir -show none -o - -output-format json "$@" | grep -E '"(name|locations|post_condition)":'; }
  $ report fixtures/L003.litmus fixtures/L004.litmus fixtures/L091.litmus
      "name": "L003",
      "locations": [ "0:X1", "0:X3" ],
      "post_condition": "forall (true)"
      "name": "L004",
      "locations": [ "0:X1", "0:X3" ],
      "post_condition": "forall (true)"
      "name": "L091",
      "locations": [ "0:X2", "0:X3", "0:X4" ],
      "post_condition": "forall (true)"

The declaration retains its order and excludes locations observed only by
the post-condition.

  $ report fixtures/L014.litmus
      "name": "L014",
      "locations": [ "x", "0:X0", "0:X4", "u", "v[0]" ],
      "post_condition": "forall (0:X4=-1 /\\ [x]=-1 /\\ u[0]=4294967295 /\\ v[1]=-1)"

Explicit types, faults and duplicate entries are preserved.

  $ sed 's/^locations .*/locations [0:X0 uint32_t; fault(P0); 0:X0;]/' fixtures/L003.litmus > typed.litmus
  $ report typed.litmus
      "name": "L003",
      "locations": [ "0:X0 uint32_t", "fault(P0)", "0:X0" ],
      "post_condition": "forall (true)"

An empty declaration is omitted even when the post-condition observes locations.

  $ sed 's/^locations .*/locations []/' fixtures/L014.litmus > empty.litmus
  $ report empty.litmus
      "name": "L014",
      "post_condition": "forall (0:X4=-1 /\\ [x]=-1 /\\ u[0]=4294967295 /\\ v[1]=-1)"

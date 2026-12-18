Both 0 and 256 print as 0 for a uint8_t register. Each execution must
reference the state corresponding to the value it read.

  $ report () { herd7 -set-libdir ../../libdir -show all -output-format json -o - "$@" fixtures/collision.litmus | grep -E '"id": ".*", "value":|"final_state_id":|"action": "R'; }
  $ report > states.out
  $ cat states.out
        { "id": "0", "value": "1:X1=0;" }, { "id": "1", "value": "1:X1=0;" }
        "final_state_id": "0",
            "action": "R[x]=0",
        "final_state_id": "1",
            "action": "R[x]=256",

Projecting executions onto the registers that hold memory reads preserves
the same references.

  $ report -outcomereads true > reads.out
  $ diff -u states.out reads.out

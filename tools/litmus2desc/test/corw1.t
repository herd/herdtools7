The first configuration rejects the read from the later store because it
fails coRW1-Exp. The second uses through: invalid and describes the execution.

  $ litmus2desc --debug -set-libdir ./libdir --describe-dep-path ../../../readers-guide/litmus-tests/coRW1.litmus
  litmus2desc: [DEBUG] Running herd with config: { libdir: ./libdir; through: none; skipped_checks: external; candidate_pruning: iico; }
  
  litmus2desc: [DEBUG] Running herd with config: { libdir: ./libdir; through: invalid; skipped_checks: ; candidate_pruning: iico; }
  
  This test asks whether the following execution is architecturally Allowed:
  
  * The Load instruction on P0, i.e. LDR W1,[X0], generates an Explicit Memory Read Effect of Location x;
  * The Store instruction on P0, i.e. STR W2,[X0], generates an Explicit Memory Write Effect of Location x with value 1;
  * The Register X1 on P0 holds the value 1 in the end, because the Explicit Memory Read Effect Reads-from the Explicit Memory Write Effect.

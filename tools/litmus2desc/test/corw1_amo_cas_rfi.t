  $ litmus2desc --debug -set-libdir ./libdir --describe-dep-path other_litmus_tests/CoRW1+amo.cas-rfi.litmus
  litmus2desc: [DEBUG] Running herd with config: { libdir: ./libdir; through: none; skipped_checks: external; candidate_pruning: iico; }
  
  litmus2desc: [DEBUG] Running herd with config: { libdir: ./libdir; through: invalid; skipped_checks: ; candidate_pruning: iico; }
  
  litmus2desc: [DEBUG] Running herd with config: { libdir: ./libdir; through: invalid; skipped_checks: ; candidate_pruning: false; }
  
  This test asks whether one of the following candidate executions is architecturally Allowed:
  
  === First execution ===
  
  * The CAS instruction on P0, i.e. CAS W1,W2,[X0], generates an Explicit Memory Read Effect of Location x, and an Explicit Memory Write Effect of Location x with value 1;
  * The Register X1 on P0 holds the value 1 in the end, because the Explicit Memory Read Effect Reads-from the Explicit Memory Write Effect.
  
  === Second execution ===
  
  * The CAS instruction on P0, i.e. CAS W1,W2,[X0], generates an Explicit Memory Read Effect of Location x, and an Explicit Memory Write Effect of Location x with value 1;
  * The Register X1 on P0 holds the value 1 in the end, because the Register Read Effect originating from the CAS instruction has read the value 1 from the Register Write Effect originating from the MOV instruction.

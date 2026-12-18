Check that herd reports the address of the NOP after .pagealign moves it
past the start of P0's fault handler.

  $ herd7 -set-libdir ../libdir pagealign.litmus
  Warning: File "pagealign.litmus": Main code for P0 overlaps its fault handler at address 101000 (instruction at address 104096) (User error)
  [2]

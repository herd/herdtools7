aarch64.cat
  $ mcat2config7 --set-libdir ./libdir --let ca libdir/aarch64.cat
  Fr
  Co
  $ mcat2config7 --set-libdir ./libdir --let lrs libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,PosWR,[LxSx|Amo.Safe]?]
  $ mcat2config7 --set-libdir ./libdir --let Exp-haz-ob libdir/aarch64.cat
  [PosRR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  [[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  $ mcat2config7 --set-libdir ./libdir --let haz-ob libdir/aarch64.cat
  [PosRR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  [[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  $ mcat2config7 --set-libdir ./libdir --let Exp-obs libdir/aarch64.cat
  Rfe
  [Fre|Coe]
aarch64hwreqs.cat
  $ mcat2config7 --set-libdir ./libdir --let DSB-ob libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,DSB.SY***,[LxSx|Amo.Safe]?]
  [DSB.LD*R*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.SafeNoReturn],DSB.LD*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DSB.ST*W*,[LxSx|Amo.Safe]?]
  $ mcat2config7 --set-libdir ./libdir --let IFB-ob libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,DpCtrl,ISB,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpCtrlCsel,ISB,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpAddr,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpAddrCsel,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  [LxSx,[DSB.LD*W*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  [Amo.Safe,[DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  [Amo.SafeNoReturn,DSB.LD*W*,ISB,[LxSx|Amo.Safe]?]
  [[DSB.LD*R*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  $ mcat2config7 --set-libdir ./libdir --let dob libdir/aarch64.cat
  DpAddr
  DpData*W
  DpCtrl*W
  [DpCtrl*R,[LxSx|Amo.Safe]]
  [DpAddr,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  [DpAddr,[LxSx|Amo.Safe]?,Po**W]
  [DpAddr*R,[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?]
  [DpAddr*W,PosWR,[LxSx|Amo.Safe]?]
  [DpData*W,PosWR,[LxSx|Amo.Safe]?]
  $ mcat2config7 --set-libdir ./libdir --let pob libdir/aarch64.cat
  DpAddrCsel*W
  [DpAddrCsel*R,[LxSx|Amo.Safe]]
  DpDataCsel*W
  DpCtrlCsel*W
  [DpCtrlCsel*R,[LxSx|Amo.Safe]]
  [DpAddrCsel,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  [DpAddrCsel,[LxSx|Amo.Safe]?,Po**W]
  $ mcat2config7 --set-libdir ./libdir --let aob libdir/aarch64.cat
  [LxSx|Amo.Safe]
  [[LxSx|Amo.Safe],PosWR,A,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe],PosWR,Q,[LxSx|Amo.Safe]?]
  $ mcat2config7 --set-libdir ./libdir --let bob libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,DMB.SY***,[LxSx|Amo.Safe]?]
  [DMB.LD*R*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.SafeNoReturn],DMB.LD*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DMB.ST*WR,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe]?,DMB.ST*WW]
  [A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,L,Po*WR,A,[LxSx|Amo.Safe]?]
  [A,Po*R*,[LxSx|Amo.Safe]?]
  [A,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  [Q,Po*R*,[LxSx|Amo.Safe]?]
  [Q,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe],L]
  [[LxSx|Amo.Safe]?,Po**W,L]
aarch64deps.cat
  $ mcat2config7 --set-libdir ./libdir --let lwfs libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,Pos*R,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe]?,Pos*W]
Communication pruning
  $ mcat2config7 -prune communication --set-libdir ./libdir --let lwfs libdir/aarch64.cat
  Pos*W
  [Pos*R,[LxSx|Amo.Safe]]
  [Hat?,[LxSx|Amo.Safe],Pos*R,[LxSx|Amo.Safe]]
  [Hat?,[LxSx|Amo.Safe],Pos*W]
  $ mcat2config7 -prune communication --set-libdir ./libdir --let aob libdir/aarch64.cat
  [Hat?,[LxSx|Amo.Safe]]
  [Hat?,[LxSx|Amo.Safe],PosWR,A,[LxSx|Amo.Safe]?]
  [Hat?,[LxSx|Amo.Safe],PosWR,Q,[LxSx|Amo.Safe]?]
  $ mcat2config7 -prune communication --set-libdir ./libdir --let bob libdir/aarch64.cat
  [ExpObs,DMB.SY***,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [[Hat|ExpObs],[LxSx|Amo.Safe],DMB.SY***,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [DMB.LD*R*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [Hat?,[LxSx|Amo.SafeNoReturn],DMB.LD*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  DMB.ST*WW
  [DMB.ST*WR,[LxSx|Amo.Safe]]
  [Hat?,[LxSx|Amo.Safe],DMB.ST*WR,[LxSx|Amo.Safe]]
  [Hat?,[LxSx|Amo.Safe],DMB.ST*WW]
  [A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [ExpObs,Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [[Hat|ExpObs],[LxSx|Amo.Safe],Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [L,Po*WR,A,[LxSx|Amo.Safe]?]
  [Hat?,[LxSx|Amo.Safe],L,Po*WR,A,[LxSx|Amo.Safe]?]
  [A,Po*R*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [Hat?,A,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [Q,Po*R*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [Hat?,Q,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  [ExpObs,Po**R,[LxSx|Amo.Safe],L]
  [ExpObs,Po**W,L]
  [[Hat|ExpObs],[LxSx|Amo.Safe],Po**R,[LxSx|Amo.Safe],L]
  [[Hat|ExpObs],[LxSx|Amo.Safe],Po**W,L]
Communication-state pruning
  $ mcat2config7 -prune communication_state --set-libdir ./libdir --let lwfs libdir/aarch64.cat
  Pos*W
  [Pos*R,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Pos*R,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Pos*W]
  $ mcat2config7 -prune communication_state -prune pos_w --set-libdir ./libdir --let lwfs libdir/aarch64.cat
  [Pos*R,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Pos*R,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Pos*W]
  $ mcat2config7 -prune communication_state --set-libdir ./libdir --let Exp-obs libdir/aarch64.cat
  [@state(EndExpM)?,Rfe,@state(StartExpM)?]
  [@state(EndExpM)?,[Fre|Coe],@state(StartExpM)?]
  $ mcat2config7 -prune communication_state --set-libdir ./libdir --let Exp-haz-ob libdir/aarch64.cat
  [PosRR,[LxSx|Amo.Safe]?,[Fre|Coe],@state(StartExpM)?]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?,[Fre|Coe],@state(StartExpM)?]
  $ mcat2config7 -prune communication_state --set-libdir ./libdir --let aob libdir/aarch64.cat
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],PosWR,A,[LxSx|Amo.Safe]?]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],PosWR,Q,[LxSx|Amo.Safe]?]
  $ mcat2config7 -prune communication_state --set-libdir ./libdir --let bob libdir/aarch64.cat
  [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],DMB.SY***,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(StartExpM),[LxSx|Amo.Safe]?,DMB.SY***,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [DMB.LD*R*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.SafeNoReturn],DMB.LD*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  DMB.ST*WW
  [DMB.ST*WR,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],DMB.ST*WR,[LxSx|Amo.Safe]]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],DMB.ST*WW]
  [A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(StartExpM),[LxSx|Amo.Safe]?,Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [L,Po*WR,A,[LxSx|Amo.Safe]?]
  [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],L,Po*WR,A,[LxSx|Amo.Safe]?]
  [A,Po*R*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(EndExpM)?,Hat?,A,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [Q,Po*R*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(EndExpM)?,Hat?,Q,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],Po**R,[LxSx|Amo.Safe],L]
  [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],Po**W,L]
  [@state(StartExpM),[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe],L]
  [@state(StartExpM),[LxSx|Amo.Safe]?,Po**W,L]
Pos*W pruning
  $ mcat2config7 -prune pos_w --set-libdir ./libdir --let DSB-ob libdir/aarch64.cat
  [DSB.SY***,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe],DSB.SY***,[LxSx|Amo.Safe]?]
  [DSB.SY**R|DSB.SYd*W]
  [DSB.LD*R*,[LxSx|Amo.Safe]]
  [[LxSx|Amo.SafeNoReturn],DSB.LD*W*,[LxSx|Amo.Safe]?]
  [DSB.LDdRW|DSB.LD*RR]
  [DSB.ST*W*,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe],DSB.ST*W*,[LxSx|Amo.Safe]?]
  [DSB.STdWW|DSB.ST*WR]
  $ mcat2config7 -prune pos_w --set-libdir ./libdir --let IFB-ob libdir/aarch64.cat
  [[LxSx|Amo.Safe]?,DpCtrl,ISB,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpCtrlCsel,ISB,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpAddr,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,DpAddrCsel,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  [LxSx,[DSB.LD*W*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  [Amo.Safe,[DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  [Amo.SafeNoReturn,DSB.LD*W*,ISB,[LxSx|Amo.Safe]?]
  [[DSB.LD*R*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  $ mcat2config7 -prune pos_w --set-libdir ./libdir --let dob libdir/aarch64.cat
  [DpAddrdW|DpAddr*R]
  DpDatadW
  DpCtrldW
  [DpCtrl*R,[LxSx|Amo.Safe]]
  [DpAddr,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  [DpAddr,[LxSx|Amo.Safe]?,Po**W]
  [DpAddr*R,[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?]
  [DpAddr*W,PosWR,[LxSx|Amo.Safe]?]
  [DpData*W,PosWR,[LxSx|Amo.Safe]?]
  $ mcat2config7 -prune pos_w --set-libdir ./libdir --let pob libdir/aarch64.cat
  DpAddrCseldW
  [DpAddrCsel*R,[LxSx|Amo.Safe]]
  DpDataCseldW
  DpCtrlCseldW
  [DpCtrlCsel*R,[LxSx|Amo.Safe]]
  [DpAddrCsel,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  [DpAddrCsel,[LxSx|Amo.Safe]?,Po**W]
  $ mcat2config7 -prune pos_w --set-libdir ./libdir --let bob libdir/aarch64.cat
  [DMB.SY***,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe],DMB.SY***,[LxSx|Amo.Safe]?]
  [DMB.SY**R|DMB.SYd*W]
  [DMB.LD*R*,[LxSx|Amo.Safe]]
  [[LxSx|Amo.SafeNoReturn],DMB.LD*W*,[LxSx|Amo.Safe]?]
  [DMB.LDdRW|DMB.LD*RR]
  DMB.STdWW
  [[LxSx|Amo.Safe]?,DMB.ST*WR,[LxSx|Amo.Safe]]
  [[LxSx|Amo.Safe],DMB.ST*WW]
  [A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,Po**R,A,Amo.Safe,L,PodW*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,Pod*R,A,Amo.Safe,L,PosW*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,L,Po*WR,A,[LxSx|Amo.Safe]?]
  [A,Po*R*,[LxSx|Amo.Safe]?]
  [A,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  [Q,Po*R*,[LxSx|Amo.Safe]?]
  [Q,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  [[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe],L]
  [[LxSx|Amo.Safe]?,Po**W,L]
Pure unions (temporarily disabled as their output is very large)
$ mcat2config7 --set-libdir ./libdir --let pick-lob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let hw-reqs libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let obs libdir/aarch64.cat
Recursive unions (temporarily disabled as their output is very large)
$ mcat2config7 --set-libdir ./libdir --let ob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let lob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let local-hw-reqs libdir/aarch64.cat

Communication boundaries require adjacent program order.

  $ cat > boundaries.cat <<'CAT'
  > "Communication boundaries"
  > let prefix = [Exp & M]; po; [Exp & W]
  > let suffix = [Exp & R]; po; [Exp & M]
  > let trailing = [Exp & R]; po
  > let dependency = addr
  > let constrained = [Exp & R]; po; [Exp & W]
  > let atomic = [Exp & M]; rmw; [Exp & M]
  > let local_prefix = [Exp & M]; (po & same-loc); [Exp & W]
  > let local_suffix = [Exp & R]; (po & same-loc); [Exp & M]
  > let local_trailing = [Exp & R]; (po & same-loc)
  > CAT
  $ mcat2config7 --conf -prune amo_all -prune communication --let prefix --let suffix --let trailing --let dependency --let constrained --let local_prefix --let local_suffix --let local_trailing boundaries.cat | sed '/^$/d'
  ### prefix
  -safe [ExpObs,Po**W]
  ### suffix
  -safe [Po*R*,@after([ExpObs|Hat])]
  ### trailing
  -safe [Po*R*,@after([ExpObs|Hat])]
  ### dependency
  -safe DpAddr
  ### constrained
  -safe Po*RW
  ### local_prefix
  -safe Pos*W
  ### local_suffix
  -safe PosR*
  ### local_trailing
  -safe PosR*
  $ mcat2config7 --conf -prune amo_all -prune communication_state --let prefix --let suffix --let trailing --let dependency --let constrained --let local_prefix --let local_suffix --let local_trailing boundaries.cat | sed '/^$/d'
  ### prefix
  -safe [@state(StartExpM),Po**W]
  ### suffix
  -safe [Po*R*,@state(EndExpM)]
  ### trailing
  -safe [Po*R*,@state(EndExpM)]
  ### dependency
  -safe DpAddr
  ### constrained
  -safe Po*RW
  ### local_prefix
  -safe Pos*W
  ### local_suffix
  -safe PosR*
  ### local_trailing
  -safe PosR*
RMW endpoint expansion preserves the original plain-po boundary requirement.

  $ mcat2config7 --conf -prune communication --let prefix --let suffix --let trailing boundaries.cat | sed '/^$/d'
  ### prefix
  -safe [ExpObs,Po**R,[LxSx|Amo.Safe]]
  -safe [ExpObs,Po**W]
  -safe [[Hat|ExpObs],[LxSx|Amo.Safe],Po**R,[LxSx|Amo.Safe]]
  -safe [[Hat|ExpObs],[LxSx|Amo.Safe],Po**W]
  ### suffix
  -safe [Po*R*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -safe [Hat?,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  ### trailing
  -safe [Po*R*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -safe [Hat?,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  $ mcat2config7 --conf -prune communication_state --let prefix --let suffix --let trailing boundaries.cat | sed '/^$/d'
  ### prefix
  -safe [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],Po**R,[LxSx|Amo.Safe]]
  -safe [@state(EndExpM)?,Hat,[LxSx|Amo.Safe],Po**W]
  -safe [@state(StartExpM),[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  -safe [@state(StartExpM),[LxSx|Amo.Safe]?,Po**W]
  ### suffix
  -safe [Po*R*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  -safe [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  ### trailing
  -safe [Po*R*,[LxSx|Amo.Safe]?,@state(EndExpM)]
  -safe [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?,@state(EndExpM)]

  $ mcat2config7 --conf -prune communication --let atomic boundaries.cat
  ### atomic
  -safe [Hat?,[LxSx|Amo.Safe]]
  $ mcat2config7 --conf -prune communication_state --let atomic boundaries.cat
  ### atomic
  -safe [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe]]

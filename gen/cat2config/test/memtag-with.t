Explicit endpoints require at least one MemTag context.
  $ mcat2config7 --conf -mode memtag -prune amo_all -prune pos_w --let explicit memtag-with.cat
  ### explicit
  -safe DpDatadW
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpDatadW,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpDatadW,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?]

Implicit tag reads use directional Tag-obs contexts without state pruning.
  $ mcat2config7 --conf -mode memtag -prune amo_all --let implicit_start --let implicit_end memtag-with.cat
  ### implicit_start
  -relax [@with([[T,Rfe]|[T,Coe]]),Pos*W,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]
  
  ### implicit_end
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpAddr,@with([[Fre,T]|[Coe,T]])]

Internal explicit tags remain annotations between non-communication edges.
  $ mcat2config7 --conf -mode memtag -prune amo_all --let internal_tag memtag-with.cat
  ### internal_tag
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpData*W,T,Po*WW,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?]

Communication endpoints use context alternatives instead of literal tags.
  $ mcat2config7 --conf -mode memtag -prune amo_all --let tag_obs --let tag_obs_end memtag-with.cat
  ### tag_obs
  -relax [@with(T),[Rfe|Coe],@with([[Fre,T]|[Coe,T]])]
  
  ### tag_obs_end
  -relax [@with([[T,Rfe]|[T,Coe]]),[Fre|Coe],@with(T)]

The default translation has no MemTag contexts.
  $ mcat2config7 --conf -prune amo_all -prune pos_w --let explicit --let implicit_start --let implicit_end memtag-with.cat
  ### explicit
  -safe DpDatadW
  
  ### implicit_start
  
  ### implicit_end

State pruning uses the existing implicit-event state representation.
  $ mcat2config7 --conf -mode memtag -prune amo_all -prune communication_state --let implicit_start --let implicit_end memtag-with.cat
  ### implicit_start
  -relax [@state(ImpTagR),Pos*W,T]
  
  ### implicit_end
  -relax [T?,DpAddr,@state(ImpTagR)]

VMSA endpoints retain their existing representation.
  $ mcat2config7 --conf -mode vmsa -prune amo_all --let vmsa_only memtag-with.cat
  ### vmsa_only
  -relax [Pte,Po*RW,PteV1]

RMW expansion keeps the implicit-read requirement before its synthetic write.
  $ mcat2config7 --conf -mode memtag --let implicit_end memtag-with.cat
  ### implicit_end
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpAddr,@with([[Fre,T]|[Coe,T]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpAddr,@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,[LxSx|Amo.Safe],DpAddr,@with([[Fre,T]|[Coe,T]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,[LxSx|Amo.Safe],DpAddr,@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe],T,DpAddr,@with([[Fre,T]|[Coe,T]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe],T,DpAddr,@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe]]

Internal communication boundaries constrain the tag through composition.
  $ mcat2config7 --conf -mode memtag -prune amo_all --let internal_communication memtag-with.cat
  ### internal_communication
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpData*W,@with(T),Rfe,@with(T)]

Standalone communication has no extra observation wrapping.
  $ mcat2config7 --conf -mode memtag -prune communication --let explicit_observation memtag-with.cat
  ### explicit_observation
  -safe Rfe
  -relax [@with(T),Rfe,@with(T)]

Alternative endpoint contexts form one optional with predicate.
  $ mcat2config7 --conf -mode memtag -prune amo_all --let open_target memtag-with.cat
  ### open_target
  -safe DpAddr
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpAddr,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpAddr,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?]

Ordinary control/ISB routes remain safe when MemTag mode is enabled.
  $ mcat2config7 --conf -mode memtag -prune communication -prune dpctrl --let ifb memtag-with.cat
  ### ifb
  -safe [DpCtrl*R,ISB,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -safe [Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpCtrl*R,ISB,[T|@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])],[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpCtrl*R,ISB,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpCtrl*R,ISB,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,[T|@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])]?,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,[T|@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])],[LxSx|Amo.Safe],@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]]),@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpCtrl*R,ISB,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpCtrl*R,ISB,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),Hat?,[LxSx|Amo.Safe],T,DpCtrl*R,ISB,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),Hat?,[LxSx|Amo.Safe],T,DpCtrl*R,ISB,[T|@with([[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])],[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),Hat?,[LxSx|Amo.Safe],T,DpCtrl*R,ISB,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]|[Fre,T]|[Coe,T]])?,@after([ExpObs|Hat])]

Communication-state pruning uses states rather than MemTag contexts.

  $ mcat2config7 --conf -mode memtag -prune amo_all -prune communication_state --let ifb memtag-with.cat
  ### ifb
  -safe [DpCtrl,ISB,@state(EndExpM)]
  -relax [T,DpCtrl,ISB,[@state(EndExpM)|@state(ImpTagR)|@state(ImpTagW)]]
  -relax [DpCtrl,ISB,[@state(ImpTagR)|@state(ImpTagW)]]
  -relax [T?,DpCtrl,T,ISB,@state(EndExpM)]

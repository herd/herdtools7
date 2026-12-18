(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2026-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

module type CommonConfig = sig
  val show : PrettyConf.show
  val nshow : int option
  val restrict : Restrict.t
  val outcomereads : bool
  val badexecs : bool
  val badflag : string option
  val throughflag : string option
  include Mem.CommonConfig
  val statelessrc11 : bool
  val skipchecks : StringSet.t
  val dumpallfaults : bool
  module Timer : Timer.S
end

module type Config = sig
  include CommonConfig
  val byte : MachSize.sz
  val dirty : DirtyBit.t option
end

module TestResult : sig
  type 'stset stats
  (** Aggregate statistics for a test run.

      The ['stset] parameter is the type of sets of final states,
      as returned by [states]. *)

  val states : 's stats -> 's
  (** Final states. *)

  val failed_candidates : 's stats -> int
  (** Number of candidate executions rejected by the memory model. *)

  val candidates : 's stats -> int
  (** Number of valid candidate executions, i.e. accepted by the memory model. *)

  val positive : 's stats -> int
  (** Number of valid candidate executions satisfying the test condition. *)

  val negative : 's stats -> int
  (** Number of valid candidate executions not satisfying the test condition. *)

  val flagged : 's stats -> int list Flag.Map.t
  (** Flags attached to accounted candidate executions. *)

  val cutoff : 's stats -> string option
  (** Description of the first unrolling cutoff encountered, if any. *)

  val has_bad_execs : badflag:string option -> 'stset stats -> bool
  (** [has_bad_execs ~badflag stats] is [true] when [stats] contains an
      undefined execution, or an execution carrying [badflag] when one is
      configured. *)

  type ('conc, 'state, 'sets, 'rels, 'event) execution

  val concrete : ('conc, 'state, 'sets, 'rels, 'event) execution -> 'conc

  val final_state : ('conc, 'state, 'sets, 'rels, 'event) execution -> 'state
  (** Per-execution final state, restricted to displayed locations and faults.
      It may include registers omitted from the aggregate outcomes. *)

  val passes_check : ('conc, 'state, 'sets, 'rels, 'event) execution -> bool
  (** Whether the execution satisfies the test proposition. *)

  val check_result :
    ('conc, 'state, 'sets, 'rels, 'event) execution -> 'event CheckResult.t
  (** Model acceptance, carrying one witness per reached, non-skipped ordinary
      CAT check failure, in evaluation order. *)


  val flags : ('conc, 'state, 'sets, 'rels, 'event) execution -> Flag.Set.t

  val sets : ('conc, 'state, 'sets, 'rels, 'event) execution -> 'sets

  val relations : ('conc, 'state, 'sets, 'rels, 'event) execution -> 'rels

  type ('es, 'exec, 'stats) t =
    { event_structures : 'es list;
      (** Event structures generated for the test. *)

      exec_iter : ('exec -> unit) -> 'stats
      (** [exec_iter f] iterates over a sequence of executions, applying [f] to
          each. It then returns aggregate statistics for the test run.
          Executions are delivered immediately in exploration order. Their
          final states may include registers omitted from aggregate outcomes. *)
    }

  module Make (S : SemExtra.S) : sig
    (** This module provides specialized versions of {!TestResul} types for a
        concrete semantics module [S], as well as helper functions on
        {!execution} and {!stat} instances that only make sense on specialized
        versions on them, that therefore cannot live in the generic
        {!TestResult} module. *)

    type nonrec stats = S.A.StateSet.t stats
    type nonrec execution = (S.concrete, S.A.final_state, S.set_pp, S.rel_pp, S.event) execution
    type nonrec t = (S.event_structure, execution, stats) t

    val count_prop : byte:MachSize.Tag.t -> S.test -> stats -> int
    (** [count_prop ~byte test stats] counts the final states in [stats] that
        satisfy [test]'s condition. *)
  end
end

module Make (O: Config)(M:XXXMem.S) : sig
  type test_results = TestResult.Make(M.S).t

  val run : M.S.test -> M.S.test * test_results
  (** [run test] executes [test] according to the configured model and returns
      the possibly updated test together with its results.

      The sequence of executions exposed by the returned result's [exec_iter]
      iterator depends on the configuration. In particular, it may be filtered
      and capped by parameters such as [O.show] and [O.nshow].

      Preparation and iterator consumption use separate, accumulated run-timer
      scopes. Execution callbacks count towards run time and are excluded from
      model time. The stateless RC11 model timer includes its combined
      exploration and checking. *)
end

module type PrinterConfig = sig
  module PC : PrettyConf.S
  module Timer : Timer.S
  val candidates : bool
  val verbose : int
  val show : PrettyConf.show
  val speedcheck : Speed.t
  val badflag : string option
end

module Printer (O : PrinterConfig) (S : SemExtra.S) : sig
  type stats := TestResult.Make(S).stats
  type execution := TestResult.Make(S).execution

  val dump_final_state : S.test -> S.A.final_state -> string
  val verdict : S.constr -> stats -> string
  val observation : S.constr -> pos:int -> neg:int -> string
  val pp_stats : ?time:float -> S.test -> stats -> Format.formatter -> unit
  val dump_exec_graph : Model.t -> S.test -> execution -> out_channel -> unit
  val dump_exec_graphs :
    Model.t -> S.test -> TestResult.Make(S).t -> out_channel -> int * stats
  (** Buffer the data needed for graph printing, then print graphs with projected
      final-state captions. Returns the graph count and aggregate statistics.

      The run-timer scope covers exploration, graph preparation, projection and
      rendering. [O.Timer] must be the same timer module used to run the test;
      nested run-timer scopes are counted once. *)
end

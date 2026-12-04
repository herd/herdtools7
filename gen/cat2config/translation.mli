(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2025 Arm Limited and/or its affiliates                         *)
(* <open-source-office@arm.com>                                             *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

type relax (* Type of diy relaxations with predicates *)
type output
type output_kind = Safe | Relax

type mode = Memtag | Vmsa | Ifetch

type prune =
  | Amo_all
  | Amo_m
  | Communication
  | Communication_state
  | Dpctrl
  | Dsb_ob
  | Pos_w

val prune_all : prune list
val output_kind : output -> output_kind
val pp_output : output -> string

(* Resolve set predicates against the other clauses of the same binding. *)
val resolve_predicates : Ir.rel_nf list -> Ir.rel_nf list

(* Translate a cat relation into a (possibly-empty) list of diy relaxations.

   Each relaxation from this list is to be interpreted as a stand-alone,
   alternative representation, out of possibly many, of the input relation.

   With [Memtag] enabled, explicit tag endpoints and implicit tag reads are
   represented by contextual [@with] predicates. Their placement is resolved
   after composing edges, independently of communication pruning. Other modes
   retain their existing representation. Executing the resulting configuration
   requires a diy7 implementation of [@with].
 *)
val translate : modes:mode list option -> prune:prune list -> binding:string ->
  Ir.rel_nf -> output list

(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2018-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

type t =
 (* RISCV: tagged accesses as amo's with x0 as arg (load) or result (store) *)
  | AsAmo
  | ConstsInInit
(* Mixed size -> diy specific *)
  | Mixed
(* Lift the default restriction of mixed-size annotation to depth one *)
  | FullMixed
(* Allow non-overlapping mixed accesses *)
  | MixedDisjoint
(* Require strict overlap *)
  | MixedStrictOverlap
(* Self-modifying code *)
  | Self
(* MTE = Memory tagging *)
  | MemTag
(* C: Prevents the use of Volatile to capture bugs in compilation *)
  | NoVolatile
(* Morello C64 instruction set *)
  | Morello
(* Explicit virtual memory *)
  | KVM
(* Do not  observe faults, in KVM mode *)
  | NoFault
(* Enhanced Translation Synchronisation *)
  | ETS2 | ETS3
(* Synchronisation mode *)
  | Sync | Async | Asym
(* Store-only mode *)
  | StoreOnly
(* Neon AArch64 extension *)
  | Neon
(* SVE AArch64 extension *)
  | SVE
(* SME AArch64 extension *)
  | SME
(* Constrained Unpredictable, ie generate tests thar may exhibit
   such behaviours. Typically LDXR / STXR of different size or address. *)
  | ConstrainedUnpredictable

val tags : string list
val all_t : t list

val parse : string -> t option

val pp : t -> string
val pp_herd_variant : t -> string option

type set

val empty : set
val add : t -> set -> set
val remove : t -> set -> set
val has : t -> set -> bool
val is_mixed : set -> bool
val is_kvm : set -> bool
val validate : set -> unit

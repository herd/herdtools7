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


module type S = sig
  type t

  val start : t -> unit
  val stop : t -> unit

  val with_timer : t -> (unit -> 'a) -> 'a
  (** [with_timer timer f] measures the CPU time spent in [f ()], stopping the
      timer on return or exception. Nested scopes of the same timer are counted
      once; successive scopes accumulate. *)

  val pp : Format.formatter -> t -> unit
  (** Print completed CPU-time intervals accumulated so far, without resetting
      the timer. *)

  val semantics : t
  val model : t
  val run : t
  (** Accumulated time preparing tests and consuming their results, including
      graph rendering. Result reporting and viewer invocation are excluded. *)
end

module Ok : S
module No : S


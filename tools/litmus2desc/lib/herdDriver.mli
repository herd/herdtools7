(****************************************************************************)
(*                           The Diy toolsuite                              *)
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

open Herd_core

module Config : sig
  type t

  val make :
    ?libdir:string ->
    ?through:Model.through ->
    ?skipped_checks:string list ->
    ?candidate_pruning:OptAce.t ->
    unit ->
    t

  val pp : Format.formatter -> t -> unit
end

val top : config:Config.t -> string -> (module RunTest.Outcome)

val fold_execs :
  ('exec -> 'a -> 'a) ->
  'a ->
  ('es, 'exec, 'stats) Top_herd.TestResult.t ->
  'a * 'stats

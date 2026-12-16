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
(** The format used by [mapply7 -result]. *)

type t = {
  id : int ;
  (** Zero-based task ID in input order. *)
  status : int ;
  (** Task exit code. *)
  stdout : string list ;
  (** Lines captured from the task's standard output. *)
  stderr : string list ;
  (** Lines captured from the task's standard error. *)
}

val write : out_channel -> t -> unit
(** [write channel frame] writes [frame] to [channel] and flushes [channel]. *)

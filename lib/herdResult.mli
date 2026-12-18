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

type 'error read_error =
  | Source_error of 'error
  | Frame_error of string
  | Callback_exception of exn

val read :
  with_lines:((string -> unit) -> (unit, 'error) result) ->
  on_frame:(t -> (unit, string) result) ->
  (unit, 'error read_error) result
(** [read ~with_lines ~on_frame] calls [with_lines] with a function that
    accepts one line at a time and calls [on_frame frame] for each complete
    frame.

    If [with_lines] returns [Error e], [read] returns
    [Error (Source_error e)]. Otherwise, a malformed or incomplete
    frame or an error returned by [on_frame] produces [Frame_error].
    An exception raised by either callback produces [Callback_exception]. *)

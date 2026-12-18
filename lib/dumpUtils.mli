(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2015-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

val dump_location_item :
  ('loc -> string) -> ('v -> string) -> ('ftype -> string) ->
  ('loc,'v,'ftype) LocationsItem.t -> string

val dump_locations :
  ('loc -> string) -> ('v -> string) -> ('ftype -> string) ->
  ('loc ,'v,'ftype) LocationsItem.t list -> string

val dump_state : ('bd -> string) -> 'bd list list -> string list

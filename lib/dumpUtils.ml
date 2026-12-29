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

open Printf

let dump_location_item dump_location dump_v dump_ft =
    let open TestType in
    let dump_location = ConstrGen.dump_rloc dump_location in
    let dump_loc_type loc t = match t with
    | TyDef -> dump_location loc
    | TyDefPointer -> dump_location loc ^"*"
    | Ty t -> sprintf "%s %s" (dump_location loc) t
    | Pointer t -> sprintf "%s %s*" (dump_location loc) t
    | TyArray _|Atomic _ -> assert false (* No arrays nor atomics here *)
    in
    let open LocationsItem in
    function
    | Loc (loc,t) -> dump_loc_type loc t
    | Fault f -> Fault.pp_fatom dump_v dump_ft f

let dump_locations dump_location dump_v dump_ft env = match env with
| [] -> ""
| _::_ ->
    let pp = List.map (dump_location_item dump_location dump_v dump_ft) env in
    sprintf "locations [%s;]" (String.concat "; " pp)

let dump_state dump_state_atom =
  List.map
    (fun bds ->
      String.concat " "
        (List.map
           (fun bd ->
             let pp = dump_state_atom bd in
             sprintf "%s;" pp)
           bds))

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
type t = {
  id : int ;
  status : int ;
  stdout : string list ;
  stderr : string list ;
}

let write channel {id; status; stdout; stderr} =
  Printf.fprintf channel "%i %i %i %i\n" id status
    (List.length stdout) (List.length stderr) ;
  List.iter (Printf.fprintf channel "%s\n") stdout ;
  List.iter (Printf.fprintf channel "%s\n") stderr ;
  flush channel

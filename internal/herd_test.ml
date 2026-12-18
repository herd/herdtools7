(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2023-present Institut National de Recherche en Informatique et *)
(* en Automatique, ARM Ltd and the authors. All rights reserved.            *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

(** A tool that runs herd and compares its output against reference files *)

let () =
  if false then
    let xs = Array.to_list Sys.argv in
    Printf.eprintf "%s\n%!" (String.concat " " xs)

type flags = { verbose:bool; nohash:bool; check:TestHerd.check; }
let noflags = { verbose=false; nohash=false; check=TestHerd.All; }

let Args.{args; com; wrapped} = Args.split_wrapper_args Sys.argv

let flags, litmus =
  let get_litmus = function
    | Some litmus -> litmus
    | None ->
        Printf.eprintf "%s: Could not find litmus among arguments: [%s]\n%!"
          Sys.argv.(0) (String.concat "; " args) ;
        exit 1 in
  let rec gather_args (flags, litmus) args =
    match args with
    | [] ->
        flags, get_litmus litmus
    | "-verbose" :: args ->
        gather_args ({flags with verbose=true}, litmus) args
    | "-checkstates" :: args ->
        gather_args ({flags with check=TestHerd.Sta}, litmus) args
    | "-checkobs" :: args ->
        gather_args ({flags with check=TestHerd.Obs}, litmus) args
    | "-nohash" :: args ->
        gather_args ({flags with nohash=true}, litmus) args
    | arg :: args when String.ends_with ~suffix:".litmus" arg ->
        gather_args (flags, Some arg) args
    | _ :: args ->
        gather_args (flags, litmus) args
  in
  gather_args (noflags, None) args

let () =
  let expected = TestHerd.expected_of_litmus litmus
  and expected_failure = Some (TestHerd.expected_failure_of_litmus litmus)
  and expected_warn = Some (TestHerd.expected_warn_of_litmus litmus) in
  let test =
    match TestHerd.run_herd_one ~verbose:flags.verbose ~herd:com ~args:wrapped litmus with
    | Error e -> Error (TestHerd.Command_error e)
    | Ok result ->
        TestHerd.output_matches_expected ~check:flags.check ~nohash:flags.nohash
          result expected expected_failure expected_warn
  in
  match test with
  | Ok () -> exit 0
  | Error e ->
      Printf.printf "Test not ok: %s %s; error %s\n%!"
          (String.concat " " (com::wrapped)) litmus (TestHerd.pp_expectation_error e) ;
      exit 1

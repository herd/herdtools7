(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2010-present Institut National de Recherche en Informatique et *)
(* en Automatique, ARM Ltd and the authors. All rights reserved.            *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

(** A tool that runs regression tests of herd7, against .expected files. *)

(* Flags. *)

type path = string

type flags = {
  herd       : path ;
  libdir     : path ;
  litmus_dir : path ;
  variants   : string list ;
  conf       : path option ;
  nohash     : bool ;
  check      : TestHerd.check ;
  verbose    : bool ;
}


(* Utilities. *)

let litmuses_to_sort = 1000

(** [for_each_litmus_in_dir dir f] applies [f] to each .litmus file in [dir].
 *  It reads [litmuses_to_sort] entries first and sorts them before applying [f],
 *  then applies [f] to entries in an undefined order after that.
 *  This is to balance readability of test output in `make test`,
 *  while allowing the tool to scale to arbitrarily large directories. *)
let for_each_litmus_in_dir dir f =
  let handle = Unix.opendir dir in
  let readdir () =
    try Some (Unix.readdir handle)
    with End_of_file -> None
  in
  let rec next_litmus () =
    match readdir () with
    | Some name ->
        if TestHerd.is_litmus name then
          Some name
        else
          next_litmus ()
    | None ->
        None
  in
  let rec first_n_litmuses n acc =
    if n = 0 then
      acc
    else
      match next_litmus () with
      | Some litmus -> first_n_litmuses (n-1) (litmus :: acc)
      | None -> acc
  in
  let rec for_each_remaining_litmus f =
    match next_litmus () with
    | Some litmus ->
        f (Filename.concat dir litmus) ;
        for_each_remaining_litmus f
    | None ->
        ()
  in
  Fun.protect
    ~finally:(fun () -> Unix.closedir handle)
    (fun () ->
      first_n_litmuses litmuses_to_sort []
        |> List.sort String.compare
        |> List.map (Filename.concat dir)
        |> List.iter f ;

      for_each_remaining_litmus f
    )

let read_litmus_dir litmus_dir =
  let litmuses = ref [] in
  let () =
    for_each_litmus_in_dir litmus_dir
      (fun litmus -> litmuses :=  litmus :: !litmuses) in
  List.rev !litmuses


(* Commands. *)

let show_tests_seq flags =
  let command_of_litmus l =
    TestHerd.herd_command ~bell:None ~cat:None
      ~conf:flags.conf
      ~variants:flags.variants
      ~libdir:flags.libdir
      flags.herd [l]
  in
  for_each_litmus_in_dir flags.litmus_dir (fun l ->
    command_of_litmus l |> print_string ;
    print_char '\n'
  )

let show_tests_par j flags =
  let herd = flags.herd
  and args =
    TestHerd.herd_args ~bell:None ~cat:None ~conf:flags.conf
      ~variants:flags.variants ~libdir:flags.libdir ~timeout:None
      ~checkfilter:None ~speedcheck:None in
  let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
  let litmuses = read_litmus_dir flags.litmus_dir in
  let args =
    TestHerd.mapply_herd_test_args ~litmuses ~j ~verbose:false ~nohash:false
      ~check:TestHerd.All ~herd args
  in
  let com = Command.command mapply args in
  Printf.printf "%s\n%!" com

  let show_tests ?j flags =
    match j with
    | None -> show_tests_seq flags
    | Some j -> show_tests_par j flags

  let run_tests_seq flags =
    let args =
      TestHerd.herd_args ~bell:None ~cat:None ~conf:flags.conf
        ~variants:flags.variants ~libdir:flags.libdir ~timeout:None
        ~speedcheck:None ~checkfilter:None in
    let test_passes l =
      match TestHerd.run_herd_one ~verbose:flags.verbose ~herd:flags.herd ~args l with
      | Error e -> Error (TestHerd.Command_error e)
      | Ok result ->
          TestHerd.output_matches_expected ~check:flags.check ~nohash:flags.nohash
            result (TestHerd.expected_of_litmus l)
            (Some (TestHerd.expected_failure_of_litmus l))
            (Some (TestHerd.expected_warn_of_litmus l))
  in
  let found_errors = ref [] in
  for_each_litmus_in_dir flags.litmus_dir (fun l ->
      match test_passes l with
      | Ok () -> ()
      | Error e ->
          Printf.printf "Test not ok: %s; error %s\n%!"
            l (TestHerd.pp_expectation_error e) ;
          found_errors := e :: !found_errors
    ) ;
  if !found_errors <> [] then begin
    Printf.printf "Some tests had errors\n" ;
    exit 1
  end

type wrapper = Promote | Test

let do_run_test_par wrapper j flags =
  let _dbg = false in
  let herd = flags.herd
  and herd_args =
    TestHerd.herd_args ~bell:None ~cat:None ~conf:flags.conf
      ~variants:flags.variants ~libdir:flags.libdir ~timeout:None
      ~checkfilter:None ~speedcheck:None in
  let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
  let litmuses = read_litmus_dir flags.litmus_dir in
  let args = match wrapper with
  | Test ->
    TestHerd.mapply_herd_test_args ~litmuses ~j ~verbose:flags.verbose
      ~nohash:flags.nohash ~check:flags.check ~herd herd_args
  | Promote ->
    TestHerd.mapply_herd_promote_args ~litmuses ~j ~check:flags.check ~herd herd_args
  in
  let () =
    if _dbg then
      let com = Command.command mapply args in
      Printf.eprintf "Will run: %s\n%!" com in
  let st = Command.run_status mapply args in
  match st with
  | Ok 0 -> ()
  | Ok ec when ec = 128 + 26 -> (* SIGVTALRM *)
    Printf.printf "Some tests timed out\n" ;
    exit ec
  | _ ->
    Printf.printf "Some tests had errors\n" ;
    exit 1

let run_test_par = do_run_test_par Test

let run_tests ?j flags =
  match j with
  | None -> run_tests_seq flags
  | Some j -> run_test_par j flags


let promote_tests_seq flags =
  let args =
    TestHerd.herd_args ~bell:None ~cat:None ~conf:flags.conf
      ~variants:flags.variants ~libdir:flags.libdir ~timeout:None
      ~speedcheck:None ~checkfilter:None
  in
  let output_of_litmus l = TestHerd.run_herd_one ~herd:flags.herd ~args l in
  let everything_ok = ref true in
  for_each_litmus_in_dir flags.litmus_dir
    (fun litmus ->
      let ok =
        output_of_litmus litmus
        |> Result.fold ~ok:TestHerd.promote ~error:(fun _ -> false)
      in
      if not ok then everything_ok := false) ;
  if not !everything_ok then begin
    Printf.printf "Some tests had errors\n" ;
    exit 1
  end

let promote_tests_par = do_run_test_par Promote

let promote_tests ?j flags =
  let flags = { flags with check = TestHerd.All; } in
  match j with
  | None -> promote_tests_seq flags
  | Some j -> promote_tests_par j flags


let usage = String.concat "\n" [
  Printf.sprintf "Usage: %s [options] (show|test|promote)" (Filename.basename Sys.argv.(0)) ;
  "" ;
  "Commands:" ;
  "  show     Print the herd7 commands that would be run." ;
  "  test     Compare the output of herd7 against .expected files." ;
  "  promote  Update .expected and .expected-failure files to the output of herd7." ;
  "" ;
  "Options:" ;
]

let () =
  (* Required arguments. *)
  let herd = ref "" in
  let libdir = ref "" in
  let litmus_dir = ref "" in

  (* Optional arguments. *)
  let conf = ref None in
  let variants = ref [] in
  let j = ref None in
  let nohash = ref false in
  let check = ref TestHerd.All in
  let verbose = ref false in

  let anon_args = ref [] in

  let options = [
    Args.verbose verbose;
    Args.npar j;  Args.nohash nohash;
    Args.checkobs  check ; Args.checkstates  check ;
    Args.is_file ("-herd-path",   Arg.Set_string herd,           "path to herd binary") ;
    Args.is_dir  ("-libdir-path", Arg.Set_string libdir,         "path to herd libdir") ;
    Args.is_dir  ("-litmus-dir",  Arg.Set_string litmus_dir,     "path to directory of .litmus files to test against") ;
    Args.is_file ("-conf",        Args.set_string_option conf,   "path to config file to pass to herd7") ;
                  "-variant",     Args.append_string variants,   "variant to pass to herd7" ;
  ] in
  Arg.parse options (fun a -> anon_args := a :: !anon_args) usage ;

  let exit_with_error msg =
    Printf.printf "%s: %s.\n" Sys.argv.(0) msg ;
    Arg.usage options usage ;
    exit 2
  in

  if !herd = "" then
    exit_with_error "Must set -herd-path" ;
  if !libdir = "" then
    exit_with_error "Must set -libdir-path" ;
  if !litmus_dir = "" then
    exit_with_error "Must set -litmus-dir" ;

  let flags = {
    herd = !herd ;
    libdir = !libdir ;
    litmus_dir = !litmus_dir ;
    conf = !conf ;
    variants = !variants ;
    nohash = !nohash ;
    check = !check ;
    verbose = !verbose ;
    } in
  let j = !j in
  match !anon_args with
  | "show" :: [] -> show_tests ?j flags
  | "test" :: [] -> run_tests ?j flags
  | "promote" :: [] -> promote_tests ?j flags
  | _ -> exit_with_error "Must provide one command of: show, test, promote"

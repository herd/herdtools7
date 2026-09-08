(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2026-present Institut National de Recherche en Informatique et *)
(* en Automatique, ARM Ltd and the authors. All rights reserved.            *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

let with_mock f =
  let dir = Filesystem.new_temp_dir () in
  Fun.protect ~finally:(fun () -> Filesystem.remove_recursive dir) (fun () ->
    let herd = Filename.concat dir "herd7" in
    Unix.symlink "/bin/echo" herd ;
    let mapply = Sys.argv.(1) in
    let mapply =
      if Filename.is_relative mapply then Filename.concat (Sys.getcwd ()) mapply
      else mapply in
    Unix.symlink mapply (Filename.concat dir "mapply7") ;
    f dir herd)

let check_results ?j ~herd inputs expected =
  match TestHerd.run_herd ?j ~herd ~args:[] inputs with
  | Error (HerdResult.Source_error e) -> Test.fail (Command.string_of_error e)
  | Error (HerdResult.Frame_error msg) -> Test.fail msg
  | Error (HerdResult.Callback_exception exn) -> raise exn
  | Ok results ->
      let actual =
        List.map (fun TestHerd.{litmus; status; stdout; stderr} ->
          litmus, status, stdout, stderr) results in
      let expected = List.map (fun path -> path, 0, [path], []) expected in
      if actual <> expected then Test.fail "Unexpected litmus paths or output"

let tests = [
  "Results follow input order with one or two workers", (fun () ->
    with_mock (fun _ herd ->
      let inputs = ["z.litmus"; "a.litmus"] in
      check_results ~herd inputs inputs ;
      check_results ~j:2 ~herd inputs inputs)) ;
  "Parallel results expand index files", (fun () ->
    with_mock (fun dir herd ->
      let index = Filename.concat dir "@all" in
      Filesystem.write_file index (fun out ->
        output_string out "# Tests\nz.litmus\n\na.litmus\n") ;
      check_results ~j:2 ~herd ["before.litmus"; index; "after.litmus"]
        ["before.litmus"; Filename.concat dir "z.litmus";
         Filename.concat dir "a.litmus"; "after.litmus"])) ;
]

let () = Test.run tests

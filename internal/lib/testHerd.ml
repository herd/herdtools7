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

(* Utilities for running Herd binaries in tests. *)

let _dbg = false

type path = string

type stdout_lines = string list
type stderr_lines = string list
type run_result = {
  litmus:path ;
  status:int ;
  stdout:stdout_lines ;
  stderr:stderr_lines ;
}
type speedcheck = [`True | `False | `Fast]

let outname l = l ^ ".out"
and errname l = l ^ ".err"

let read_file name =
  if Sys.file_exists name then
    Filesystem.read_file name Channel.read_lines
  else []

(*****************************)
(* Log "complete" comparison *)
(*****************************)

let time_re = Str.regexp "^Time "

let is_stable line = not (Str.string_match time_re line 0)

let without_unstable_lines lines = List.filter is_stable lines

let hash_re = Str.regexp "^Hash="

(* If both string contain the "unrolling limit exceeded",
  then droping the file names and temperate directory,
  and matching the following characters. *)
let match_unrolling_limit l1 l2 =
  let re = Str.regexp "unrolling limit exceeded.*$" in
  try
    let _ = Str.search_forward re l1 0 in
    let matched_l1 = Str.matched_string l1 in
    let _ = Str.search_forward re l2 0 in
    let matched_l2 = Str.matched_string l2 in
    matched_l1 = matched_l2
  with Not_found -> false

let compare_lines nohash l1 l2 =
  match_unrolling_limit l1 l2
  || (nohash
   && Str.string_match hash_re l1 0
   && Str.string_match hash_re l2 0)
  || String.equal l1 l2

let log_equal nohash xs ys =
  List.equal (compare_lines nohash) xs ys

let log_diff  nohash xs ys = not (log_equal nohash xs ys)


(**************************)
(* Observation comparison *)
(**************************)

let rec extract_obs = function
  | [] -> "NoObs"
  | x::xs ->
      let ys = String.split_on_char ' ' x in
      match ys with
      | "Observation"::_::_::"0"::"0"::_ -> "Empty"
      | "Observation"::_::key::_ -> key
      | _ -> extract_obs xs

let obs_equal litmus xs ys =
  let ox = extract_obs xs and oy = extract_obs ys in
  let r = String.equal ox oy in
  if not r then begin
    Printf.eprintf "%s: Observation failed, %s vs. %s\n%!" litmus  ox oy
  end ;
  r

let obs_diff litmus _ xs ys = not (obs_equal litmus xs ys)

(**************************)
(* Final state comparison *)
(**************************)

let pp_norm_states chan =
  List.iter
    (fun xs ->
       let xs = List.map (Printf.sprintf "%s") xs in
       Printf.fprintf chan "%s\n" (String.concat " " xs))

let norm_states xs =
  List.fold_left
    (fun k x -> match LexState.as_state x with
       | [] -> k
       | ws -> List.sort String.compare ws::k)
    [] xs
  |> List.sort (List.compare String.compare)

let states_equal litmus xs ys =
  let xs0 = norm_states xs and ys0 = norm_states ys in
  let eq = List.equal (List.equal String.equal) xs0 ys0 in
  if _dbg || not eq then begin
    Printf.eprintf "%s on %s\n" (if eq then "Ok" else "Fail") litmus ;
    Printf.eprintf "** Expected:\n" ; pp_norm_states stderr ys0 ;
    Printf.eprintf "** Out     :\n" ; pp_norm_states stderr xs0 ;
    prerr_endline "" ;
    ()
  end ;
  eq

let states_diff litmus _ xs ys = not (states_equal litmus xs ys)

(** Type of comparison for stdout logs *)

type check =
  | All (** Complete, except non stable item such as time *)
  | Obs (** Observation, _i.e._ Newver/Sometimes/Always *)
  | Sta (** Final states *)

let pp_check = function
  | All -> "All"
  | Obs -> "Obs"
  | Sta -> "States"

let checklog litmus  = function
  | All -> log_diff
  | Obs -> obs_diff litmus
  | Sta -> states_diff litmus

let checkerrlog = function
  | All -> log_diff
  | Obs|Sta ->
  fun _ xs ys ->
    match xs,ys with
    | ([],[])|(_::_,_::_) -> false
    | ([],_::_)|(_::_,[]) -> true

let herd_args ~bell ~cat ~conf ~variants ~libdir ~timeout ~speedcheck
    ~checkfilter =
  let timeout =
    match timeout with
    | None -> []
    | Some t -> ["-timeout"; Printf.sprintf "%.2f" t;] in
  let bells =
    match bell with
    | None -> []
    | Some bell -> ["-bell"; bell]
  and cats =
    match cat with
    | None -> []
    | Some cat -> ["-cat"; cat; "-I"; Filename.dirname cat]
  and confs =
    match conf with
    | None -> []
    | Some conf -> ["-conf"; conf]
  and variants =
    List.concat (List.map (fun v -> ["-variant"; v]) variants)
  and speedchecks =
    match speedcheck with
    | None -> []
    | Some `True -> ["-speedcheck"; "true"]
    | Some `Fast -> ["-speedcheck"; "fast"]
    | Some `False -> ["-speedcheck"; "false"]
  and checkfilters =
    match checkfilter with
    | None -> []
    | Some b -> ["-checkfilter"; string_of_bool b]
  and libdirs = ["-set-libdir"; libdir]
  and exits = ["-exit"; "true"]
  in
  List.concat
    [
      libdirs; bells; cats; confs; exits; timeout; variants; speedchecks;
      checkfilters
    ]

let herd_wrapper_args ~nohash ~verbose ~check ~herd args =
  let verbose = if verbose then ["-verbose"] else [] in
  let nohash = if nohash then ["-nohash"] else [] in
  let check = match check with All -> [] | Obs -> ["-checkobs"] | Sta -> ["-checkstates"] in
  let wrapper_only_args = verbose @ nohash @ check in
  wrapper_only_args @ "--" :: herd :: args

let full_path_of exe_name = Filename.(concat (dirname Sys.argv.(0))) exe_name

(*
 * It is more convenient for mapply to put token as the first argument
 * of the forked command, as to propagate its command-line arrangement
 * to wrappers:
 *   wrapper [options and token(s)] -- [wrapped command with options].
 *)

let mapply_args ?(litmuses=[]) ?(exits=true) ?(result=false) ~j ~com args =
  let result = if result then ["-result"] else [] in
  let exit = if exits then ["-exit"; "true"] else [] in
  result @ exit
  @ "-j" :: string_of_int j :: "-token-position" :: "first":: litmuses
  @ "--" :: com :: args

let mapply_herd_wrapper_args ?(verbose=false) ?(nohash=false) ~litmuses ~j
    ~check ~exits ~wrapper ~herd args
=
  let args = herd_wrapper_args ~nohash ~verbose ~check ~herd args in
  mapply_args ~exits ~litmuses ~j ~com:wrapper args

let mapply_herd_redirect_args =
  let wrapper = full_path_of "herd_redirect.exe" in
  mapply_herd_wrapper_args ~wrapper ~nohash:false ~check:All ~exits:false

let mapply_herd_test_args =
  let wrapper = full_path_of "herd_test.exe" in
  mapply_herd_wrapper_args ~wrapper ~exits:true

let mapply_herd_promote_args =
  let wrapper = full_path_of "herd_promote.exe" in
  mapply_herd_wrapper_args ~wrapper ~verbose:false ~nohash:false ~exits:true

let herd_command ~bell ~cat ~conf ~variants ~libdir herd ?j ?timeout
    ?speedcheck ?checkfilter litmuses =
  let args =
    herd_args ~bell ~cat ~conf ~variants ~libdir ~timeout ~speedcheck
      ~checkfilter
  in
  match j with
  | None ->
     Command.command herd (args @ litmuses)
  | Some j ->
     let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
     let args = mapply_args ~litmuses ~j ~com:herd args in
     Command.command mapply args

let check_tags s =
  try
    let i = String.index s ' ' in
    let q = String.sub s 0 i in
    match q with
    | "Observation"
    | "Time"
      -> true
    | _ -> false
  with Not_found -> false

let check line = if check_tags line then prerr_endline line

let ( let+ ) r f = Result.map f r

let run_herd_batch ?(verbose=false) ~herd ~args litmuses =
  (*
   * Record stdout and stderr to two sources if we need
   * to reason about them separately.
   *)
  let lines = ref [] in
  let err_lines = ref [] in
  let read_line =
    if verbose then
      fun line -> check line; lines := line :: !lines
    else
      fun line -> lines := line :: !lines in
  let read_err_line line = err_lines := line :: !err_lines in
  let stdin = Internal.Base.Iter.of_list litmuses in
  let+ status =
    Command.NonBlock.run_status
      ~stdin ~stdout:read_line ~stderr:read_err_line herd args in
  status, List.rev !lines, List.rev !err_lines

let run_herd_one ?verbose ~herd ~args litmus =
  let+ status, stdout, stderr = run_herd_batch ?verbose ~herd ~args [litmus] in
  {
    litmus ;
    status ;
    stdout = without_unstable_lines stdout ;
    stderr ;
  }

let do_run_herd_args verbose herd args ?j litmuses =
  let herd, args =
    match j with
    | None -> herd, args
    | Some j ->
       let j = max 2 j in
       let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
       mapply, mapply_args ~j ~com:herd args
  in
  let+ status, stdout, stderr = run_herd_batch ~verbose ~herd ~args litmuses in
  (status, without_unstable_lines stdout, stderr)

let run_herd_args ?(verbose=false) herd args litmus =
  do_run_herd_args verbose herd args [litmus]

let run_herd ?(verbose=false) ~bell ~cat ~conf ~variants ~libdir herd ?j
    ?timeout ?speedcheck ?checkfilter litmuses =
  let args =
    herd_args ~bell ~cat ~conf ~variants ~libdir ~timeout ~speedcheck
      ~checkfilter
  in
  do_run_herd_args verbose herd args ?j litmuses

let run_herd_concurrent ?verbose ~bell ~cat ~conf ~variants ~libdir herd ~j litmuses =
  let args =
    herd_args ~bell:bell ~cat:cat ~conf:conf ~variants:variants ~libdir:libdir
      ~timeout:None ~checkfilter:None ~speedcheck:None
  in
  let litmuses = Internal.Base.Iter.of_list litmuses in
  let j = max 2 j in
  let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
  let args = mapply_herd_redirect_args ?verbose ~j ~herd ~litmuses:[] args in
  Command.NonBlock.run_status ~stdin:litmuses mapply args

let run_herd_parallel ?(verbose=false) ~herd ~args ~j litmuses =
  (* mapply assigns task IDs after expanding @ files. *)
  let litmuses = List.concat_map Index.of_file litmuses in
  let mapply = Filename.concat (Filename.dirname herd) "mapply7" in
  let args = mapply_args ~exits:false ~result:true ~j ~com:herd args in
  let stdin = Internal.Base.Iter.of_list litmuses in
  let litmuses = Array.of_list litmuses in
  let results = Array.make (Array.length litmuses) None in
  let record_result HerdResult.{id; status; stdout; stderr} =
    if id < 0 || id >= Array.length results then
      Error (Printf.sprintf "Unexpected mapply task ID %d" id)
    else if results.(id) <> None then
      Error (Printf.sprintf "Duplicate mapply result for task ID %d" id)
    else begin
      if verbose then List.iter check stdout ;
      results.(id) <- Some {
        litmus=litmuses.(id) ;
        status ;
        stdout=without_unstable_lines stdout ;
        stderr ;
      } ;
      Ok ()
    end
  in
  let with_lines stdout = Command.NonBlock.run ~stdin ~stdout mapply args in
  let ( let* ) = Result.bind in
  let* () = HerdResult.read ~with_lines ~on_frame:record_result in
  let missing id =
    HerdResult.Frame_error
      (Printf.sprintf "Missing mapply result for task ID %d" id)
  in
  let rec collect id acc =
    if id = Array.length results then Ok (List.rev acc)
    else match results.(id) with
      | Some result -> collect (id + 1) (result :: acc)
      | None -> Error (missing id)
  in
  collect 0 []

type run_error =
  | Expected_missing
  | Expected_fail_missing
  | Stdout_missing
  | Stdout_mismatch
  | Stderr_mismatch 
  | Stderr_not_expected of string list (** stderr *)
  | Timed_out
  | Unknown_exit_code of int * bool * bool
      (** exit code, stdout present, stderr present *)
  | Command_error of Command.error

let pp_run_error = function
  | Expected_missing -> "Expected file was missing"
  | Expected_fail_missing -> "Expected_failure file was missing"
  | Stdout_missing -> "Stdout was missing"
  | Stdout_mismatch -> "Stdout did not match Expected file"
  | Stderr_mismatch -> "Stderr did not match Expected_failure file"
  | Stderr_not_expected _ -> "Stderr found, but not expected"
  | Timed_out -> "Timed out"
  | Unknown_exit_code (ec, stdout, stderr) ->
      Printf.sprintf "Unknown exit code: %i; stdout: %b; stderr: %b"
        ec stdout stderr
  | Command_error err ->
      Printf.sprintf "Command error: %s" (Command.string_of_error err)

let read_some_file _litmus ~error name =
  Option.to_result ~none:error name |> Fun.flip Result.bind (fun name ->
    try Ok (Filesystem.read_file name Channel.read_lines)
    with _ ->
      Error error
  )

let do_check_output
    check nohash litmus expected expected_failure expected_warn t =
  let expected = Some expected in
  let check_f f reason ~expected actual =
    if f actual expected then Error reason else Ok ()
  in
  let check_stdout ~expected actual =
    check_f (checklog litmus check nohash) Stdout_mismatch ~expected actual
  in
  let check_stderr ~expected actual =
    check_f (checkerrlog check nohash) Stderr_mismatch ~expected actual
  in

  let ( let* ) = Result.bind in
  match t with
    | 0,[],[] -> Ok () (* Can occur in case of controlled timeout *)
    | ec, _, _ when ec = 128 + 26 -> (* Timeout with SIGVTALRM *)
        Error Timed_out
    | _,[],[] ->
        Error Stdout_missing
    | 0,(_::_ as stdout), [] -> (* Herd finished without errors - normal *)
        let* expected_output =
          read_some_file ~error:Expected_missing litmus expected
        in
        check_stdout ~expected:expected_output stdout
    | r,[], (_::_ as stderr) when r <> 0 -> (* Herd finished with errors - check expected failure *)
       let* expected_failure_output =
         read_some_file ~error:Expected_fail_missing litmus expected_failure
       in
       check_stderr ~expected:expected_failure_output stderr
    | 0,(_::_ as stdout),(_::_ as stderr) -> (* Herd returned both output and errors *)
        let* expected_output =
          read_some_file ~error:Expected_missing litmus expected
        in
        let* () = check_stdout ~expected:expected_output stdout in
        let* expected_warn = 
          read_some_file ~error:(Stderr_not_expected stderr) litmus expected_warn
        in
        check_stderr ~expected:expected_warn stderr
    | r,stdout,stderr ->
       let some f =
         match f with
         | [] -> "no"
         | _::_ -> "some" in
       Printf.printf
         "Failed %s : unexpected exit code %i, %s output %s error.\n"
         litmus r (some stdout) (some stderr) ;
       if _dbg then begin
         let display tag = function
           | [] -> ()
           | _::_ as lines ->
             Printf.printf "** %s %%\n" tag ;
             List.iter print_endline lines in
         display "stdout" stdout ;
         display "stderr" stderr
       end ;
       Error (Unknown_exit_code (r, stdout <> [], stderr <> []))

let read_output_files litmus =
  let o = read_file (outname litmus)
  and e = read_file (errname litmus) in
  o,e

let output_matches_expected ?(check=All) ?(nohash=false) litmus expected =
  let o,e = read_output_files litmus in
  do_check_output check nohash litmus expected None None (0,o,e)
  |> Result.is_ok

let do_herd_output_matches_expected
    (check:check) nohash
    do_run litmus expected expected_failure expected_warn =
  let error_of_command_error e = Command_error e in
  let check_output =
    do_check_output check nohash litmus expected expected_failure expected_warn
  in
  do_run litmus
  |> Result.map_error error_of_command_error
  |> Fun.flip Result.bind check_output

let herd_output_matches_expected
    ?(verbose=false) ?(check=All) ?(nohash=false)
    ~bell ~cat ~conf ~variants ~libdir
    herd litmus expected expected_failure expected_warn =
  do_herd_output_matches_expected
    check nohash
    (fun litmus ->
       run_herd
        ~verbose:verbose
        ~bell:bell ~cat:cat ~conf:conf
        ~variants:variants ~libdir:libdir herd [litmus])
    litmus expected expected_failure expected_warn

let herd_args_output_matches_expected
    ?(verbose=false) ?(check=All) ?(nohash=false)
    herd args  litmus expected expected_failure expected_warn =
  do_herd_output_matches_expected
    check nohash
    (run_herd_args ~verbose:verbose herd args)
    litmus expected expected_failure expected_warn

let is_litmus path = Filename.check_suffix path ".litmus"
let is_expected path = Filename.check_suffix path ".litmus.expected"

let expected_of_litmus litmus = litmus ^ ".expected"
let litmus_of_expected expected = Filename.chop_suffix expected ".expected"

let expected_failure_of_litmus litmus = litmus ^ ".expected-failure"
let litmus_of_expected_failure expected = Filename.chop_suffix expected ".expected-failure"

let expected_warn_of_litmus litmus = litmus ^ ".expected-warn"

let remove_if_exists path =
  if Sys.file_exists path then
    Sys.remove path

let write_file path lines =
  Filesystem.write_file path (fun o -> Channel.write_lines o lines)


let promote litmus t =
  let expected = expected_of_litmus litmus in
  let expected_failure = expected_failure_of_litmus litmus in
  match t with
  | 0, [], [] ->
     Printf.printf "Failed %s : Returned neither stdout nor stderr\n" litmus ;
     false

  | 0, out, [] ->
     remove_if_exists expected_failure ;
     write_file expected out ;
     true

  | r, [], err when r <> 0 ->
     remove_if_exists expected ;
     write_file expected_failure err ;
     true

  | 0, out, err ->
     write_file expected out ;
     let expected_warn = expected_warn_of_litmus litmus in
     write_file expected_warn err ;
     true

  | r, _, _  ->
     Printf.printf "Failed %s : unexpected exit code %i\n" litmus r ;
     false

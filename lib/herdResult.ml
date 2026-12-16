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

type 'error read_error =
  | Source_error of 'error
  | Frame_error of string
  | Callback_exception of exn

type 'error state =
  | Header
  | Stdout of {
      id : int ;
      status : int ;
      stdout_unread : int ;
      stderr_unread : int ;
      stdout_rev : string list ;
    }
  | Stderr of {
      id : int ;
      status : int ;
      remaining_stderr : int ;
      stdout_rev : string list ;
      stderr_rev : string list ;
    }
  | Finished of t
  | Failed of 'error read_error

type 'error automaton = {
  initial : 'error state ;
  transition : string -> 'error state -> 'error state ;
  final : 'error state -> (unit, 'error read_error) result ;
}

let frame id status stdout_rev stderr_rev =
  Finished {id; status; stdout = List.rev stdout_rev; stderr = List.rev stderr_rev}

let read_header line =
  match Scanf.ksscanf line (fun _ _ -> None) "%d %d %d %d%!"
          (fun i s o e -> Some (i,s,o,e)) with
  | None ->
      Failed (Frame_error ("Invalid mapply result header: " ^ line))
  | Some (id, status, stdout_count, stderr_count) ->
      if stdout_count < 0 || stderr_count < 0 then
        Failed (Frame_error ("Invalid mapply result line counts: " ^ line))
      else if stdout_count > 0 then
        Stdout {
          id ; status ; stdout_unread = stdout_count ;
          stderr_unread = stderr_count ; stdout_rev = [] ;
        }
      else if stderr_count > 0 then
        Stderr {
          id ; status ; remaining_stderr = stderr_count ;
          stdout_rev = [] ; stderr_rev = [] ;
        }
      else
        frame id status [] []

let transition line = function
  | Header -> read_header line
  | Stdout state ->
      let stdout_rev = line :: state.stdout_rev in
      if state.stdout_unread > 1 then
        Stdout {
          state with stdout_unread = state.stdout_unread - 1 ; stdout_rev ;
        }
      else if state.stderr_unread > 0 then
        Stderr {
          id = state.id ; status = state.status ;
          remaining_stderr = state.stderr_unread ; stdout_rev ; stderr_rev = [] ;
        }
      else
        frame state.id state.status stdout_rev []
  | Stderr state ->
      let stderr_rev = line :: state.stderr_rev in
      if state.remaining_stderr > 1 then
        Stderr {
          state with remaining_stderr = state.remaining_stderr - 1 ; stderr_rev ;
        }
      else
        frame state.id state.status state.stdout_rev stderr_rev
  | (Finished _ | Failed _) as state -> state

let final = function
  | Header | Finished _ -> Ok ()
  | Failed err -> Error err
  | Stdout {id; _} | Stderr {id; _} ->
      Error (Frame_error (Printf.sprintf "Incomplete mapply result for task ID %d" id))

let automaton = {initial = Header; transition; final}

let read ~with_lines ~on_frame =
  let state = ref automaton.initial in
  let read_line line =
    state :=
      match automaton.transition line !state with
      | Finished frame ->
          begin match on_frame frame with
          | Ok () -> automaton.initial
          | Error message -> Failed (Frame_error message)
          | exception exn -> Failed (Callback_exception exn)
          end
      | next -> next
  in
  match with_lines read_line with
  | Ok () -> automaton.final !state
  | Error err -> Error (Source_error err)
  | exception exn -> Error (Callback_exception exn)

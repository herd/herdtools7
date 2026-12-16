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
module Misc = Base.Misc

open Printf

module TokenPosition = struct

  type t = First | Last

  let tags = [ "first"; "last"; ]

  let parse s =
    match String.lowercase_ascii s with
    | "first" -> Some First
    | "last" -> Some Last
    | _ -> None

  let pp = function
    | First -> "first"
    | Last -> "last"

  let quote_command tokpos com args =
    let com = Filename.quote com
    and args = List.map Filename.quote args in
    match tokpos with
    | First ->
        fun name ->
          String.concat " " (com :: Filename.quote name :: args)
    | Last ->
        let com =  String.concat " " (com::args) in
        fun name -> com ^ " " ^ Filename.quote name

end
(* Task engine *)

module type TArg = sig
  val com : string
  val comargs : string list
  val verbose : int
  val tokpos : TokenPosition.t
  val result : bool
end

module Task(A:TArg) = struct
  let stdout_chan = stdout
  open Unix
  module W = Warn.Make(A)

  let quote_command =
    TokenPosition.quote_command A.tokpos A.com A.comargs

  let update_exit_status,get_exit_status =
    let exit_status = ref 0 in
    (fun n -> if n <> 0 && !exit_status = 0 then exit_status := n),
    (fun () -> !exit_status)

  type task = {
    slot : int ; (** One-based worker number shown in verbose logs. *)
    id : int ; (** Zero-based task ID used to match the result to its input. *)
    chan : in_channel ;
    buff : Buffer.t ;
    stderr : (in_channel * Buffer.t) option ;
    close : unit -> process_status ;
    mutable open_streams : int ;
  }

  let popen slot id name =
    let com = quote_command name in
    if A.verbose > 2 then eprintf "Starting: '%s' on %02i\n" com slot ;
    let chan, stderr, close, open_streams =
      if A.result then (
        let out, input, err = Unix.open_process_full com (Unix.environment ()) in
        let close () = close_process_full (out,input,err) in
        close_out input ;
        set_nonblock (descr_of_in_channel err) ;
        (out, Some (err, Buffer.create 128), close, 2))
      else
        let out = Unix.open_process_in com in
        let close () = close_process_in out in
        (out, None, close, 1)
      in
    set_nonblock (descr_of_in_channel chan) ;
    let buff = Buffer.create 128 in
    { slot; id; chan; buff; stderr; close; open_streams; }

  let table : (file_descr, task * Buffer.t) Hashtbl.t = Hashtbl.create 17
  let next_id = ref 0

  let get_waiting () = Hashtbl.fold (fun fd _ r -> fd::r) table []

  let start_task slot (nrun,iter as k) = match Option.map Misc.next_iter iter with
  | None -> k
  | Some None -> nrun,None
  | Some (Some (name,iter)) ->
      let task = popen slot !next_id name in
      incr next_id ;
      let register chan buff =
        Hashtbl.add table (descr_of_in_channel chan) (task, buff) in
      register task.chan task.buff ;
      Option.iter (fun (chan,buff) -> register chan buff) task.stderr ;
      if A.verbose > 1 then eprintf "Start %02i\n%!" slot ;
      nrun+1,Some iter

  let sz = 1024

  let warn_status st =
    Warn.warn_always "task ended with %s"
      (match st with
      | WEXITED i -> sprintf "exit %i" i
      | WSIGNALED i -> sprintf "signaled %i" i
      | WSTOPPED i -> sprintf "stopped %i" i)

  let lines_of_buffer buff = LexSplit.lines (Buffer.contents buff)

  let to_buff fd t dest =
    let buff = Bytes.create sz in
    let rec to_rec () =
      try
        if A.verbose > 2 then eprintf "Read %02i\n%!" t.slot ;
        let nread = read fd buff 0 sz in
        if A.verbose > 1 then eprintf "Got %i from %02i\n%!" nread t.slot ;
        match nread with
        | 0 -> true
        | n ->
            Buffer.add_string dest (Bytes.sub_string buff 0 n) ;
            to_rec ()
      with
      | Unix_error ((EWOULDBLOCK|EAGAIN),_,_) -> false
      | e -> raise e in
    to_rec ()

  let status_to_exit_code = function
  | WEXITED n -> n
  | st -> warn_status st ; 1

  let process_task (nrun,files as k) fd =
    let task, dest =
      try Hashtbl.find table fd
      with Not_found -> assert false in
    let is_over = to_buff fd task dest in
    if is_over then begin
      if A.verbose > 1 then eprintf "Over %02i\n%!" task.slot ;
      Hashtbl.remove table fd ;
      task.open_streams <- task.open_streams - 1 ;
      if task.open_streams > 0 then k
      else begin
        let status = task.close () in
        begin match task.stderr, status with
        | Some (_,stderr), status ->
            let status = status_to_exit_code status in 
            update_exit_status status ;
            let result = {
              HerdResult.id=task.id ;
              status ;
              stdout=lines_of_buffer task.buff ;
              stderr=lines_of_buffer stderr ;
            } in
            HerdResult.write stdout_chan result
        | None, WEXITED n ->
            update_exit_status n ;
            Buffer.output_buffer stdout_chan task.buff ;
            flush stdout_chan
        | None, st ->
            warn_status st
        end ;
        start_task task.slot (nrun-1,files)
      end
    end else begin
      if A.verbose > 2 then eprintf "Again %02i\n%!" task.slot ;
      k
    end

  let ppok ok =
     List.iter
      (fun fd ->
        let {slot;_}, _ =
          try Hashtbl.find table fd
          with Not_found -> assert false in
        eprintf " %02i" slot)
      ok ;
    eprintf "\n%!"

  let rec loop (nrun,_ as k) =
    if nrun > 0 then begin
      let fds = get_waiting () in
      assert (fds <> []) ;
      let ok,_,_ = select fds [] [] (-1.0) in
      if A.verbose > 0 then begin match ok with
      | []|[_] ->
          if A.verbose > 1 then begin
            eprintf "Select" ;
            ppok ok
          end
      | _ ->
          eprintf "Multiple select:" ;
          ppok ok
      end ;
      let k = List.fold_left process_task k ok in
      loop k
    end

  let run j names =
    let names = match names with
    | [] -> Misc.fold_stdin Misc.cons []
    | _::_ -> names in
    (* Both input paths accumulate names in reverse order. Result IDs follow
       input order. *)
    let names = if A.result then List.rev names else names in
    let names = Misc.mk_iter names in
    let rec start_rec k = function
      | 0 -> k
      | j -> start_rec (start_task j k) (j-1) in
    loop (start_rec (0,Some names) j)

end


let tokens = ref []
let com = ref "echo"
let verbose = ref 0
let j = ref 1
let tokpos = ref TokenPosition.Last
let do_exit = ref false
let result = ref false
let comargs = ref []

let usage = String.concat "\n" [
  Printf.sprintf "Usage: %s [options] [<token> ...] [-- <command> [<argument> ...]]"
    (Filename.basename Sys.argv.(0)) ;
  "" ;
  "Apply a command to every non-option token on the command-line. If none are" ;
  "provided, tokens are read from stdin. Tokens that start with `@` are" ;
  "interpreted as filepaths, and the lines of the file are read as tokens." ;
  "If no command is given, echo is used" ;
  "" ;
  "Options:" ;
]

let parse_args () =
  Arg.parse
    (LibOpts.parse_verbose verbose
    @ ["-j", Arg.Int (fun i -> j := i),"<n> manage <n> simultaneous jobs" ;
     begin let module P = ParseTag.Make(TokenPosition) in
       P.parse "-token-position" tokpos
       "token argument position in forked command invokation"
     end ;
     "-exit",
     Arg.Bool (fun b -> do_exit := b),
     Printf.sprintf "replicate (first) non-zero exit status, default %b"
       !do_exit;
     "-result", Arg.Set result,
     "emit per-task status and captured output as structured records";
     "--", Arg.Rest_all (function
       | command :: arguments ->
           com := command ;
           comargs := arguments
       | [] -> raise (Arg.Bad "-- must be followed by a command")),
     "Separator between mapply and the command path and its arguments. "
     ^ "Any parameters on its right side will be passed as is to the command" ;
    ])
    (fun token -> tokens := token :: !tokens)
    usage

let () =
  parse_args () ;
  if !j <= 1 && not !result then begin
    let exit_status = ref 0 in
    let quote_command =
      TokenPosition.quote_command !tokpos !com !comargs in
    let do_test name =
      let com = quote_command name in
      let status = Sys.command com in
      if status <> 0 && !exit_status = 0 then exit_status := status in
    Misc.iter_argv_or_stdin do_test !tokens ;
    if !do_exit then exit !exit_status
  end else begin
    let module T =
      Task
        (struct
          let com = !com
          let comargs = !comargs
          let verbose = !verbose
          let tokpos = !tokpos
          let result = !result
        end) in
    T.run (max 1 !j) !tokens ;
    if !do_exit then T.get_exit_status () |> exit
  end

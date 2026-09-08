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

type path = string

type stdout_lines = string list
type stderr_lines = string list

type run_result = {
  litmus : path ;
  status : int ;
  stdout : stdout_lines ;
  stderr : stderr_lines ;
}

(** Type for speedcheck argument *)
type speedcheck = [`True | `False | `Fast]

(** Type of comparison for stdout logs *)
type check =
  | All (** Complete, except non stable item such as time *)
  | Obs (** Observation, _i.e._ Newver/Sometimes/Always *)
  | Sta (** Final states *)

val pp_check : check -> string

(** Format herd command-line options as a list *)
val herd_args :
  bell        : path option ->
  cat         : path option ->
  conf        : path option ->
  variants    : string list ->
  libdir      : path ->
  timeout     : float option ->
  speedcheck  : speedcheck option ->
  checkfilter : bool option ->
  string list

val mapply_herd_promote_args :
  litmuses:string list ->
  j:int ->
  check:check ->
  herd:string ->
  string list ->
  string list
(** [mapply_herd_promote_args ~litmuses ~j ~check ~herd args] returns a list of
    arguments ready to be passed to mapply. These arguments will launch
    [herd_promote.exe] with concurrency [j], running command [herd]. *)

val mapply_herd_test_args :
  ?verbose:bool ->
  ?nohash:bool ->
  litmuses:string list ->
  j:int ->
  check:check ->
  herd:string ->
  string list ->
  string list
(** [mapply_herd_test_args ~litmuses ~j ?verbose ?nohash ~check ~herd args]
    returns a list of arguments ready to be passed to mapply. These arguments
    will launch [herd_test.exe] with concurrency [j], running command [herd]. *)


val herd_command :
  bell     : path option ->
  cat      : path option ->
  conf     : path option ->
  variants : string list ->
  libdir   : path ->
  path ->
  ?j:int -> ?timeout:float -> ?speedcheck:speedcheck -> ?checkfilter:bool ->
  path list -> string
(** [herd_command ~bell ~cat ~conf ~variants ~libdir herd litmuses] formats
    a command line for running [herd] on [litmuses]. With [~j], the command
    runs the inputs through mapply. *)

(** [check_tags line] Checks that a line is a verbose diagnostic. *)
val check_tags : string -> bool

val run_herd : ?verbose : bool -> ?j : int -> herd : path -> args : string list
  -> path list -> (run_result list, Command.error HerdResult.read_error) result
(** [run_herd ~herd ~args litmuses] runs [herd] with [args] for each litmus
    and returns the results in input order. Each result includes the exit
    status, stdout with unstable lines such as timing information removed,
    and stderr. mapply runs the tests with one worker by default, or
    [max 1 j] workers when [~j] is supplied.
    With [~verbose:true], observation and timing lines are printed on
    stderr. *)

val run_herd_one : ?verbose:bool -> herd : path -> args : string list -> path
  -> (run_result, Command.error) result
(** [run_herd_one ~herd ~args litmus] runs [herd] with [args] for [litmus].
    The result and [~verbose] follow the conventions of {!run_herd}. *)

val run_herd_batch : ?verbose:bool -> herd:path -> args:string list -> path list
  -> (int * stdout_lines * stderr_lines, Command.error) result
(** [run_herd_batch ~herd ~args litmuses] sends all [litmuses] to one herd
    process and returns its exit status and unfiltered output streams.
    [~verbose] follows the conventions of {!run_herd}. *)

type expectation_error =
  | Expected_missing (** The expected file for the litmus test is missing *)
  | Expected_fail_missing
      (** The expected failure file for the litmus test is missing *)
  | Stdout_missing (** Herd didn't produce contents in stdout *)
  | Stdout_mismatch (** The expected file contents and stdout were different *)
  | Stderr_mismatch
      (** The expected failure file contents and stderr were different *)
  | Stderr_not_expected of string list
      (** Stdout was present, but not expected *)
  | Timed_out (** Herd timed out *)
  | Unknown_exit_code of int * bool * bool
      (** Herd exited with an unknown exit code. Shows presence of stdout and stderr *)
  | Command_error of Command.error
      (** THere's was an error when running herd, see [Command.error] for more information *)

val pp_expectation_error : expectation_error -> string

val output_matches_expected :
  ?check:check -> ?nohash:bool -> run_result -> path -> path option ->
  path option -> (unit, expectation_error) result
(** [output_matches_expected result expected expected_failure expected_warn]
    compares stdout with [expected]. It uses [expected_failure] for stderr
    from a failed run that produced no stdout, and [expected_warn] for
    warnings accompanying successful output.

    [check] selects which parts of the output to compare. With
    [~nohash:true], hashes are skipped. The function returns [Ok ()] when
    the expectations match, or an [expectation_error] otherwise. *)

(** [is_litmus filename] returns whether the [filename] is a .litmus file. *)
val is_litmus : path -> bool

(** [is_expected filename] returns whether [filename] is a .litmus.expected file. *)
val is_expected : path -> bool

(** [expected_of_litmus filename] returns the .litmus.expected name for a given .litmus [filename]. *)
val expected_of_litmus : path -> path

(** [litmus_of_expected filename] returns the .litmus name for a given .litmus.expected [filename]. *)
val litmus_of_expected : path -> path

(** [expected_failure_of_litmus filename] returns the .litmus.expected-failure name for a given .litmus [filename]. *)
val expected_failure_of_litmus : path -> path

(** [litmus_of_expected_failure filename] returns the .litmus name for a given .litmus.expected-failure [filename]. *)
val litmus_of_expected_failure : path -> path

(** [expected_warn_of_litmus filename] returns the .litmus.expected-warn name for a given .litmus [filename]. *)
val expected_warn_of_litmus : path -> path

val promote : run_result -> bool
(** [promote result] promote [result] as the reference for the litmus test it
    contains. If anything is wrong, return [false]. *)

(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2025 Arm Limited and/or its affiliates                         *)
(* <open-source-office@arm.com>                                             *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

(* Create a set of relaxations for diy using a cat file *)

module SourceCache = TxtLoc.Extract ()

let rec pp_source_exp fmt exp =
  let loc = ASTUtils.exp2loc exp in
  if loc.TxtLoc.loc_ghost then
    match exp with
    | AST.Op (_, op, items) ->
        let separator = match op with
          | AST.Seq -> "; " | AST.Inter -> " & " | AST.Union -> " | "
          | _ -> assert false in
        let pp_item fmt item = match item with
          | AST.Op _ -> Format.fprintf fmt "(%a)" pp_source_exp item
          | _ -> pp_source_exp fmt item in
        Format.pp_print_list
          ~pp_sep:(fun fmt () -> Format.pp_print_string fmt separator)
          pp_item fmt items
    | AST.Op1 (_, AST.ToId, item) -> Format.fprintf fmt "[%a]" pp_source_exp item
    | _ -> assert false
  else
  let source = SourceCache.extract (ASTUtils.exp2loc exp) in
  source
  |> String.split_on_char '\n'
  |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> String.concat " "
  |> Format.pp_print_string fmt

module Opts = struct
  type t = {
    log_level : Logs.level;
    lets_to_print : string list;
    variants : string list;
    unroll : int;
    libdir : string option;
    dump : StringSet.t;
    log : (string * Logs.level option) list;
    conf : bool;
    modes : Translation.mode list option;
    prune : Translation.prune list;
  }

  let valid_dump_opts = [ "tree"; "origin" ]

  let parse_dump_opt (opts : StringSet.t) (s : string) : StringSet.t =
    if List.mem s valid_dump_opts then StringSet.add s opts
    else raise (Arg.Bad "Wrong value for --dump")

  let should_dump_tree (o : t) : bool = StringSet.mem "tree" o.dump
  let should_dump_origin (o : t) : bool = StringSet.mem "origin" o.dump

  let parse_log_opt : string -> string * Logs.level option =
    let level_of_string s : Logs.level option =
      match String.lowercase_ascii s with
      | "debug" -> Some Logs.Debug
      | "info" -> Some Logs.Info
      | "warn" | "warning" -> Some Logs.Warning
      | "error" -> Some Logs.Error
      | "none" -> None
      | _ ->
          let err = Format.sprintf "-log: unrecognized level `%s`" s in
          raise (Arg.Bad err)
    in
    fun source ->
      match String.split_on_char ':' (String.trim source) with
      | [ src ] ->
          let src = String.trim src in
          (src, Some Logs.Info)
      | [ src; lvl ] ->
          let src = String.trim src in
          let lvl = String.trim lvl in
          (src, level_of_string lvl)
      | _ -> raise (Arg.Bad "Wrong value for --log")

  let parse () : t * string =
    let log_level = ref Logs.Error in
    let lets_to_print = ref [] in
    let variants = ref [] in
    let unroll = ref 1 in
    let file_paths = ref [] in
    let add_file_path fp = file_paths := !file_paths @ [ fp ] in
    let libdir = ref None in
    let dump = ref StringSet.empty in
    let log = ref [] in
    let conf = ref false in
    let modes = ref None in
    let prune = ref [] in
    let valid_srcs = Logs.Src.list () |> List.map Logs.Src.name in
    let log_opt_msg =
      Format.sprintf "<%s>  Fine-grained logging control for specific modules."
        (String.concat "|" valid_srcs)
    in
    let opts =
      [
        ("-v", Arg.Unit (fun () -> log_level := Logs.Info), "  Be verbose.");
        ( "--let",
          Arg.String (fun s -> lets_to_print := !lets_to_print @ [ s ]),
          "<str>  Print out selected let statements." );
        ( "--variant",
          Arg.String (fun s -> variants := !variants @ [ s ]),
          "<str>  Enable variant. Can be set multiple times." );
        ( "--unroll",
          Arg.Int (fun i -> unroll := i),
          "<n>  Specify how many times reflexive and transitive closure \
           operators should be unrolled. Default = 1." );
        ( "--set-libdir",
          Arg.String (fun s -> libdir := Some s),
          "<path>  Set location of libdir to <path>." );
        ( "--dump",
          Arg.String (fun s -> dump := parse_dump_opt !dump s),
          Format.sprintf "<%s>  Dump info on parsed model."
            (String.concat "|" valid_dump_opts) );
        ( "--log",
          Arg.String (fun s -> log := parse_log_opt s :: !log),
          log_opt_msg );
        ( "--conf",
          Arg.Unit (fun () -> conf := true),
          " Causes the tool to print its output in diy7 configuration file \
           format." );
        ( "-prune",
          Arg.Symbol
            ( [
                "all";
                "amo_all";
                "amo_m";
                "communication";
                "communication_state";
                "dpctrl";
                "dsb-ob";
                "pos_w";
              ],
              function
              | "all" -> prune := Translation.prune_all
              | "amo_all" -> prune := Translation.Amo_all :: !prune
              | "amo_m" -> prune := Translation.Amo_m :: !prune
              | "communication" -> prune := Translation.Communication :: !prune
              | "communication_state" ->
                  prune := Translation.Communication_state :: !prune
              | "dpctrl" -> prune := Translation.Dpctrl :: !prune
              | "dsb-ob" -> prune := Translation.Dsb_ob :: !prune
              | "pos_w" -> prune := Translation.Pos_w :: !prune
              | _ -> assert false ),
          "  Enable the selected relaxation pruning pass." );
        ( "-mode",
          Arg.Symbol
            ( [ "memtag"; "vmsa"; "ifetch" ],
              fun mode ->
                let mode = match mode with
                  | "memtag" -> Translation.Memtag
                  | "vmsa" -> Translation.Vmsa
                  | "ifetch" -> Translation.Ifetch
                  | _ -> assert false in
                modes := Some (mode :: Option.value ~default:[] !modes) ),
          "  Enable the selected event translation mode. Can be set \
           multiple times." );
      ]
    in
    let prog =
      if Array.length Sys.argv > 0 then Filename.basename Sys.argv.(0)
      else "cat2config7"
    in
    let () =
      Arg.parse opts add_file_path
        (Format.sprintf "Usage: %s [OPTIONS] FILE" prog)
    in
    let file_path =
      match !file_paths with
      | [ fp ] -> fp
      | _ -> raise (Arg.Bad "Must provide exactly one input file")
    in
    let opts =
      {
        log_level = !log_level;
        lets_to_print = !lets_to_print;
        variants = !variants;
        unroll = !unroll;
        libdir = !libdir;
        dump = !dump;
        log = !log;
        conf = !conf;
        modes = !modes;
        prune = !prune;
      }
    in
    (opts, file_path)
end

module Make_parser (O : sig
  val debug : bool
  val libdir : string option
end) =
struct
  module ML = MyLib.Make (struct
    let includes = []
    let env = Some "HERDLIB"

    let libdir =
      match O.libdir with
      | Some libdir -> libdir
      | None -> Filename.concat Version.libdir "herd"

    let debug = O.debug
  end)

  module ParserConfig = struct
    let debug = false
    let libfind = ML.find
  end

  module Parser = ParseModel.Make (ParserConfig)

  let get_includes : AST.ins list -> string list =
    List.filter_map (function
      | AST.Include (_, fname) -> Some fname
      | _ -> None)

  (* Parse a cat model by file path, recursively following included iles. *)
  let rec find_parse_deep (file_path : string) : AST.ins list =
    let _, (_, _, ast) = Parser.find_parse file_path in
    let includes = get_includes ast in
    let included_asts = List.concat_map find_parse_deep includes in
    included_asts @ ast
end

module Nf = Normalization.Make (Ir)

let extract_let_binding (ins : AST.ins) :
    (string * Normalization.binding) option =
  let open AST in
  match ins with
  | Rec (_, (_, Pvar (Some name), body) :: _, _) ->
      Some (name, { body; is_recursive = true })
  | Let (_, (_, Pvar (Some name), body) :: _) ->
      Some (name, { body; is_recursive = false })
  | _ -> None

let run ~(opts : Opts.t) (tree : AST.ins list) =
  let bindings = List.filter_map extract_let_binding tree in
  let norm_config : Normalization.config =
    { variants = opts.variants; unroll_depth = opts.unroll }
  in
  let nf_map = Nf.normalize_bindings ~config:norm_config bindings in
  let requested_bindings :
      (string * (Translation.output list * AST.exp) list) list =
    opts.lets_to_print
    |> List.filter_map (fun var ->
        match Nf.find_opt var nf_map with
        | None ->
            Logs.err (fun m -> m "Requested let binding `%s` not found.@." var);
            None
        | Some [] ->
            Logs.err (fun m -> m "Failed to evaluate let binding `%s`.@." var);
            None
        | Some nfs ->
            let resolved = Translation.resolve_predicates (List.map fst nfs) in
            let nfs =
              List.map2 (fun nf (_, ast_e) -> (nf, ast_e)) resolved nfs
            in
            (if Opts.should_dump_tree opts then
               let compressed =
                 Ir.rel_union_l (List.map fst nfs) |> Ir.compress
               in
               Format.printf "(%s)@.  %a@." var Ir.pp_rel_nf compressed);
            let translated =
              nfs
              |> List.map (fun (nf, ast_e) ->
                  let relaxs =
                    Translation.translate ~modes:opts.modes ~prune:opts.prune
                      ~binding:var nf
                  in
                  (relaxs, ast_e))
            in
            Some (var, translated))
  in
  if opts.conf then
    let open Format in
    requested_bindings
    |> List.iteri (fun i (var, relaxss) ->
        if i <> 0 then printf "@.";
        printf "### %s@." var;
        let _ =
          List.fold_left
            (fun acc (relaxs, ast_e) ->
              let print_cat_rel () =
                if Opts.should_dump_origin opts then
                  printf "## %a@." pp_source_exp ast_e
              in
              let relaxs = List.filter (fun r -> not (List.mem r acc)) relaxs in
              if relaxs <> [] then (
                print_cat_rel ();
                List.iter
                  (fun output ->
                    let option = match Translation.output_kind output with
                      | Translation.Safe -> "-safe"
                      | Translation.Relax -> "-relax" in
                    printf "%s %s@." option (Translation.pp_output output))
                  relaxs);
              acc @ relaxs)
            [] relaxss
        in
        ())
  else
    requested_bindings
    |> List.iter (fun (_, relaxss) ->
        relaxss
        |> List.iter (fun (relaxs, _) ->
            relaxs
            |> List.iter (fun relax ->
                Format.printf "%s@." (Translation.pp_output relax))))

let () =
  Logs.set_reporter (Logs.format_reporter ());
  let opts, file_path =
    try Opts.parse ()
    with Arg.Bad msg ->
      Logs.err (fun m -> m "%s" msg);
      exit 1
  in
  Logs.set_level (Some opts.log_level);
  Logs.Src.list ()
  |> List.iter (fun src ->
      let src_name = Logs.Src.name src in
      match List.assoc_opt src_name opts.log with
      | Some lvl -> Logs.Src.set_level src lvl
      | None -> ());
  let module Parser = Make_parser (struct
    let debug = false
    let libdir = opts.libdir
  end) in
  let tree = Parser.find_parse_deep file_path in
  run ~opts tree

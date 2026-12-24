(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2010-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

open Printf
open Code
open Dir

module type S = sig
  type fence
  type dp
  type edge


  (* `relax`, a sequence of edges. *)
  type relax = edge list

  val ac_fence : fence -> sd -> extr -> extr -> relax
  val bc_fence : fence -> sd -> extr -> extr -> relax

  val compare : relax -> relax -> int
  val pp_relax : relax -> string
  val pp_relax_list : relax list -> string
  val edges_of_relax_list : relax list -> edge list

  (* Parse the `input` to `Ast.t` using the input grammar *)
  val parse_ast : ((Lexing.lexbuf -> Parser.token) -> Lexing.lexbuf -> (string,string) Ast.t) -> string -> (string,string) Ast.t
  val parse_sequence_ast : ((Lexing.lexbuf -> Parser.token) -> Lexing.lexbuf -> (string,string) Ast.t) -> string list -> (string,string) Ast.t
  (* Parse the input relaxation (or relaxations sequences), and expand the wildcard
     syntax into primitive edges and annotations *)
  val parse_expand_relaxs_ast :
    ?ppo:((relax -> relax list -> relax list) -> relax list -> relax list)
        -> (string,string) Ast.t -> (string,edge) Ast.t
  val parse_expand_relaxs :
    ?ppo:((relax -> relax list -> relax list) -> relax list -> relax list)
        -> (string,string) Ast.t -> relax list
  (* Parse aliases and wildcards, returning all expanded edge sequences. *)
  val parse_edges :
    ?ppo:((relax -> relax list -> relax list) -> relax list -> relax list)
        -> string -> edge list list
  (* For callers that require one expansion without cycle validation. *)
  val parse_single_edges : string -> edge list
  (* Expand one cycle, resolving alternatives and requiring one valid result.
     The caller supplies cycle validation; singleton inputs retain their
     existing diagnostics by being returned without validation. *)
  val parse_cycle :
    ?ppo:((relax -> relax list -> relax list) -> relax list -> relax list)
        -> (edge list -> edge list) -> string list -> edge list
  val show : Config.show -> unit

  module MacroTable : sig
    val fold_wildcard :
      (string -> relax list -> 'a -> 'a) -> 'a -> 'a
    val fold_backward_compatibility :
      (string -> relax list -> 'a -> 'a) -> 'a -> 'a
  end

  (* Remove invalid relax from the list *)
  val remove_invalid_relaxes : relax list -> relax list

(* Sets *)
  module Set : MySet.S with type elt = relax
  val pp_set : out_channel -> Set.t -> unit

  (* All fences present *)
  val all_fences : Set.t -> fence list

  (* All cumulative fences present *)
  val all_cumul_fences : Set.t -> fence list

  (* Presence of cumulativity relaxations in a set *)
  val cumul_in : Set.t -> bool

  (* Remove cumulativity relaxations from set *)
  val remove_cumul : Set.t -> Set.t

  (* Expand cumulativity relaxations in set *)
  val expand_cumul : Set.t -> Set.t

  module SetSet : MySet.S with type elt = Set.t
  val pp_set_set : out_channel -> SetSet.t -> unit

  (* Apply expand cumul to all sets in a set of sets *)
  val expand_cumuls : SetSet.t -> SetSet.t

(* Map *)
  module Map : Map.S with type key = relax

(* From edge cycle to relax cycle *)
  val relaxs_of : Set.t -> edge list -> SetSet.t

(* Sequence (po) relaxations *)
  val compact_sequence : relax -> relax -> Set.t
end

module Make
    (F:Fence.S)
    (E:Edge.S with type fence = F.fence and type dp = F.dp) : S
with type fence = E.fence
and type dp = E.dp
and type edge = E.edge
      = struct
        type fence = E.fence
        type dp = E.dp
        type edge = E.edge

        type relax = edge list

        let edges_of_relax_list = List.flatten

        let compare r1 r2 =
          List.compare E.compare r1 r2

(* Pretty print, macros are filtered and printed specially *)
        let pp_relax r =
          let open E in
          match r with
          | [e] -> E.pp_edge e
          | es ->
              sprintf "[%s]" (String.concat "," (List.map pp_edge es))

        let pp_relax_list lr = String.concat " " (List.map pp_relax lr)

(* Cumulativity macros *)
        let rf = E.plain_edge (E.Communication (Code.Rf,Ext))
        and fenced f sl d1 d2 = E.plain_edge (E.Fenced (f,sl,d1,d2))
        let ac_fence f sl d1 d2 = [rf; fenced f sl d1 d2]
        let bc_fence f sl d1 d2 = [fenced f sl d1 d2; rf]

(***********)
(* Parsing *)
(***********)

(*
  Same idea as for edges: pretty print all relaxations
  so as to build a table of recognized relaxations.
 *)

(*************************************************************)
(* Expansion of irrelevant direction specifications in edges *)
(*************************************************************)

(* Expand relax macros *)
        let er e = [E.plain_edge e]

        let parse_ast parser_grammar s =
          try
            Lexing.from_string s
            |> LexUtil.parse parser_grammar
          with
          | Parser.Error ->
              Warn.user_error "Bad relax syntax: %s" s

        let parse_sequence_ast parser_grammar segments =
          Ast.Seq (List.map (parse_ast parser_grammar) segments)

        module MacroTable = struct
          (* wildcard syntax, where one name can unfold to multiple choices *)
          let wildcard = Hashtbl.create 3000
          (* legacy syntax *)
          let legacy_syntax = Hashtbl.create 3000

          let add_to bucket name choices =
            Hashtbl.add bucket name choices

          let add_wildcard = add_to wildcard
          let add_legacy_syntax = add_to legacy_syntax

          let find_opt name = match Hashtbl.find_opt wildcard name with
          | Some _ as r -> r
          | None -> Hashtbl.find_opt legacy_syntax name

          let fold_wildcard f k = Hashtbl.fold f wildcard k
          let fold_backward_compatibility f k =
            Hashtbl.fold f legacy_syntax k

          let abc_fence f sl d1 d2 = [rf; fenced f sl d1 d2; rf]

          (* Add one wildcard fence cumulativity alias.  `None` means "any"
             for the corresponding location or direction component. *)
          let add_fence_cumulativity_alias_macro tag make_relax fe sd d1 d2 =
            let name =
              sprintf "%s%s%s%s%s"
                tag (F.pp_fence fe)
                (pp_sd_macro sd) (pp_dir_macro d1) (pp_dir_macro d2) in
            let choices =
              expand_dir_macro d1
                (fun d1 ->
                  expand_dir_macro d2
                    (fun d2 ->
                      expand_sd_macro sd
                        (fun sd k -> make_relax fe sd (Dir d1) (Dir d2)::k)))
                [] in
            add_legacy_syntax name choices

          (* Add one concrete dependency BC-cumulativity alias, for example
             `BCDpDatadW = [DpDatadW,Rfe]`.  These aliases always target writes. *)
          let add_bc_dp_cumulativity_alias dp sd =
            let name = sprintf "BCDp%s%sW" (F.pp_dp dp) (pp_sd sd)
            and edge = E.plain_edge (E.Dp (dp,sd,Dir W)) in
            add_legacy_syntax name [[edge; rf]]

          (* Add the wildcard-location dependency BC-cumulativity alias, for
             example `BCDpData*W = [DpDatasW,Rfe] [DpDatadW,Rfe]`.  These aliases
             always target writes. *)
          let add_bc_dp_cumulativity_alias_macro dp =
            let choices =
              expand_sd_macro None
                (fun sd k -> [E.plain_edge (E.Dp (dp,sd,Dir W)); rf]::k)
                [] in
            add_legacy_syntax (sprintf "BCDp%s*W" (F.pp_dp dp)) choices

          (* Add concrete fence cumulativity aliases for one fence. *)
          let add_fence_cumulativity_aliases fe =
            (* Add one concrete fence cumulativity alias, for example
               `ACDMB.SYdRW = [Rfe,DMB.SYdRW]`. *)
            let add_fence_cumulativity_alias tag make_relax fe sd d1 d2 =
              let name =
                sprintf "%s%s%s%s%s"
                  tag (F.pp_fence fe) (pp_sd sd) (Dir.pp_dirn d1) (Dir.pp_dirn d2) in
              add_legacy_syntax name [make_relax fe sd (Dir d1) (Dir d2)] in
            fold_sd
              (fun sd () ->
                add_fence_cumulativity_alias "ABC" abc_fence fe sd R W ;
                expand_dir_macro None
                  (fun d () ->
                    add_fence_cumulativity_alias "AC" ac_fence fe sd R d ;
                    add_fence_cumulativity_alias "BC" bc_fence fe sd d W)
                  ())
              ()

          (* Add fence cumulativity wildcards.  This covers both concrete
             Same/Diff locations, for example `ABCDMB.SYd**`, and wildcard
             locations, for example `ABCDMB.SY***` and `ABCDMB.SY*RW`. *)
          let add_fence_cumulativity_wildcard fe =
            fold_sd
              (fun sd () ->
                add_fence_cumulativity_alias_macro
                  "ABC" abc_fence fe (Some sd) None None ;
                expand_dir_macro None
                  (fun d () ->
                    add_fence_cumulativity_alias_macro
                      "AC" ac_fence fe (Some sd) None (Some d) ;
                    add_fence_cumulativity_alias_macro
                      "BC" bc_fence fe (Some sd) (Some d) None)
                  ())
              () ;
            (* Wildcard aliases where the location component is also `*`,
               for example `ABCDMB.SY***` and `ABCDMB.SY*RW`. *)
            add_fence_cumulativity_alias_macro "ABC" abc_fence fe None None None ;
            add_fence_cumulativity_alias_macro
              "ABC" abc_fence fe None (Some R) (Some W) ;
            expand_dir_macro None
              (fun d () ->
                add_fence_cumulativity_alias_macro
                  "AC" ac_fence fe None None (Some d) ;
                add_fence_cumulativity_alias_macro
                  "AC" ac_fence fe None (Some R) (Some d) ;
                add_fence_cumulativity_alias_macro
                  "BC" bc_fence fe None (Some d) None ;
                add_fence_cumulativity_alias_macro
                  "BC" bc_fence fe None (Some d) (Some W))
              ()

          let add_cumulativity_macros () =
            let k =
              F.fold_cumul_fences
                (fun fe k ->
                  add_fence_cumulativity_aliases fe ;
                  add_fence_cumulativity_wildcard fe ;
                  k)
                () in
            (* Add dependency BC-cumulativity aliases.  Wildcard location
               aliases are added separately from concrete Same/Diff aliases. *)
            F.fold_dp
              (fun dpw k ->
                add_bc_dp_cumulativity_alias_macro dpw ;
                Code.fold_sd
                  (fun sd k ->
                    add_bc_dp_cumulativity_alias dpw sd ;
                    k)
                  k)
              k

          let add_ifetch_macros () =
            match E.do_self,E.instr_atom with
            | true,(Some _ as instr_atom) ->
              let rf ie = { E.edge=E.Communication (Code.Rf,ie); a1=None; a2=instr_atom }
              and fr ie = { E.edge=E.Communication (Code.Fr,ie); a1=instr_atom; a2=None } in
              let add_ifetch_alias name edge ie =
                add_legacy_syntax (sprintf "%s%s" name (Code.pp_ie ie)) [[edge ie]] in
              let add_ifetch_alias_macro name edge =
                fold_ie
                  (fun ie k -> [edge ie]::k)
                  []
                |> add_legacy_syntax (sprintf "%s*" name) in
              add_ifetch_alias_macro "Iff" rf ;
              add_ifetch_alias_macro "Irf" rf ;
              add_ifetch_alias_macro "Fif" fr ;
              add_ifetch_alias_macro "Ifr" fr ;
              fold_ie
                (fun ie () ->
                  add_ifetch_alias "Iff" rf ie ;
                  add_ifetch_alias "Irf" rf ie ;
                  add_ifetch_alias "Fif" fr ie ;
                  add_ifetch_alias "Ifr" fr ie)
                ()
            | _ -> ()

          let all_fences sd d1 d2 =
            F.fold_all_fences
              (fun f k -> er (E.Fenced (f,sd,Dir d1,Dir d2))::k)

          let some_fences sd d1 d2 =
            F.fold_some_fences
              (fun f k -> er (E.Fenced (f,sd,Dir d1,Dir d2))::k)

          let app_def_dp o f r = match o with
          | None -> r
          | Some dp -> f dp r

          let someR sd d =
            er (E.Po (sd,Dir R,Dir d))::
            app_def_dp
              (match d with R -> F.ddr_default | W -> F.ddw_default)
              (fun dp k -> er (E.Dp (dp,sd,Dir d))::k)
              (some_fences sd R d [])

          let someW sd d =
            er (E.Po (sd,Dir W,Dir d))::
            (some_fences sd W d [])

          let allR sd d =
            er (E.Po (sd,Dir R,Dir d))::
            F.fold_dp
              (fun dp k -> er (E.Dp (dp,sd,Dir d))::k)
              (all_fences sd R d [])

          let allW sd d =
            er (E.Po (sd,Dir W,Dir d))::
            (all_fences sd W d [])

          let add_predefined_legacy_syntax () =
            List.iter
              (fun (name, choices) -> add_legacy_syntax name choices)
              [
                "allRR", allR Diff R;
                "allRW", allR Diff W;
                "allWR", allW Diff R;
                "allWW", allW Diff W;
                "someRR", someR Diff R;
                "someRW", someR Diff W;
                "someWR", someW Diff R;
                "someWW", someW Diff W;
              ]

          let add_edge_wildcards () =
            E.fold_edge_wildcards
              (fun name choices () -> add_wildcard name choices)
              ()

          let add_edge_legacy_aliases () =
            E.fold_edge_legacy_aliases
              (fun name choices () -> add_legacy_syntax name choices)
              ()

          let add_edge_legacy_wildcards () =
            E.fold_edge_legacy_wildcards
              (fun name choices () -> add_legacy_syntax name choices)
              ()

          let () =
            (* Parsing accepts all syntax; E.wildcard only controls -show. *)
            (* Backward-compatible aliases for A-, B-, and AB-cumulativity candidates. *)
            add_cumulativity_macros () ;
            (* Backward-compatible aliases for instruction-fetch edges. *)
            add_ifetch_macros () ;
            (* Legacy edge-level aliases for relax parsing. *)
            add_edge_legacy_aliases () ;
            (* Edge-level wildcards for relax parsing. *)
            add_edge_wildcards () ;
            (* Legacy edge-level wildcards for relax parsing. *)
            add_edge_legacy_wildcards () ;
            (* Legacy wildcards for pre-defined edge sets. *)
            add_predefined_legacy_syntax ()
        end

        let relax_to_sequence relax = match relax with
        | [] -> Warn.fatal "Relax is parsed incorrectly."
        | [edge] -> Ast.One edge
        | edges -> Ast.Seq (List.map (fun edge -> Ast.One edge) edges)

        let relax_list_to_choice relax_list =
          let ast_relax_list =
            List.map relax_to_sequence relax_list in
          match ast_relax_list with
          | [] -> assert false
          | [relax] -> relax
          | relax_list -> Ast.Choice relax_list

        (* Apply an annotation suffix parsed from a macro name such as `PodW*LA`
           to each singleton expansion of that macro. *)
        let add_macro_annotations a1 a2 =
          List.map
            (function
              | [e] -> [{e with E.a1; E.a2}]
              | relax -> relax)

        (* Find the longest prefix that is a macro.  Since the search starts
           from the full string length, this also covers exact macro names. *)
        let rec find_macro_prefix str i =
          if i <= 0 then None
          else
            let prefix = String.sub str 0 i in
            (* Macro table lookup. *)
            match MacroTable.find_opt prefix with
            | Some relax ->
                let suffix = String.sub str i (String.length str - i) in
                if String.length suffix = 0 then Some relax
                else
                  (* If there is a suffix, try to parse it as two annotations. *)
                  begin match E.parse_edge_annotations suffix with
                  | Some (a1,a2) -> Some (add_macro_annotations a1 a2 relax)
                  | None -> find_macro_prefix str (i - 1)
                  end
            | None -> find_macro_prefix str (i - 1)

        let parse_expand_relax ?(ppo=(fun _ k -> k)) str =
          let unfold_ppo () =
            let relaxs = ppo Base.Misc.cons [] in
            match relaxs with
            | [] -> Warn.fatal "Bad relax: PPO"
            | r -> r in
          let parsed_edges = match str with
          (* Directly unfold macro *)
          | "PPO" -> unfold_ppo ()
          | str ->
              (* Macro lookup *)
              begin match find_macro_prefix str (String.length str) with
              | Some relax -> relax
              | None ->
                  (* Parse primitive edge *)
                  try [[E.parse_edge str]]
                  with Base.Misc.UserError _ as err -> raise err
                     | _ -> Warn.fatal "Bad relax: %s" str
              end in
          relax_list_to_choice parsed_edges

          let parse_expand_relaxs_ast ?(ppo=(fun _ k -> k)) ast =
            Ast.bind ast (parse_expand_relax ~ppo)

          let parse_expand_relaxs ?(ppo=(fun _ k -> k)) ast =
            parse_expand_relaxs_ast ~ppo ast
              |> Ast.expand
                   (fun pred _ ->
                     Warn.user_error
                       "predicate %s is only supported by diy7 search." pred)

        let parse_edges ?ppo s =
          parse_ast Parser.main s |> parse_expand_relaxs ?ppo

        let parse_single_edges s =
          match parse_edges s with
          | [es] -> es
          | _ -> Warn.user_error "Expected exactly one edge sequence: %s" s

        (* After wildcard and macro expansion, remove invalid relaxations
           whose adjacent concrete edges cannot appear consecutively.
           Pseudo-edges (annotations and insert edge) are ignored in the check.
           Duplications are removed as well. *)
        let remove_invalid_relaxes relaxes =
          let rec for_all_adjacent_edge participates predicate = function
            | [] | [_] -> true
            | lhs :: rhs :: list ->
                match participates lhs.E.edge, participates rhs.E.edge with
                | true, true ->
                    predicate lhs rhs
                    && for_all_adjacent_edge participates predicate (rhs :: list)
                | true, false ->
                    for_all_adjacent_edge participates predicate (lhs :: list)
                | false, true ->
                    for_all_adjacent_edge participates predicate (rhs :: list)
                | false, false ->
                    for_all_adjacent_edge participates predicate list in
          relaxes
          |> List.filter
               (fun relax ->
                 (* Drop empty alternatives introduced by `?`; they do not
                    describe an actual relaxation. *)
                 relax <> []
                 && for_all_adjacent_edge E.is_non_pseudo E.can_precede relax
                 (* Validate annotations separately so that atom propagation
                    can reject invalid RMW combinations such as
                    [A,Amo.StAdd,L]. *)
                 && for_all_adjacent_edge
                      (fun edge -> not (E.is_insert_store edge))
                      E.can_precede relax)
          |> List.sort_uniq compare

        let parse_cycle ?ppo resolve inputs =
          let cycles =
            Base.Misc.fold_cross
              (List.map (fun s -> parse_edges ?ppo s) inputs)
              (fun es k -> List.concat es::k) [] in
          let cycles = match cycles with
            (* Also preserve the empty cycle used by diyone7 for standard input. *)
            | [_] -> cycles
            | cycles ->
                cycles
                |> remove_invalid_relaxes
                |> List.filter_map
                     (fun es ->
                       try Some (resolve (E.resolve_edges es))
                       with Base.Misc.Fatal _ | Base.Misc.UserError _ -> None)
                |> List.sort_uniq (List.compare E.compare) in
          match cycles with
          | [es] -> es
          | _ -> Warn.user_error "Expected exactly one valid input cycle."

        (* Print the syntax accepted by -list/-show.  Edge syntax is split
           between primitive edges, aliases and wildcards, matching the lookup
           tables used by the parser.  The Macro view includes unfolded choices
           so deprecated backward-compatible forms stay visible without mixing
           them with the preferred aliases and wildcards. *)
        let show =
          let pp_names title fold =
            let elements = fold (fun name _choices k -> name::k) []
              |> List.sort String.compare
              |> String.concat " " in
            match elements with
            | "" -> ()
            | elements -> printf "%s:\n%s\n" title elements ; in
          let pp_macro_section title fold =
            let pp_macro_choices choices =
              String.concat " | " (List.map pp_relax choices) in
            let elements =
              fold
                (fun name choices k -> (sprintf "%s -> %s" name (pp_macro_choices choices))::k)
                []
              |> List.sort String.compare
              |> String.concat "\n" in
            match elements with
            | "" -> ()
            | elements -> printf "%s:\n%s\n" title elements ; in
          let show_edges () =
            pp_names "edges" E.fold_edge_lookup_table ;
            if E.wildcard then pp_names "macros" MacroTable.fold_wildcard ; in
          let show_legacy_syntax () =
            pp_names "legacy syntax (deprecated)"
                MacroTable.fold_backward_compatibility; in
          let show_annotations () =
            pp_names "annotations" E.fold_annotation_lookup_table in
          let show_macros () =
            pp_macro_section "macro" MacroTable.fold_wildcard ; in
          let show_legacy_macros () =
            pp_macro_section "legacy syntax (deprecated)"
              MacroTable.fold_backward_compatibility in
          function
          | Config.ShowAll ->
              show_edges () ;
              show_annotations () ;
          | Config.Edges ->
              show_edges () ;
          | Config.Annotations ->
              show_annotations () ;
          | Config.Macro ->
              show_macros () ;
          | Config.Fences ->
              F.fold_all_fences (fun f () -> printf " %s" (F.pp_fence f)) () ;
              printf "\n"
          | Config.Legacy ->
              show_legacy_syntax () ;
          | Config.LegacyMacro ->
              show_legacy_macros () ;

(********)
(* Sets *)
(********)

        module Set =
          MySet.Make
            (struct
              type t = relax
              let compare = compare
            end)


        let pp_set chan t =
          fprintf chan "{" ;
          Set.pp chan ", "
            (fun chan r -> fprintf chan "%s" (pp_relax r))
            t ;
          fprintf chan "}"

        let is_cumul r =
          let open E in
          match r with
          | [{edge=Communication (Rf,Ext); a1=None; a2=None;};
             {edge=Fenced _; a1=None; a2=None;}]
          | [{edge=Fenced _; a1=None; a2=None;};
             {edge=Communication (Rf,Ext); a1=None; a2=None;};]
          | [{edge=Communication (Rf,Ext); a1=None; a2=None;};
             {edge=Fenced _; a1=None; a2=None;};
             {edge=Communication (Rf,Ext); a1=None; a2=None;};]
            -> true
          | _ -> false

        module FenceSet =
          MySet.Make
            (struct
              type t = F.fence
              let compare = F.compare_fence
            end)

        let add_fence r k =
          let open E in
          match r with
          | [{edge=Fenced (f,_,_,_); _}]
          | [{edge=Communication (Rf,Ext); _};{edge=Fenced (f,_,_,_);_}]
          | [{edge=Fenced (f,_,_,_); _};
             {edge=Communication (Rf,Ext); _};]
          | [{edge=Communication (Rf,Ext); _};
             {edge=Fenced (f,_,_,_); _};
             {edge=Communication (Rf,Ext); _};]
            -> FenceSet.add f k
          | _ -> k

        let all_fences rs =
          let fs = Set.fold  add_fence rs FenceSet.empty in
          FenceSet.elements fs

        module RSet = Set

        let add_cumul_fence r k =
          let open E in
          match r with
          | [{edge=Communication (Rf,Ext); _};{edge=Fenced (f,_,_,_); _}]
          | [{edge=Fenced (f,_,_,_); _};
             {edge=Communication (Rf,Ext); _};]
          | [{edge=Communication (Rf,Ext); _};
             {edge=Fenced (f,_,_,_); _};
             {edge=Communication (Rf,Ext); _};]
            -> FenceSet.add f k
          | _ -> k

        let all_cumul_fences rs =
          let fs = Set.fold  add_cumul_fence rs FenceSet.empty in
          FenceSet.elements fs

        let cumul_in rs =  Set.exists is_cumul rs

        let remove_cumul rs = Set.filter (fun r -> not (is_cumul r)) rs

        let expand_cumul rs =
          let er e = [e] in
          let xs =
            Set.fold
              (fun r k ->
                let open E in
                match r with
                | ([{edge=Communication (Rf,Ext); _}; {edge=Fenced _; _};] as rs)
                | ([{edge=Fenced _; _}; {edge=Communication (Rf,Ext); _};] as rs)
                | ([{edge=Communication (Rf,Ext); _}; {edge=Fenced _; _};
                    {edge=Communication (Rf,Ext); _};] as rs)
                  ->
                    RSet.of_list (List.map er rs)::k
                | _ -> RSet.singleton r::k)
              rs [] in
          RSet.unions xs


        module SetSet = MySet.Make(Set)

        let pp_set_set chan ts = SetSet.pp chan " " pp_set ts

        let expand_cumuls rss =
          let xs =
            SetSet.fold
              (fun rs k -> expand_cumul rs::k)
              rss [] in
          SetSet.of_list  xs

(*********)

        module Map =
          Map.Make
            (struct
              type t = relax
              let compare = compare
            end)



(***************************************)
(* From edge cycle back to relaxations *)
(***************************************)

        let shift = function
          | [] -> assert false
          | x::xs -> xs @ [x]

        let rec match_edges ps es = match ps,es with
        | [],_ -> Some ([],es)
        | _::_,[] -> None
        | p::ps,e::es ->
            if p=e then match match_edges ps es with
            | Some (h,rem) -> Some (e::h,rem)
            | None -> None
            else None

        let rec match_head rs es =
          Set.fold
            (fun r k ->
              match match_edges r es with
              | None -> k
              | Some (h,rem) ->
                  List.fold_left
                    (fun k rs -> (h::rs)::k)
                    k (matches rs rem))
            rs []

        and matches rs es = match es with
        | [] -> [[]]
        | _ -> match_head rs es

        let match_set rss = SetSet.of_list (List.map Set.of_list rss)

        let relaxs_of rs es =
          let rec do_rec k es =
            if k <= 0 then []
            else match_set (matches rs es)::do_rec (k-1) (shift es) in
          SetSet.unions (do_rec (List.length es) es)


        let compact_sequence es1 es2 =
          let e1 = Base.Misc.last es1 and e2 = List.hd es2 in
          begin match E.get_ie e1, E.get_ie e2 with
          | Int,Int when E.can_precede e1 e2 ->
              E.compact_sequence es1 es2 e1 e2
              |> Set.of_list
          | _,_ -> Set.empty
          end
      end

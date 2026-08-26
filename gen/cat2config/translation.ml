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

open Gen_common
module Log = (val Logs.src_log (Logs.Src.create "translation") : Logs.LOG)
module UList = Util.List
module A = AArch64Arch_gen.Make (AArch64Arch_gen.Config)

module EdgeConfig = struct
  include Edge.Config

  let wildcard = true
end

module E = Edge.Make (EdgeConfig) (A : Fence.S) (A : Atom.S)
module R = Relax.Make (A) (E)

let merge_dir_opt d1 d2 =
  let open Code in
  match (d1, d2) with
  | Irr, Dir d | Dir d, Irr -> Some (Dir d)
  | Dir d1, Dir d2 -> if d1 = d2 then Some (Dir d1) else None
  | Irr, Irr -> Some Irr
  | NoDir, _ | _, NoDir -> None

let merge_atomo_opt a1 a2 =
  match (a1, a2) with
  | None, Some _ -> Some a2
  | Some _, None -> Some a1
  | None, None -> Some None
  | Some a1, Some a2 -> (
      match A.merge_atoms a1 a2 with None -> None | Some _ as a -> Some a)

let get_ie edge =
  let open E in
  let open Code in
  match edge with
  | Id | Po _ | Dp _ | Fenced _ | Rmw _ -> Int
  | Communication (_, ie) -> ie
  | Leave _ | Back _ | Hat -> Ext
  | Insert _ | Store | Node _ -> Int

let get_sd (edge : E.tedge) =
  match edge with
  | Po (sd, _, _) | Dp (_, sd, _) | Fenced (_, sd, _, _) -> sd
  | Leave _ | Back _ | Hat | Id | Communication _ | Rmw _ -> Same
  | Insert _ | Store | Node _ -> raise (Invalid_argument "Unexpected edge kind")

let set_src (extr : Code.extr) (e : E.edge) : E.edge =
  match extr with Code.Dir dir -> E.set_src dir e | _ -> e

let set_tgt (extr : Code.extr) (e : E.edge) : E.edge =
  match extr with Code.Dir dir -> E.set_tgt dir e | _ -> e

type tedge_head = Concrete of E.tedge | Macro of string
type tedge = { head : tedge_head; insert : E.fence option }

let mk_tedge edge = { head = Concrete edge; insert = None }
let mk_macro name = { head = Macro name; insert = None }
let mk_macro_insert name insert = { head = Macro name; insert = Some insert }

let is_fence_macro name =
  A.fold_all_fences
    (fun f found -> found || String.equal (A.pp_fence f) name)
    false

let filter_by_ie ie = function
  | { head = Macro name; _ } ->
      Warn.fatal "Macro %s must be unfolded before filter_by_ie" name
  | { head = Concrete _; _ } as tedge when Option.is_none ie -> [ tedge ]
  | { head = Concrete edge; _ } as tedge ->
      let e_ie = get_ie edge in
      if Some e_ie = ie then [ tedge ] else []

let filter_by_sd (sd : Code.sd option) = function
  | { head = Macro name; _ } ->
      Warn.fatal "Macro %s must be unfolded before filter_by_sd" name
  | { head = Concrete _; _ } as tedge when Option.is_none sd -> [ tedge ]
  | { head = Concrete edge; _ } as tedge -> (
      let e_sd = get_sd edge in
      match sd with
      | None -> assert false
      | Some sd -> if sd = e_sd then [ tedge ] else [])

(* Keep macros in macro form unless Relax can parse them to a singleton edge.
   Communication macros receive their internal/external suffix directly, for
   example `Fr & ext` becomes `Fre`.  Dp macros receive their explicit
   location/destination suffix when one of those constraints is present, for
   example `DpData` becomes `DpData*W`.  Po macros receive the explicit
   location/source/destination suffix when needed, for example `Po` becomes
   `Po**W` or `PosWR`.  Fence macros always receive that suffix, so an
   unconstrained fence is printed as, for example, `DMB.SY***`. *)
let filter_macro sd ie src tgt tedge name =
  let pp_sd_option = function None -> "*" | Some sd -> Code.pp_sd sd in
  let name =
    match name with
    | "Fr" | "Co" | "Rf" -> (
        match ie with
        | None -> name
        | Some ie -> Format.sprintf "%s%s" name (Code.pp_ie ie))
    | name when Base.Misc.is_prefix "Dp" name && (Option.is_some sd || tgt <> Code.Irr) ->
        Format.sprintf "%s%s%s" name (pp_sd_option sd) (Code.pp_extr tgt)
    | "Po" when Option.is_some sd || src <> Code.Irr || tgt <> Code.Irr ->
        Format.sprintf "Po%s%s%s" (pp_sd_option sd) (Code.pp_extr src)
          (Code.pp_extr tgt)
    | name when is_fence_macro name ->
        Format.sprintf "%s%s%s%s" name (pp_sd_option sd) (Code.pp_extr src)
          (Code.pp_extr tgt)
    | _ -> name
  in
  let head =
    match R.parse_expand_relaxs (Ast.One name) with
    | [] -> Warn.fatal "Macro %s expands to no relaxation" name
    | [ [ { E.edge; a1 = None; a2 = None } ] ] -> Concrete edge
    | _ -> Macro name
  in
  [ { tedge with head } ]

let filter_tedge sd ie src tgt tedge =
  let filter tedges =
    tedges
    |> List.concat_map (filter_by_sd sd)
    |> List.concat_map (filter_by_ie ie)
  in
  match tedge with
  | { head = Concrete _; _ } -> filter [ tedge ]
  | { head = Macro name; _ } -> filter_macro sd ie src tgt tedge name

(* Partial structures

   Translation from cat relations of the form `r_1 & r_2 & ... & r_n` into diy
   relaxations is done by assigning a "partial" diy edge to each `r_i`, then
   combining these partial edges into a proper diy edge (if possible).

   Note that cat relations may not always correspond to a diy edge. Some, like
   `loc` or `ext`, represent _properties_ of edges. Hence the need for
   "partial" edges in this building process.

   Identity relations `[e_1 & e_2 & ... & e_n]` are mapped to diy edge
   extremities in a similar way, by iteratively building partial effects.
*)
type partial_effect = {
  extr : Code.extr;
  atom : E.atom option;
  explicit_mem : bool;
}

type partial_edge = {
  tedges : tedge list option;
  ie : Code.ie option;
  sd : Code.sd option;
}

type prim_set = Ir.prim_set
type prim_rel = Ir.prim_rel
type seq_item = Ir.seq_item

let initial_effect : partial_effect =
  { extr = Code.Irr; atom = None; explicit_mem = false }

let initial_edge : partial_edge = { tedges = None; ie = None; sd = None }

let apply_prim_set : partial_effect -> prim_set -> partial_effect option =
  let build_dir_eff eff d =
    match merge_dir_opt eff.extr (Code.Dir d) with
    | Some extr -> Some { eff with extr; explicit_mem = true }
    | None -> None
  in
  let build_atom_eff eff a =
    Option.map
      (fun atom -> { eff with atom; explicit_mem = true })
      (merge_atomo_opt eff.atom (Some a))
  in
  let open A.StructuredAtom in
  fun eff x ->
    match x with
    | Prim "R" -> build_dir_eff eff Code.R
    | Prim "W" -> build_dir_eff eff Code.W
    | Prim "M" -> Some { eff with explicit_mem = true }
    | Prim "A" -> build_atom_eff eff (OrdinaryAccess `Acquire)
    | Prim "Q" -> build_atom_eff eff (OrdinaryAccess `AcquirePC)
    | Prim "L" -> build_atom_eff eff (OrdinaryAccess `Release)
    | _ -> None

let build_effect : partial_effect -> prim_set list -> partial_effect option =
  UList.fold_left_opt apply_prim_set

let build_tedges : prim_rel -> tedge list = function
  | Prim "po" -> [ mk_macro "Po" ]
  | Prim "fr" -> [ mk_macro "Fr" ]
  | Prim "co" -> [ mk_macro "Co" ]
  | Prim "rf" -> [ mk_macro "Rf" ]
  | Fence f -> [ mk_macro (A.pp_fence (A.Barrier f)) ]
  | Prim "amo" -> [ mk_macro "Amo.Safe" ]
  | Prim "lxsx" -> [ mk_tedge (E.Rmw A.RMW.LrSc) ]
  | Prim "rmw" -> [ mk_tedge (E.Rmw A.RMW.LrSc); mk_macro "Amo.Safe" ]
  | Prim "addr" -> [ mk_macro "DpAddr" ]
  | Prim "ctrl" -> [ mk_macro "DpCtrl" ]
  | Prim "data" -> [ mk_macro "DpData" ]
  | Prim "pick-addr-dep" -> [ mk_macro "DpAddrCsel" ]
  | Prim "pick-ctrl-dep" -> [ mk_macro "DpCtrlCsel" ]
  | Prim "pick-data-dep" -> [ mk_macro "DpDataCsel" ]
  | _ -> []

let apply_prim_rel (ed : partial_edge) (r : prim_rel) : partial_edge option =
  let tedges = build_tedges r in
  if tedges <> [] && ed.tedges = None then Some { ed with tedges = Some tedges }
  else
    match r with
    | Prim ("loc" | "same-loc") when ed.sd <> Some Code.Diff ->
        Some { ed with sd = Some Code.Same }
    | Prim "ext" when ed.ie <> Some Code.Int ->
        Some { ed with ie = Some Code.Ext }
    | _ -> None

let build_edge : partial_edge -> prim_rel list -> partial_edge option =
  UList.fold_left_opt apply_prim_rel

let implied_constraints (l : prim_rel list) :
    prim_set list * prim_rel list * prim_set list =
  let loc : prim_rel = Prim "loc" in
  l
  |> List.map (fun (x : prim_rel) ->
      match x with
      | Prim "fr" -> ([ Ir.Prim "R" ], [ loc ], [ Ir.Prim "W" ])
      | Prim "rf" -> ([ Prim "W" ], [ loc ], [ Prim "R" ])
      | Prim "co" -> ([ Prim "W" ], [ loc ], [ Prim "W" ])
      | Prim "amo" -> ([ Prim "R" ], [ loc ], [ Prim "W" ])
      | Prim "data" -> ([ Prim "R" ], [], [ Prim "W" ])
      | Prim ("ctrl" | "addr") -> ([ Prim "R" ], [], [])
      | _ -> ([], [], []))
  |> List.fold_left
       (fun (x, y, z) (x', y', z') -> (x @ x', y @ y', z @ z'))
       ([], [], [])

type relax_item = Concrete of E.edge | Macro of string
type relax = (string, relax_item) Ast.t

let concat_relax (relaxs : relax list) : relax =
  let items =
    List.concat_map
      (function Ast.Seq items -> items | item -> [ item ])
      relaxs
  in
  let items =
    List.fold_right
      (fun item items ->
        match (item, items) with
        | Ast.One (Concrete e1), Ast.One (Concrete e2) :: _
          when E.is_id e1.edge && E.compare e1 e2 = 0 ->
            items
        | _ -> item :: items)
      items []
  in
  match items with [ item ] -> item | items -> Ast.Seq items

(* Reconstruct choices and optional items from flat alternatives so that
   [pp_relax] prints, for example, `[A|Q]` instead of separate `A` and `Q`
   relaxations. *)
let factor_relaxes relaxs =
  let sequence = function Ast.Seq items -> items | item -> [ item ] in
  let merge_optional shorter longer =
    let rec do_rec prefix shorter longer =
      match (shorter, longer) with
      | [], [ extra ] -> Some (List.rev_append prefix [ Ast.Opt extra ])
      | short :: shorter, long :: longer when short = long ->
          do_rec (short :: prefix) shorter longer
      | _, extra :: longer when shorter = longer ->
          Some (List.rev_append prefix (Ast.Opt extra :: shorter))
      | _, _ -> None
    in
    do_rec [] shorter longer
  in
  let merge_optional_relaxes lhs rhs =
    let lhs = sequence lhs and rhs = sequence rhs in
    if List.length lhs + 1 = List.length rhs then
      Option.map concat_relax (merge_optional lhs rhs)
    else if List.length rhs + 1 = List.length lhs then
      Option.map concat_relax (merge_optional rhs lhs)
    else None
  in
  let merge_choices lhs rhs =
    let lhs = sequence lhs and rhs = sequence rhs in
    if List.length lhs <> List.length rhs then None
    else
      let differences =
        List.fold_left2
          (fun differences lhs rhs ->
            if lhs = rhs then differences else (lhs, rhs) :: differences)
          [] lhs rhs
      in
      match differences with
      | [ differing ] ->
          let differing_lhs, differing_rhs = differing in
          let merged =
            List.map2
              (fun lhs rhs ->
                if lhs = rhs then lhs
                else Ast.Choice [ differing_lhs; differing_rhs ])
              lhs rhs
          in
          Some (concat_relax merged)
      | _ -> None
  in
  let rec merge_one merge prefix = function
    | [] -> None
    | relax :: rest ->
        let rec with_relax between = function
          | [] -> merge_one merge (relax :: prefix) rest
          | candidate :: candidates -> begin
              match merge relax candidate with
              | Some merged ->
                  Some
                    (List.rev_append prefix
                       (merged :: List.rev_append between candidates))
              | None -> with_relax (candidate :: between) candidates
            end
        in
        with_relax [] rest
  in
  let rec do_rec relaxs =
    match merge_one merge_choices [] relaxs with
    | Some relaxs -> do_rec relaxs
    | None -> (
        match merge_one merge_optional_relaxes [] relaxs with
        | Some relaxs -> do_rec relaxs
        | None -> relaxs)
  in
  do_rec relaxs

(* For example, wrapping `Macro "Po"` with `L` and `A` produces the
   relaxation `[L,Po,A]`. *)
let split_annotations item left right =
  let annotation atom =
    Concrete E.{ edge = Id; a1 = Some atom; a2 = Some atom }
  in
  let annotations = function None -> [] | Some atom -> [ annotation atom ] in
  annotations left @ [ item ] @ annotations right

let try_match_edge (left : prim_set list) (core : seq_item list)
    (right : prim_set list) : relax list option =
  let open Util.Option.Infix in
  let* implied_left, pedge, implied_right =
    match core with
    | [ Rel (Inter rs) ] ->
        let implied_left, implied_core, implied_right =
          implied_constraints rs
        in
        let* pedge = build_edge initial_edge (rs @ implied_core) in
        Some (implied_left, pedge, implied_right)
    | [
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence f ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let f =
          match f with None -> AArch64Base.(DSB (SY, FULL)) | Some f -> f
        in
        let tedges = [ mk_macro (A.pp_fence (A.Barrier f)) ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "ctrl" ]);
     Set (Inter [ Fence (Some AArch64Base.ISB) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let tedges = [ mk_macro_insert "DpCtrl" (A.Barrier AArch64Base.ISB) ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "pick-ctrl-dep" ]);
     Set (Inter [ Fence (Some AArch64Base.ISB) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let tedges =
          [ mk_macro_insert "DpCtrlCsel" (A.Barrier AArch64Base.ISB) ]
        in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence (Some f) ]);
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence (Some ins) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let insert = A.Barrier ins in
        let tedges = [ mk_macro_insert (A.pp_fence (A.Barrier f)) insert ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | _ -> None
  in
  let* tedges = pedge.tedges in
  let* left = build_effect initial_effect (left @ implied_left) in
  let* _ = Util.Option.guard left.explicit_mem in
  let* right = build_effect initial_effect (right @ implied_right) in
  let* _ = Util.Option.guard right.explicit_mem in
  let tedges =
    tedges
    |> List.concat_map (filter_tedge pedge.sd pedge.ie left.extr right.extr)
  in
  let relaxs =
    tedges
    |> List.map (fun (tedge : tedge) ->
        let item =
          match tedge.head with
          | Macro name -> Macro name
          | Concrete edge ->
              let edge = E.{ edge; a1 = None; a2 = None } in
              let edge = set_src left.extr edge in
              let edge = set_tgt right.extr edge in
              Concrete edge
        in
        let edges = split_annotations item left.atom right.atom in
        let edges =
          match tedge.insert with
          | None -> edges
          | Some insert -> edges @ [ Concrete (E.plain_edge (Insert insert)) ]
        in
        concat_relax (List.map (fun edge -> Ast.One edge) edges))
  in
  Some relaxs

type state = {
  relaxs : relax list;
  left : prim_set Ir.inter;
  core : seq_item list;
  right : prim_set Ir.inter;
}

let rec fold_with_rest (f : 'acc -> 'a -> 'a list -> 'acc) (acc : 'acc) :
    'a list -> 'acc = function
  | [] -> acc
  | x :: xs ->
      let acc = f acc x xs in
      fold_with_rest f acc xs

let resolve_predicates nfs =
  let final_set items =
    match List.rev items with Ir.Set set :: _ -> Some set | _ -> None
  in
  let leading_range_target = function
    | Ir.Set (Inter predicates) :: _ ->
        List.find_map
          (function
            | Ir.Range (Ir.Seq witness) -> final_set witness | _ -> None)
          predicates
    | _ -> None
  in
  let compose lhs rhs =
    match (List.rev lhs, rhs) with
    | Ir.Set lhs_set :: lhs, Ir.Set rhs_set :: rhs ->
        Ir.Seq (List.rev lhs @ [ Ir.Set (Ir.inter lhs_set rhs_set) ] @ rhs)
    | _ -> assert false
  in
  let rec resolve before = function
    | [] -> []
    | (Ir.Union seqs as nf) :: after ->
        let other_candidates =
          List.concat_map (fun (Ir.Union seqs) -> seqs) (before @ after)
        in
        let resolved_new_seqs =
          List.concat_map
            (fun (Ir.Seq range) ->
              match leading_range_target range with
              | None -> []
              | Some target ->
                  List.filter_map
                    (fun (Ir.Seq candidate) ->
                      match final_set candidate with
                      | Some candidate_target ->
                          if candidate_target = target then
                            Some (compose candidate range)
                          else None
                      | None -> None)
                    other_candidates)
            seqs
        in
        Ir.Union (seqs @ resolved_new_seqs) :: resolve (nf :: before) after
  in
  resolve [] nfs

let filter_relations f (Ir.Union seqs) =
  Ir.Union
    (List.map
       (fun (Ir.Seq items) ->
         Ir.Seq
           (List.filter_map
              (function
                | Ir.Rel (Inter rs) -> begin
                    match List.filter f rs with
                    | [] -> None
                    | rs -> Some (Ir.Rel (Inter rs))
                  end
                | item -> Some item)
              items))
       seqs)

let filter_unsupported_relations =
  filter_relations (function
    | Prim ("sca-class" | "intervening") -> false
    | _ -> true)

let translate_seq (Seq l : seq_item Ir.seq) : relax list =
  let l = [ Ir.Set (Inter [ Prim "M" ]) ] @ l @ [ Set (Inter [ Prim "M" ]) ] in
  let st =
    fold_with_rest
      (fun st item rest ->
        match (st.core, item) with
        | [], Ir.Set s ->
            let left = Ir.inter st.left s in
            { st with left }
        | _, Set s ->
            let right = Ir.inter st.right s in
            let st = { st with right } in
            let should_try_match =
              match rest with [] -> true | Rel _ :: _ -> true | _ -> false
            in
            if should_try_match then
              match
                try_match_edge (Ir.get_inter st.left) st.core
                  (Ir.get_inter st.right)
              with
              | Some edge_alts ->
                  let relaxs =
                    let open Util.List.Infix in
                    let* edge = edge_alts in
                    let* prev_edges = st.relaxs in
                    [ concat_relax [ prev_edges; edge ] ]
                  in
                  let left = st.right in
                  { relaxs; left; core = []; right = Inter [] }
              | None -> st
            else st
        | core, Rel r ->
            let core =
              if st.right = Inter [] then core @ [ Rel r ]
              else core @ [ Set st.right; Rel r ]
            in
            { st with core; right = Inter [] })
      { relaxs = [ Ast.Seq [] ]; left = Inter []; core = []; right = Inter [] }
      l
  in
  if st.core = [] then st.relaxs else []

let translate ~binding (nf : Ir.rel_nf) : relax list =
  Log.info (fun m -> m "Translating component of `%s`" binding);
  Log.debug (fun m -> m "`%s` expression:@.%a" binding Ir.pp_rel_nf nf);
  let nf = Ir.expand_acq_rel nf in
  Log.debug (fun m -> m "`%s` after expanding A/L:@.%a" binding Ir.pp_rel_nf nf);
  let nf = Ir.expand_domain_range nf in
  Log.debug (fun m ->
      m "`%s` after expanding domain/range:@.%a" binding Ir.pp_rel_nf nf);
  let nf = Ir.compress nf in
  let nf = filter_unsupported_relations nf in
  let relaxs =
    List.fold_left (fun acc seq -> acc @ translate_seq seq) [] (Ir.get_union nf)
  in
  let relaxs = Util.List.uniq ~eq:( = ) relaxs in
  factor_relaxes relaxs

let pp_relax_item = function
  | Concrete edge -> E.pp_edge edge
  | Macro name -> name

let pp_relax relax = Ast.pp Misc.identity pp_relax_item relax

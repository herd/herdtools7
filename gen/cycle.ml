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

open Gen_common

open Printf
open Code
open Dir

module Misc = Base.Misc

module type S = sig
  type fence
  type edge

  type atom
  module Value : Value_gen.S with type atom = atom
  module SIMD : Simd.S
  module RMW : Rmw.S with type atom = atom

  type fault_state = Neg | Pos | Handler

  type fault_check = {
    label : Label.t;
    state : fault_state;
  }

  (* TODO can be parametric by dir *)
  type event =
      { loc : loc ; pa : loc; ord : int;
        (* TODO morello related value, fold into value *)
        tag : int ;
        (* morello *)
        ctag : int; cseal : int; dep : int ;
        v   : Value.v ; (* Value read or written *)
        (* TODO fold into value *)
        vecreg: Value.v list list ; (* Alternative for SIMD *)
        dir : Dir.dirn option ;
        proc : Code.proc ;
        atom : atom option ;
        (* TODO why not put into dir ? *)
        rmw : bool ;
        (* TODO, cell and tcell fold together *)
        cell : Value.v array ; (* Content of memory, after event *)
        tcell : Value.v array ; (* value of tag memory after event *)
        bank : SIMD.atom Code.bank ;
        idx : int ;
        (* If need to check this operation can fault.
           Label the instruction with `Label.t`. *)
        check_fault : fault_check option;
        (* If the effect of this event should be check in the postcondition.
           E.g., if the value changes since last time,
           therefore, any read event should lead to a postcondition
           to check the observed value *)
        check_value : bool option }

  val evt_null : event
  val make_wsi : int -> Code.loc -> event

  (* TODO change v event *)
  val debug_evt : event -> string

  (* TODO change v event *)
  module OrderedEvent : Set.OrderedType with type t = event

  module EventMap : MyMap.S with type key = event
  val union_map : 'a EventMap.t -> 'a EventMap.t -> 'a EventMap.t

  type node = {
      mutable evt : event ;
      mutable edge : edge ;
      mutable next : node ;
      mutable prev : node ;
      mutable store : node ;
      mutable exception_handlers : exception_handler list ;
      (* Logical source of the outgoing edge after Eret. *)
      mutable exception_source : node ;
    }
  val nil : node
  val str_node : node -> string
  val debug_cycle : out_channel ->  node -> unit

(* Find, may raise Not_found *)
  val find_node : (node -> bool) -> node -> node
  val find_node_prev : (node -> bool) -> node -> node
(* First node a strict po-predecessor of second node. *)
  val po_pred : node -> node -> bool
  val find_prev_code_write : node -> string

  val find_edge : (edge -> bool) -> node -> node
  val find_edge_prev : (edge -> bool) -> node -> node

  val find_non_insert_store : node -> node
  val find_non_insert_store_prev : node -> node

  val find_non_pseudo : node -> node
  val find_non_pseudo_prev : node -> node

(* Generic fold *)
  val fold : (node -> 'a -> 'a) -> node -> 'a -> 'a

(* Extract wide accesses from cycle. Size as number of integers *)
  val get_wide : node -> int StringMap.t
(* Extract pair accesses from cycle. *)
  val get_pair : node -> StringSet.t

(* Re-extract edges out of cycle *)
  val extract_edges : node -> edge list

(* Resolve edge direction and build cycle *)
 val resolve_edges : edge list -> edge list * node

(* Finish edge cycle, adding complete events, returns initial environment *)
  val finish : node -> node * Value.env

(* Composition of the two more basic steps above *)
  val make : edge list -> edge list * node * Value.env

(* split cycle amoungst processors *)
  val split_procs : node -> node list list

(* Return coherence orders *)
  val coherence : node -> (string * (node * IntSet.t) list list) list

(* Return last pteval in pte accesses coherence *)
  val last_ptes : node -> (string * Value.pte) list

(* All locations *)
  val get_globals : ?init:Value.env -> node -> string list

(* All (modified) code labels *)
  val get_labels : node -> string list

end

module type Config = sig
  val same_loc : bool
  val debug : Debug_gen.t
(* allow threads s.t. start -> end is against com+ *)
  val allow_back : bool
  val naturalsize : MachSize.sz
  val hexa : bool
  val init_value : int
  val variant : Variant_gen.set
end

module Make (O:Config) (E:Edge.S) :
    S with type fence = E.fence
       and type edge = E.edge
       and module SIMD = E.SIMD
       and type atom = E.atom
       and module Value = E.Value
       and module RMW = E.RMW
  = struct
  let do_memtag = Variant_gen.has Variant_gen.MemTag O.variant
  let do_morello = Variant_gen.has Variant_gen.Morello O.variant
  let do_kvm = Variant_gen.is_kvm O.variant
  let do_neon = Variant_gen.has Variant_gen.Neon O.variant
  let do_sve = Variant_gen.has Variant_gen.SVE O.variant
  let do_sme = Variant_gen.has Variant_gen.SME O.variant
  let do_no_fault = Variant_gen.has Variant_gen.NoFault O.variant
  let do_store_only = Variant_gen.has Variant_gen.StoreOnly O.variant

  type fence = E.fence
  type edge = E.edge
  module SIMD = E.SIMD
  type atom = E.atom
  module Value = E.Value
  module RMW = E.RMW

  type fault_state = Neg | Pos | Handler

  type fault_check = {
    label : Label.t;
    state : fault_state;
  }

  let fault_state_of_bool = function true -> Pos | false -> Neg

  let make_fault faults =
    {label=Label.next_label "L"; state=fault_state_of_bool faults}

  type event =
      { loc : loc ; pa : loc; ord : int; tag : int;
        ctag : int; cseal : int; dep : int;
        v   : Value.v ;
        vecreg: Value.v list list ;
        dir : Dir.dirn option ;
        proc : Code.proc ;
        atom : atom option ;
        rmw : bool ;
        cell : Value.v array ; (* value of cell at node exit *)
        tcell : Value.v array ; (* value of tag cell at node exit *)
        bank : SIMD.atom Code.bank ;
        idx : int ;
        check_fault : fault_check option;
        check_value : bool option }

  let pte_default = Value.default_pte "*"

  let is_pte_default loc pte =
    let rhs = match loc with
    | Data loc -> Value.default_pte loc
    | Code _ -> pte_default in
    Value.pte_compare pte rhs = 0

  let evt_null =
    { loc=Code.loc_none ; pa=Code.loc_none; ord=0; tag=0;
      ctag=0; cseal=0; dep=0;
      vecreg= [];
      v=Value.no_value; dir=None; proc=(-1); atom=None; rmw=false;
      cell=[||]; tcell=[||];
      bank=Code.Ord; idx=(-1);
      check_fault=None;
      check_value=None; }

  let make_wsi idx loc = { evt_null with dir=Some W ; loc=loc; idx=idx; v=Value.from_int 0;}

  module OrderedEvent = struct
    type t = event
    let compare e1 e2 = Misc.int_compare e1.idx e2.idx
  end

  module EventMap = MyMap.Make(OrderedEvent)

  let union_map m1 m2 =
    EventMap.union
      (fun _n1 _n2 -> assert false)
      m1 m2

  type node = {
      mutable evt : event ;
      mutable edge : edge ; (* NB evt is the source of edge *)
      mutable next : node ;
      mutable prev : node ;
      mutable store : node ;
      mutable exception_handlers : exception_handler list ;
      (* Logical source of the outgoing edge after Eret. *)
      mutable exception_source : node ;
    }

  let debug_dir d = match d with
         Some W -> "W" | Some R -> "R" | None -> "_"

  let debug_atom a =
    match a with None -> "" | Some a -> E.pp_atom a

  let debug_tag =
    if do_memtag then fun e -> sprintf " (tag=%i)" e.tag
    else fun _ -> ""

  let debug_morello =
    if do_morello then fun e ->
      sprintf " (ord=%i) (ctag=%i) (cseal=%i) (dep=%i)" e.ord e.ctag e.cseal e.dep
    else fun _ -> ""

  let debug_vector =
    if do_neon || do_sve || do_sme then
      let pp_one value = Code.add_vector O.hexa
        (List.map Value.to_int value) in
      fun e ->
      sprintf " (vecreg={%s})"
        (String.concat "," (List.map pp_one e.vecreg))
    else fun _ -> ""

  let debug_val = Value.pp_v ~hexa:O.hexa

  let debug_vec v =
    String.concat ", " @@ List.map debug_val @@ Array.to_list v

  let debug_evt e =
    sprintf "#[%d] %s%s %s(%s) %s %s%s%s%s%s fault_check:%s value_check:%s"
      e.idx
      (debug_dir e.dir)
      (debug_atom e.atom)
      (Code.pp_loc e.loc)
      (Code.pp_loc e.pa)
      ( if e.rmw then "rmw" else "" )
      ( match debug_vec e.cell with | "" -> "" | s -> "cell=[" ^ s ^"] ")
      (debug_val e.v) (debug_tag e) (debug_morello e) (debug_vector e)
      (match e.check_fault with
       | Some {label;state} ->
           sprintf "%s:%s" label
             (match state with Neg -> "neg" | Pos -> "pos" | Handler -> "handler")
       | None -> "none")
      ( match e.check_value with | Some b -> sprintf "%b" b | None -> "none" )

  let debug_edge = E.pp_edge


  let rec nil =
    {
     evt = evt_null ;
     edge = E.plain_edge (E.Po (Diff,Irr,Irr)) ;
     next = nil ;
     prev = nil ;
     store = nil ;
     exception_handlers = [] ;
     exception_source = nil ;
    }

  let  debug_node chan n =
    if n.store != nil then begin
      let n = n.store in
      fprintf chan "[%s %s]"
        (debug_edge n.edge) (debug_evt n.evt)
    end ;
    fprintf chan "%s -%s->"
      (debug_evt n.evt) (debug_edge n.edge)

  let str_node n = sprintf "%s -%s->" (debug_evt n.evt) (debug_edge n.edge)

  let debug_cycle chan n =
    let rec do_rec m =
      fprintf chan "%a\n" debug_node m ;
      if m.next != n then do_rec m.next in
    do_rec n ;
    flush chan

let do_alloc_node idx e =
  {
   evt = { evt_null with idx = idx ;} ;
   edge = e ;
   next = nil ;
   prev = nil ;
   store = nil ;
   exception_handlers = [] ;
   exception_source = nil ;
  }

let alloc_node idx e =
  let n = do_alloc_node idx e in
  n,idx+1

(* Add a node to non-empty cycle *)

let cons_cycle n c =
  n.next <- c ;
  n.prev <- c.prev ;
  c.prev.next <- n ;
  c.prev <- n ;
  n

let check_balance es =
  let count = es
    |> List.map (fun e -> match e.E.edge with E.Back _ -> -1 | E.Leave _ -> 1 | _ -> 0)
    |> List.fold_left ( + ) 0 in
  count = 0

let build_cycle =

  let rec do_rec idx es = match es with
  | [] -> assert false (* Empty cycle is absurd *)
  | [e] ->
      let n,_ = alloc_node idx e in
      n.next <- n ; n.prev <- n ;
      n
  | e::es ->
      let n,idx = alloc_node idx e in
      cons_cycle n (do_rec idx es) in

  fun es ->
    if not (check_balance es) then Warn.fatal "Leave/Back are not balanced" ;
    let c = do_rec 0 es in
    c


let find_node p n =
  let rec do_rec m =
    if p m then m
    else
      let m = m.next in
      if m == n then raise Not_found
      else do_rec m in
  do_rec n


let find_node_prev p n =
  let rec do_rec m =
    if p m then m
    else
      let m = m.prev in
      if m == n then raise Not_found
      else do_rec m in
  do_rec n

(*  n and m are on the same thread, n being strictly before m *)
  let po_pred n m =
    if O.debug.Debug_gen.cycle then
      eprintf "po_pred: n=[%a], m=[%a]\n%!" debug_node n debug_node m ;
  let rec do_rec p =
    if O.debug.Debug_gen.cycle then eprintf "  pred_rec, node %a\n%!" debug_node p ;
    if p == m then true
    else if E.is_ext p.edge || p.next == n then false
    else do_rec p.next in
  do_rec n.next

let find_prev_code_write n =
  let rec do_rec m =
    if O.debug.Debug_gen.cycle then
      eprintf "find_prev_code_write, n=%a m=%a\n%!"
        debug_node n debug_node m ;
    let e = m.evt in
    match e.loc,E.safe_dir m.edge with
    | Code c,Some W ->
        (* Avoid the case where the cachesync is po-before the code write... *)
        begin if po_pred n m then raise Not_found end ;
        c
    | _,_ ->
        let m = m.prev in
        if m == n then raise Not_found
        else do_rec m in
  do_rec n


let find_edge p = find_node (fun n -> p n.edge)
let find_edge_prev p = find_node_prev (fun n -> p n.edge)

let non_insert_store e = not (E.is_insert_store e.E.edge)
let find_non_insert_store m = find_edge non_insert_store m
let find_non_insert_store_prev m = find_edge_prev non_insert_store m

let non_pseudo e = E.is_non_pseudo e.E.edge
let find_non_pseudo m = find_edge non_pseudo m
let find_non_pseudo_prev m = find_edge_prev non_pseudo m

let edge_source n =
  if n.exception_source == nil then n else n.exception_source


(* generic scan *)
  let fold f m k =
    let rec fold_rec n k =
      let k = f n k
      and nxt = n.next in
      if nxt == m then k
      else fold_rec nxt k in
    fold_rec m k

  let iter f m = fold (fun n () -> f n) m ()

(* Get size (as integers) from annotations *)

  let as_integers n = match n.evt.loc with
      | Data loc ->
         begin
           match E.as_integers n.edge with
           | Some sz -> Some (loc,sz)
           | None -> None
         end
      | Code _ -> None

  let get_wide_list ns =
    List.fold_left
      (fun k n ->
        match as_integers n with
        | Some (_,n) -> max n k
        | None -> k)
    0 ns

  let get_wide m =
    let widths = fold
      (fun n k ->
        match as_integers n with
        | Some (loc,sz) ->
           let sz0 = StringMap.safe_find 0 loc k in
           StringMap.add loc (max sz0 sz) k
        | None-> k)
    m StringMap.empty in
    (* Fresh physical locations have the same extent as their virtual location. *)
    fold
      (fun n k -> match n.evt.loc,n.evt.pa with
      | Data loc,Data pa when do_kvm && StringMap.mem loc widths ->
          let sz = StringMap.find loc widths in
          StringMap.add pa (max sz (StringMap.safe_find 0 pa k)) k
      | _ -> k)
      m widths

  (* Map a size annotation to the cell index.
     Return the residual annotation after selecting the cell,
     - `w4` over `int32_t` selects cell 1, (1, None)
     - `w4` over `int64_t` and `fullmixed` selects cell 0, but keep the atom
        for the mixed access (0, Some `w4`) *)
  let split_access_atom atom =
    match E.get_access_atom atom with
    | Some (_,o) ->
        let cell_idx = o / MachSize.nbytes O.naturalsize in
        let atom = if cell_idx = 0 then atom else None in
        cell_idx,atom
    | None -> 0,atom

  let is_pair n = match n.evt.loc with
      | Data loc ->
         if E.is_pair n.edge ||
            match E.get_access_atom n.evt.atom with
            | Some (sz,_) -> sz = O.naturalsize
            | None -> false
         then Some loc
         else None
      | Code _ -> None

  let get_pair m =
    fold
      (fun n k ->
        match is_pair n with
        | Some loc -> StringSet.add loc k
        | None -> k)
      m StringSet.empty

(* Add events in nodes *)

module Env = Map.Make(String)

let variable_counter = ref 0

let make_variable () =
  let new_loc = match !variable_counter with
  | n when n <= 2 -> String.make 1 (Char.chr (Char.code 'x' + n))
  | n when n < 26 -> String.make 1 (Char.chr (Char.code 'a' + n - 3))
  | n -> sprintf "x%02i" (n - 26) in
  incr variable_counter;
  new_loc

let reset_variable_counter () = variable_counter := 0

let next_loc e (lab0,vs) = match E.is_fetch e with
| true -> Code (sprintf "Lself%02i" lab0),(lab0+1,vs)
| _ -> Code.Data (make_variable ()),(lab0,vs)

let same_loc e = Code.is_same_loc @@ E.loc_sd e

let diff_loc e = Code.is_diff_loc @@ E.loc_sd e

let same_proc e = E.get_ie e = Int
let diff_proc e = E.get_ie e = Ext
let int_com e = match e.E.edge with
  | E.Communication (_,Int) -> true
  | _ -> false


(* Coherence definition *)

module CoSt = struct

  module M =
    MyMap.Make
      (struct type t = E.SIMD.atom Code.bank let compare = compare end)

  type t = { map : int M.t;
             access_tag : int;
             (* Track each physical address and its current value. *)
             env : Value.v array Code.LocMap.t;
             pte_value : Value.pte;
             (* - Irr, checks both
                - Dir R, only checks read
                - Dir W, only checks write
                - NoDir, no need to check *)
             check_fault : Code.extr;
             check_value : bool;
             machine_feature: StringSet.t;
             physical_address : Code.loc }

  let create init_value access_tag sz pte_value check_value check_fault machine_feature
      physical_address =
    let map = List.fold_left (fun acc bank -> M.add bank 0 acc) M.empty
                  [Tag; CapaTag; CapaSeal; ] |> M.add Ord init_value in
    let env =
      Code.LocMap.singleton physical_address
        (Array.make (if sz <= 0 then 1 else sz) (Value.from_int init_value)) in
    { map; access_tag; env; pte_value; check_fault; check_value; machine_feature;
      physical_address }

  let find_no_fail key map =
    try M.find key map with Not_found -> assert false

  let get_co st bank = Value.from_int (find_no_fail bank st.map)

  let set_co st bank v =
    let b = match bank with VecReg _ -> Ord | _ -> bank in
    { st with map=M.add b v st.map; }

  let get_access_tag st = st.access_tag
  let set_access_tag st access_tag = {st with access_tag;}

  let get_cell st = Array.copy (Code.LocMap.find st.physical_address st.env)

  let set_cell st co_cell =
    {st with env=Code.LocMap.add st.physical_address co_cell st.env;}

  let get_physical_address st =
    Code.Data (Value.get_physical_address st.pte_value)

  let update_physical_address st physical_address n =
    let st = {st with physical_address; check_value=true;} in
    let cell = get_cell st in
    n.evt <- {n.evt with cell; v=cell.(0)};
    st

  let add_physical_address st physical_address init_value n =
    let co_cell =
      Array.make (Array.length (get_cell st)) (Value.from_int init_value) in
    let env = Code.LocMap.add physical_address co_cell st.env in
    let st = update_physical_address {st with env;} physical_address n in
    set_co st Ord init_value

  (* Assume node `n` is a memory store event,
     assign a written value to `n`*)
  let update_cell_on_write st n =
    let e = n.evt in match e.bank with
    | Ord|Pair -> begin
       let idx,atom = split_access_atom e.atom in
       let co_cell = get_cell st in
       let old = co_cell.(idx) in
       let cell2 =
         match n.prev.edge.E.edge with
         | E.Rmw rmw ->
           let old = E.extract_value old n.prev.evt.atom in
           E.compute_rmw rmw old e.v
         | _ -> e.v in
       begin
         match e.bank with
         | Ord ->
            co_cell.(idx) <- E.overwrite_value old atom cell2
         | Pair -> (* No Rmw for pairs *)
            let width = Value.from_int ((Value.to_int e.v) - 1) in
            co_cell.(0) <- E.overwrite_value old e.atom width;
            let old = co_cell.(0) in
            co_cell.(1) <- E.overwrite_value old e.atom e.v
         | _ -> assert false
       end ;
       {e with cell=co_cell;},set_cell st co_cell
    end
    | _ -> e,st


 (* Record a new `pte_value`, and set `check_fault` *)
  let set_pte_value st check_fault pte_value = { st with pte_value; check_fault }

  let get_pte_value st = st.pte_value

  let get_check_value st = st.check_value

  let set_check_fault st = {st with check_fault = Irr }

  (* Check if `pte_val` might fault *)
  let label_pte_fault dir pte_val =
    Some (make_fault (Value.can_fault dir pte_val))

  (* Helper function returns a fresh label and a boolean for if it should fault,
     if a fault check is needed. Otherwise return `None`. *)
  let fault_update st dir tag =
    let unset_check_fault st = {st with check_fault = NoDir } in
    let pte_val = get_pte_value st in
    match st.check_fault,dir with
    | _,_ when do_no_fault -> None,unset_check_fault st
    | NoDir,_ -> None,st
    | Irr,R when do_kvm ->
        label_pte_fault dir pte_val,{st with check_fault = Dir W}
    | Irr,W when do_kvm ->
        label_pte_fault dir pte_val,{st with check_fault = Dir R}
    | Dir W,W | Dir R,R when do_kvm ->
        label_pte_fault dir pte_val,unset_check_fault st
    | Dir R,W | Dir W,R when do_kvm ->
        None,st
    | _,R when do_store_only ->
        None,st
    | _,_ when do_memtag ->
      Some (make_fault (tag <> Value.to_int (get_co st Tag))),st
    | _,_ when do_morello ->
      Some (make_fault false),st
    | _,_ -> None,unset_check_fault st

  let implicit_pte_update st dir =
    match Value.implicitly_set_pteval dir st.machine_feature st.pte_value with
    | Some (check_fault,pte_value) -> set_pte_value st check_fault pte_value
    | None -> st

  let set_tcell st e = match e.bank with
    | Tag ->
       {e with tcell=[| e.v; |];},st
    | _ -> e,st

  let next_co st bank =
   match bank with
   | VecReg n ->
      let v = find_no_fail Ord st.map in
      { st with map=M.add Ord (v+E.SIMD.nregs n) st.map; }
   | _ ->
      let v = find_no_fail bank st.map in
      { st with map=M.add bank (v+1) st.map; }

  let step_simd st n =
    let fst = find_no_fail Ord st.map in
    let lst = fst+E.SIMD.nregs n in
    let new_co_cell = get_cell st |> Array.map Value.to_int
                      |> E.SIMD.step n fst
                      |> Array.map Value.from_int in
    set_cell { st with map=M.add Ord lst st.map; } new_co_cell
end

(* Decide the initial pte value. *)
let pte_val_init ns loc =
  match loc with
    | Code.Data loc when do_kvm ->
      let atom_list = List.filter_map
        ( fun node -> node.evt.atom ) ns in
      Value.init_pte loc atom_list
    | _ -> pte_default

let access_tag_init init ns =
  let _,access_tag =
    List.fold_left
      (fun (tag,access_tag) n ->
        match n.evt.bank,n.evt.dir with
        | Tag,Some W ->
            let tag = tag+1 in
            tag,(if Value.is_tag_fault n.evt.atom then tag else access_tag)
        | _ -> tag,access_tag)
      (init,init) ns in
  access_tag

(****************************)
(* Add events in edge cycle *)
(****************************)

(* Put directions into edge component of nodes, for easier access *)

let rec next_dir m = match m.next.evt.dir with
| None -> next_dir m.next
| Some d -> d

let patch_edges n =
  let rec do_rec m =
    let source,edge,set_source =
      if m.exception_source == nil then m,m.edge,true
      else
        m.exception_source,
        {m.edge with E.a1=m.exception_source.evt.atom},
        E.dir_src m.edge = Irr in
    let e = match source.evt.dir with
    | None -> edge
    | Some d ->
        let edge = E.set_tgt (next_dir m) edge in
        if set_source then E.set_src d edge else edge in
    m.edge <- e ;
    if m.next != n then do_rec m.next in
  do_rec n

(* Set directions of events *)

let is_rmw_edge e = match e.E.edge with
| E.Rmw _ ->true
| _ -> false

let is_rmw d e = match d with
| R -> is_rmw_edge e.edge
| W -> is_rmw_edge e.prev.edge

let remove_store n0 =
  let n0 =
    try find_non_insert_store n0
    with Not_found -> Warn.user_error "I cannot believe it" in
  let rec do_rec m =
    begin
      match m.edge.E.edge with
      | E.Store ->
         let prev = find_non_insert_store_prev m
         and next = find_non_insert_store m in
         prev.next <- next ;
         next.prev <- prev ;
         m.evt <- { m.evt with dir = Some W; } ;
         next.store <- m
      | E.Node W -> (* Also remove isolated W nodes, before computing values *)
         let prev = m.prev
         and next = m.next in
         prev.next <- next ;
         next.prev <- prev
      | _ -> ()
    end ;
    if m.next != n0 then do_rec m.next in
  do_rec n0 ;
  n0

let remove_exception_edges n0 =
  let get_exception_handler n = match n.edge.E.edge with
    | E.Exception exception_handler -> Some exception_handler
    | _ -> None in
  let n0 =
    try find_node (fun n -> get_exception_handler n = None) n0
    with Not_found -> Warn.fatal "Cycle contains only exception edges" in
  fold
    (fun n () -> match get_exception_handler n with
      | Some exception_handler ->
        let annotated = find_non_pseudo n.next in
        annotated.exception_handlers <-
          annotated.exception_handlers @ [exception_handler] ;
        n.prev.next <- n.next ;
        n.next.prev <- n.prev
      | None -> ())
    n0 () ;
  n0

let set_exception_sources n0 =
  (* Eret retries the faulting instruction, hence its following edge starts
     from that instruction rather than from the last handler event. *)
  let find_exc_enter n =
    try Some (find_node_prev
      (fun n -> match n.edge.E.edge with
        | E.Exception ExcEnter -> true
        | E.Exception (Eret|EretNext) -> raise Not_found
        | _ when E.is_ext n.edge -> raise Not_found
        | _ -> false)
      n.prev)
    with Not_found -> None in
  iter
    (fun n -> match n.edge.E.edge with
      | E.Exception Eret ->
          begin match find_exc_enter n with
          | Some enter ->
              let fault_site = find_non_pseudo enter.next
              and outgoing = find_non_pseudo n.next in
              outgoing.exception_source <- fault_site
          | None -> ()
          end
      | _ -> ())
    n0

 let set_dir n0 =
  iter
    (fun m ->
      if non_insert_store m.edge then begin
        let cur_d =
          if m.exception_source == nil then E.dir_src m.edge else Irr in
        let p = find_non_insert_store_prev m.prev in
(*    eprintf "p=%a, m=%a\n" debug_node p debug_node m; *)
        let prev_d = E.dir_tgt p.edge in
        let dir = match prev_d,cur_d with
        | Irr,Irr ->
            Warn.fatal "Ambiguous direction %s %s"
              (E.pp_edge p.edge) (E.pp_edge m.edge)
        | (Dir d,Irr)|(Irr,Dir d) -> d
(*      | Dir W,Dir R when is_rmw W m -> R  *)
        | Dir d1,Dir d2 ->
            if d1=d2 then d1
            else
              Warn.fatal "Impossible direction %s[%s] %s[%s]"
                (str_node p) (pp_extr prev_d) (str_node m) (pp_extr cur_d)
        | (NoDir,_)|(_,NoDir) -> assert false in
        let atom =
          let a2 = p.edge.E.a2 and a1 = m.edge.E.a1 in
          if m.exception_source != nil then a2
          else
              if E.compare_atomo a1 a2 = 0 then a1
              else
                if a1 = None && E.is_ext p.edge then a2
                else if a2 = None &&  E.is_ext m.edge then a1
                else
                  Warn.fatal "Impossible atomicity %s %s"
                    (E.pp_edge p.edge) (E.pp_edge m.edge) in
        let rmw = is_rmw dir m in
        m.evt <- { m.evt with dir=Some dir; atom; rmw}
      end)
    n0 ;
  patch_edges n0 ;
  if O.debug.Debug_gen.cycle then begin
    eprintf "DIRECTIONS\n" ;
    debug_cycle stderr n0
  end


(***************************)
(* Set locations of events *)
(***************************)

let is_read_same_fetch m =
    let check n = (n != m && (loc_compare n.evt.loc  m.evt.loc) = 0 && n.evt.dir = Some R &&
                  (E.is_ifetch n.edge.E.a1)) in
    try ignore (find_node_prev (fun n -> check n) m); true
    with Not_found -> false

  let check_fetch n0 =
    let rec do_rec m =
      (* ensure Instr read is followed or preceded by plain read to same location*)
      begin match m.evt.loc, m.evt.dir with
        | Code.Code _, Some R when (E.is_ifetch m.edge.E.a1) ->
            if is_read_same_fetch m then begin
              Warn.user_error "Multiple ifetch reads to same code location [%s]" (str_node m)
              end;
        | Code.Code _, Some R when not (E.is_ifetch m.edge.E.a1) ->
            if not (is_read_same_fetch m) then begin
             Warn.user_error "Reading from label that doesn't exist [%s]" (str_node m)
            end;
        | Code.Code _, Some W when (E.is_ifetch m.edge.E.a1) ->
          Warn.user_error "Writing non-instruction value to code location: [%s]" (str_node m)
        | _ -> ();
        end;
        if m.next != n0 then do_rec m.next in
  do_rec n0

(* Loc is changing *)
let set_diff_loc st n0 =
  let rec do_rec st p m =
    let loc,st =
      if same_loc p.edge then begin
        (edge_source p).evt.loc,st
      end
    else
      let n1 = try
        find_node
          (fun n -> (if not (same_loc n.prev.edge) then raise Not_found); E.is_ifetch n.edge.E.a1 ) m.next
        with Not_found -> try
          find_node_prev
            (fun n -> (if not (same_loc n.edge) then raise Not_found); E.is_ifetch n.edge.E.a2 ) m.prev
        with Not_found ->  m in
      next_loc n1.edge st in
    m.evt <- { m.evt with loc=loc; pa=loc; bank=E.atom_to_bank m.evt.atom; } ;
(*    eprintf "LOC SET: %a [p=%a]\n%!" debug_node m debug_node p; *)
    if m.store != nil then begin
      m.store.evt <-
        { m.store.evt with loc=loc; pa=loc; bank=Ord; }
    end ;
    if m.next != n0 then do_rec st p.next m.next
    else begin
      if m.evt.loc = n0.evt.loc then
        Warn.fatal "Cannot get changing loc accros %s\n"
          (E.pp_edge m.edge) ;
      st
    end in
  let p = n0.prev in
  assert (not (same_loc p.edge)) ;
  do_rec st p n0

(* Loc is not changing *)
let set_same_loc st n0 =
  let n1 =
    try find_node (fun n -> E.is_com n.edge) n0
    with Not_found -> n0 in
  let loc,st = next_loc n1.edge st in
  let rec do_rec m =
    m.evt <- { m.evt with loc=loc; pa=loc; bank=E.atom_to_bank m.evt.atom; } ;
    if m.store != nil then begin
      m.store.evt <-
        { m.store.evt with loc=loc; pa=loc; bank=Ord; }
    end ;
    if m.next != n0 then do_rec m.next in
  do_rec n0 ;
  st

(* For each contiguous elements to location `x` in the input,
  group those elements, accumulating through `ns`. *)
let rec group_rec x ns = function
  | [] -> [x,List.rev ns]
  | (y,n)::rem ->
      if Code.loc_compare x y = 0 then group_rec x (n::ns) rem
      else (x,List.rev ns)::group_rec  y [n] rem

let group = function
  | [] -> []
  | (x,n)::rem -> group_rec x [n] rem

let by_loc xvs =
  group xvs
  |> List.stable_sort (fun (x,_) (y,_) -> Code.loc_compare x y)
  |> group

let check_cycle c =
  iter
    (fun n ->
      match n.edge.E.edge with
      | E.Node _ ->
        let p = find_non_insert_store_prev n.prev in
        let next = find_non_insert_store n.next in
        begin match p.edge.E.edge,next.edge.E.edge with
        | E.Node _,_ ->
          Warn.fatal "Double 'Node' pseudo edge %s %s"
            (E.pp_edge p.edge) (E.pp_edge n.edge)
        | _,E.Node _ ->
          Warn.fatal "Double 'Node' pseudo edge %s %s"
            (E.pp_edge n.edge) (E.pp_edge next.edge)
        | _ when not (E.is_ext p.edge && E.is_ext next.edge) ->
          Warn.fatal "Node pseudo edge %s appears in-between  %s..%s (one neighbour at least must be an external edge)"
            (E.pp_edge n.edge) (E.pp_edge p.edge) (E.pp_edge next.edge)
        | _ -> ()
        end
      | E.Exception _ -> ()
      | E.Insert _ ->
        let p = find_non_pseudo_prev n.prev in
        begin match p.edge.E.edge with
        | E.Communication (Rf,Ext) | E.Communication (Fr,Ext) ->
          Warn.fatal "Insert pseudo edge %s appears after external communication edge %s"
            (E.pp_edge n.edge) (E.pp_edge p.edge)
        | _ -> ()
        end
      | edge when E.is_dp_data edge && n.next.evt.dir = Some R &&
                   not n.next.evt.rmw ->
          Warn.fatal "Data dependency to a read must be followed by an RMW"
      | _ -> ())
    c ;
  (* Check that ExcEnter and return edges form well-formed handler sequences,
     with at most one exception handler per process. *)
  let check_exception_edges c =
    let get_exception_handler n = match n.edge.E.edge with
      | E.Exception exception_handler -> Some exception_handler
      | _ -> None in
    iter
      (fun n -> match n.exception_source != nil,E.dir_src n.edge with
        | true,Dir d when n.exception_source.evt.dir <> Some d ->
            Warn.fatal "Impossible direction %s[%s] %s[%s]"
              (str_node n.exception_source) (pp_extr (Dir d))
              (str_node n) (pp_extr (E.dir_src n.edge))
        | true,(Irr|NoDir|Dir _)|false,_ -> ())
      c ;
    let first_exc_enter =
      try (find_node (fun n -> E.is_ext n.edge) c).next
      with Not_found -> try find_node (fun n -> get_exception_handler n = Some ExcEnter) c
      with Not_found -> c in
    let in_handler,_ = fold
      (fun n (in_handler,has_handler) ->
        let exception_handler = get_exception_handler n
        and is_external_comm = E.is_ext n.edge in
        match in_handler,has_handler,exception_handler,is_external_comm with
        | false,false,Some ExcEnter,_ -> true,true
        | false,true,Some ExcEnter,_ ->
            Warn.user_error
              "Only one exception handler is allowed per process."
        | false,_,(Some Eret|Some EretNext),_ ->
            Warn.user_error
              "Exception-handler return without a preceding ExcEnter."
        | true,_,Some ExcEnter,_ ->
            Warn.user_error "Nested ExcEnter is not allowed."
        | true,_,Some EretNext,_ ->
            let next = find_non_pseudo n.next in
            if E.is_com next.edge then
              Warn.user_error
                "EretNext must be followed by an instruction in the same process." ;
            false,true
        | true,_,Some Eret,_ -> false,true
        | _,_,None,true -> false,false
        | false,_,None,false -> false,has_handler
        | true,_,None,false -> true,has_handler)
      first_exc_enter (false,false) in
    if in_handler then
      Warn.user_error
        "ExcEnter must end with Eret, EretNext, or a communication edge." in
  check_exception_edges c ;
  (* Collect all the rmw edges, organise by location
     and then check if all the rmw edges per locations are valid *)
  fold ( fun n lst ->
    match n.edge.E.edge with
    | E.Rmw rmw ->
      (* Encode the mixed size access into location, so reuse `by_loc` function.
         This allows atomic operations on different bytes of a location. *)
      let access_suffix = match E.get_access_atom n.edge.E.a1 with
      | Some (sz, offset) -> (sprintf "%s%d" (MachSize.pp_short sz) offset)
      | None -> "" in
      let loc = match n.evt.loc with
      | Data s -> Data (s ^ access_suffix)
      | Code _ -> Warn.fatal "RMW edge on a code location is not possible" in
      (loc,rmw)::lst
    | _ -> lst
  ) c []
  (* group all the RMW events by locations *)
  |> by_loc
  (* check if there exists invalid RMW events for a location *)
  |> List.exists (fun e -> not @@ E.is_valid_rmw @@ List.flatten @@ snd e)
  |> ( fun exist_invalid_rmw -> if exist_invalid_rmw then
    Warn.fatal "There are two `Amo.St*` of the same type on the same location. A cycle will not form due to commutativity." )



(* Set the values of write events *)

  (* Split the cycle into segments, each contains
     events for the same location *)
  let split_by_loc n =
    let rec do_rec m =
      let r =
        if m.next == n then begin
          assert (m.evt.loc <> m.next.evt.loc) ;
          [[]]
        end else do_rec m.next in
      if m.evt.loc =  m.next.evt.loc then match r with
      | ms::rem -> (m::ms)::rem
      | [] -> assert false
      else [m]::r in
    do_rec n

  let split_one_loc n =
    let rec do_rec m =
      m::
      if m.next == n then []
      else do_rec m.next in
    [do_rec n]

  let exist_plain_value_write ns =
      List.exists
      ( fun n -> match n.evt.bank,n.evt.dir with
      |(Ord|Tag|CapaTag|CapaSeal|VecReg _|Pair|Instr),Some W -> true
      |_ -> false ) ns

  let exist_fault_related_write ns =
    List.fold_left ( fun acc n ->
      let next = match n.evt.bank,n.evt.dir with
        | Tag,Some W
        | Ord,_
        | Pte,Some W -> Value.need_check_fault n.evt.atom
        | _ -> NoDir in
      match acc,next with
      | _,Irr | Irr, _
      | Dir W,Dir R | Dir R,Dir W -> Irr
      | NoDir,n | n,NoDir -> n
      | Dir W,Dir W -> Dir W
      | Dir R,Dir R -> Dir R
    ) NoDir ns

  let tr_value e v = E.tr_value e.atom v

  let sync_physical_address st n =
    if do_kvm then n.evt <- {n.evt with pa=CoSt.get_physical_address st;}

  let fresh_physical_address init_env next_value st n =
    match n.evt.loc with
    | Code.Data _ ->
        let address = make_variable () in
        let next_value = next_value+4 in
        let init_env = (address,Value.from_int next_value)::init_env in
        let st =
          CoSt.add_physical_address st (Code.Data address) next_value n in
        init_env,next_value,st,address
    | Code.Code _ -> Warn.fatal "Code location has no pte value."

  let set_pte_write_val init_env next_value st n check_value =
    let init_env = ref init_env
    and next_value = ref next_value
    and st = ref st in
    let pte_val = CoSt.get_pte_value !st in
    let pte_val =
      E.set_pteval n.evt.atom pte_val
        (fun () ->
          let new_env,new_next_value,new_st,address =
            fresh_physical_address !init_env !next_value !st n in
          init_env := new_env;
          next_value := new_next_value;
          st := new_st;
          address) in
    let check_fault = Value.need_check_fault n.evt.atom in
    let st = CoSt.set_pte_value !st check_fault pte_val in
    let v = Value.from_pte pte_val in
    n.evt <- {n.evt with v; check_value};
    !init_env,!next_value,st

  let set_write_val_ord st n =
    let st = CoSt.next_co st Ord in
    let v = CoSt.get_co st Ord in
    if v = n.evt.v then
      Warn.fatal "Updated value remains the same. An issue should be reported.";
    let idx,_ = split_access_atom n.evt.atom in
    let v = if idx = 0 then tr_value n.evt v else v in
    n.evt <- { n.evt with v; } ;
    (* Writing Ord resets morello tag *)
    let st = CoSt.set_co st CapaTag evt_null.ctag in
    let e,st = CoSt.update_cell_on_write st n in
    n.evt <- e ;
    st

  let set_read_individual_v n cell check_value =
    let e = n.evt in
    let idx,atom = split_access_atom e.atom in
    let v = E.extract_value cell.(idx) atom in
  (* eprintf "SET READ: cell=0x%x, v=0x%x\n" cell v ; *)
    let e = { e with v=v; cell=[|v|]; check_value } in
    n.evt <- e
  (* eprintf "AFTER %a\n" debug_node n *)

  let set_read_pair_v n cell check_value =
    let e = n.evt in
    let v0 = E.extract_value cell.(0) e.atom
    and v1 = E.extract_value cell.(1) e.atom in
    let e = { e with v=v0; cell=[|v0;v1|]; check_value } in
    n.evt <- e

  let set_values_for_location init_env next_value st nss =
    let init_env = ref init_env
    and next_value = ref next_value in
    let _,st = List.fold_left ( fun (next_x_ok, st) n ->
    (* Update the `cell` in `st` if there is a `.store *)
      let st = if n.store == nil then st else
        let st = set_write_val_ord st n.store in
        sync_physical_address st n.store;
        st in
      (* Update tag and instruction value in `st` no matter `W`, `R` etc. *)
      (* TODO: potentially rework the if-elseif-else here as it is confused *)
      begin if Code.is_data n.evt.loc then
        begin if do_memtag then
          let tag = match n.evt.bank with
            | Tag -> Value.to_int (CoSt.get_co st Tag)
            | _ -> CoSt.get_access_tag st in
          n.evt <- { n.evt with tag; }
        else if do_morello then
          let ord = Value.to_int (CoSt.get_co st Ord) in
          let ctag = Value.to_int (CoSt.get_co st CapaTag) in
          let cseal = Value.to_int (CoSt.get_co st CapaSeal) in
          n.evt <- { n.evt with ord; ctag; cseal; }
        end
 (*
          else if do_neon then (* set both fields, it cannot harm *)
            let ord = get_co st Ord in
            let v = get_co st VecReg in
            let vecreg = [|v;v;v;v;|] in
            n.evt <- { n.evt with ord=ord; vecreg=vecreg; }
 *)
      end ;
      (* END of `if Code.is_data n.evt.loc` *)
      let bank = n.evt.bank in
      let check_value =
        Some ( ( E.is_com n.prev.edge
               || E.is_com n.edge
               (* Add a check for the read generated by a CAS
                  to ensure that the CAS was successful *)
               || n.evt.rmw )
            && CoSt.get_check_value st) in
      let cell = CoSt.get_cell st in
      (* For a read-modify-write, preserve any label assigned while processing
         the read. *)
      let fault_update_without_rmw st =
        if n.evt.rmw then n.evt.check_fault,st else CoSt.fault_update st W n.evt.tag in
      let next_x_ok,st = match n.evt.loc,n.evt.dir,bank with
      | Data _,Some W,Instr ->
        Warn.fatal "instruction annotation on a data location is not possible"
      | Data _,Some W,Ord ->
        let st = set_write_val_ord st n in
        let st = CoSt.implicit_pte_update st W in
        let check_fault, st =
          if do_morello then None, st
          else fault_update_without_rmw st in
        n.evt <- { n.evt with check_fault; check_value; };
        (next_x_ok, st)
      | Data _,Some W,Pair ->
        (* Same code as for Ord, however notice that
           CoSet.set_cell has a case for pairs.
           However increment of current value is by 2 *)
        let cell = CoSt.get_cell st in
        assert (Array.length cell>=2) ;
        let st = CoSt.next_co st Ord in (* Pre-increment *)
        let st = set_write_val_ord st n in
        let st = CoSt.implicit_pte_update st W in
        let check_fault, st = fault_update_without_rmw st in
        n.evt <- { n.evt with check_fault; check_value; };
        (next_x_ok, st)
      | Data _,Some W,Tag ->
        let st = CoSt.next_co st bank in
        let v = CoSt.get_co st bank in
        let st = CoSt.set_access_tag st
            (if Value.is_tag_fault n.evt.atom then n.evt.tag else Value.to_int v) in
        let st = CoSt.set_check_fault st in
        n.evt <- { n.evt with v = v; check_value; } ;
        let e,st = CoSt.set_tcell st n.evt in
        n.evt <- e ;
        (next_x_ok, st)
      | Data _,Some W,(CapaTag|CapaSeal) ->
        (* in Morello, check fault on CapaTag or CapaSeal access
           if it is followed by a depend address edge *)
        let check_fault =
          if E.is_dp_addr n.prev.edge.E.edge then
            Some (make_fault false)
          else None in
        let st = CoSt.next_co st bank in
        let v = CoSt.get_co st bank in
        n.evt <- { n.evt with v = v; check_value; check_fault} ;
        let e,st = CoSt.set_tcell st n.evt in
        n.evt <- e ;
        (next_x_ok, st)
      | Data _,Some W,VecReg a ->
        let st = CoSt.implicit_pte_update st W in
        let st = CoSt.step_simd st a in
        let cell = CoSt.get_cell st
          |> Array.map Value.to_int in
        let vecreg  = E.SIMD.read a cell
          |> List.map (List.map Value.from_int) in
        let cell = Array.map Value.from_int cell in
        let v =
          match vecreg with
          | (v::_)::_ -> v
          | _ -> assert false in
        n.evt <- { n.evt with vecreg; cell; v; check_value; } ;
        (next_x_ok, st)
      | Data _,Some W,Pte ->
        let new_env,new_next_value,st =
          set_pte_write_val !init_env !next_value st n check_value in
        init_env := new_env;
        next_value := new_next_value;
        (next_x_ok,st)
      | Code _,Some W,Instr ->
        Warn.fatal "not letting instr write happen"
      | Code _,Some W,_ ->
        n.evt <- { n.evt with check_value; } ;
        (next_x_ok, st)
      | _,Some R,(Ord|Instr) ->
        let st = CoSt.implicit_pte_update st R in
        set_read_individual_v n cell check_value;
        let check_fault, st =
          if do_morello then None, st
          (* because `rmw` is treated as both read and write,
             we should assign label to this read event.
             Here we assume write is stronger than read, except for LxSx,
             whose load and store are checked separately. Allocate both
             labels here so their order follows the instruction order. *)
          else if n.evt.rmw then
            match n.edge.E.edge with
            | E.Rmw rmw when not (E.RMW.is_one_instruction rmw) ->
              let check_fault,st = CoSt.fault_update st R n.evt.tag in
              let write_check_fault,st = CoSt.fault_update st W n.evt.tag in
              n.next.evt <- {n.next.evt with check_fault=write_check_fault};
              check_fault,st
            | _ -> CoSt.fault_update st W n.evt.tag
          else CoSt.fault_update st R n.evt.tag in
        n.evt <- { n.evt with check_fault };
        (next_x_ok, st)
      | _,Some R,Pair ->
        let st = CoSt.implicit_pte_update st R in
        set_read_pair_v n cell check_value;
        let check_fault, st = CoSt.fault_update st R n.evt.tag in
        n.evt <- { n.evt with check_fault };
        (next_x_ok, st)
      | _,Some R,VecReg a ->
        let st = CoSt.implicit_pte_update st R in
        let cell = Array.map Value.to_int cell in
        let v = E.SIMD.read a cell
          |> E.SIMD.reduce
          |> Value.from_int in
        let check_fault, st = CoSt.fault_update st R n.evt.tag in
        n.evt <- { n.evt with v=v ; vecreg=[]; bank=Ord; check_value; check_fault ; };
        (next_x_ok, st)
      | _,Some R,Tag ->
        n.evt <- { n.evt with v = CoSt.get_co st bank; check_value; };
        (next_x_ok, st)
      | _,Some R,(CapaTag|CapaSeal) ->
        (* in Morello, check fault on CapaTag or CapaSeal access
           if it is followed by a depend address edge *)
        let check_fault =
          if E.is_dp_addr n.prev.edge.E.edge then
            Some (make_fault false)
          else None in
        n.evt <- { n.evt with v = CoSt.get_co st bank; check_value; check_fault };
        (next_x_ok, st)
      | _,Some R,Pte ->
        let pte_val = CoSt.get_pte_value st in
        let v = Value.from_pte pte_val in
        n.evt <- { n.evt with v; };
        (next_x_ok, st)
      | _,None,_ -> (next_x_ok, st)
      in
      sync_physical_address st n;
      next_x_ok,st
      ) (* END of the function applying to `fold_left` *) (false,st) nss in
    !init_env,!next_value,st

  let set_values_for_locations nss =
    (* `initptes` contains the initial pte values, if they are non-default *)
    let initvals,vs =
      List.fold_left
        (fun (env,vs as r) ns ->
          match ns with
          | [] -> r
          | n::_ ->
              (* Assume all node in `ns` is the same location as `n`,
                 process the nodes in list `ns` for the location `loc` *)
              let loc = n.evt.loc in
              let sz = get_wide_list ns in
              let init_val = if do_kvm then 1 else O.init_value in
              let pte_val = pte_val_init ns loc in
              let access_tag = access_tag_init 0 ns in
              (* Since it is a cycle, the initial value of `check_value`
                 and `check_fault` depend on if there are write to
                 the variable and pte respectively. *)
              let check_value = exist_plain_value_write ns in
              let check_fault = exist_fault_related_write ns in
              let machine_feature =
                List.fold_left
                  ( fun acc n ->
                    StringSet.union acc (E.get_machine_feature n.edge)
                  ) StringSet.empty ns in
              let init_st =
                CoSt.create init_val access_tag sz pte_val check_value check_fault
                  machine_feature loc in
              let env = if init_val = 0 then env
                        else (Code.as_data loc,Value.from_int init_val)::env in
              (* Add pte initial values when kvm and the value is not default *)
              let env = if (not do_kvm) || is_pte_default loc pte_val then env
                        else ((Misc.add_pte @@ Code.as_data loc),Value.from_pte pte_val)::env in
              let env,_,final_st =
                set_values_for_location env init_val init_st ns in
              let vf =
                (CoSt.get_cell final_st).(0),CoSt.get_pte_value final_st in
              env,(loc,vf)::vs )
        ([],[]) nss in
    initvals,List.rev vs

  let prepare_location_values n =
    let start_node,nss =
      try
        let start_node =
          find_node
            (fun m ->
              m.prev.evt.loc <> m.evt.loc &&
              m.next.evt.loc = m.evt.loc) n in
        start_node,split_by_loc start_node
      with
      | Not_found ->
        iter (fun n0 -> if E.is_id n0.edge.E.edge then assert false) n;
        let is_com_rmw n0 = E.is_com n0.edge || is_rmw_edge n0.edge in
        let to_com_rmw n0 = not (is_com_rmw n0.prev) && is_com_rmw n0 in
        let to_com n0 = not (E.is_com n0.prev.edge) && E.is_com n0.edge in
        (* In the case of one location, the order on searching start node is:
          - a read node, NOT preceded by a com/rmw node, is itself a com/rmw node
          - a node, preceded by a non com/rmw node, is itself a com/rmw node
          - a read node, NOT preceded by a com node, is itself a com node
          - a node, preceded by a com node, is itself a com node.
          This order ensures some consistency on the result litmus tests,
          especially when a cycle contain rmw edge.
          However in the situation with two rmw edges, the input cycle order
          still affects the result litmus, e.g. "Amo.StEor Rfe Amo.StAdd Rfe". *)
        let start_node = try find_node (fun m -> to_com_rmw m && m.evt.dir = Some R) n
        with Not_found -> try find_node (fun m -> to_com_rmw m) n
        with Not_found -> try find_node (fun m -> to_com m && m.evt.dir = Some R) n
        with Not_found -> try find_node (fun m -> to_com m) n
        with Not_found -> Warn.fatal "cannot set write values" in
        start_node,split_one_loc start_node
      | Exit -> Warn.fatal "cannot set write values" in
    let initvals,vs = set_values_for_locations nss in
    start_node,nss,initvals,vs

(* Loop over every node and set the expected value from the previous node *)
let set_dep_v nss =
  let v = List.fold_left
    (fun k ns ->
      List.fold_left
        (fun v n ->
          n.evt <- { n.evt with dep=Value.to_int v; } ;
          n.evt.v)
        k ns)
    (Value.from_int 0) nss in
  (if List.length nss > 0 then
    if List.length (List.hd nss) > 0 then
      let n = (List.hd (List.hd nss)) in
      n.evt <- { n.evt with dep=Value.to_int v; }) ;
  ()

  (* find the next node with communication but
     there are all ordinary write nodes in between. *)
  let rec find_fault_com = function
    | [] -> None
    | hd::tail ->
      if hd.evt.bank != Ord then None
      else if E.is_com hd.edge then
        match tail with
        | [] -> assert false
        | next::_ ->
          let is_write = match next.evt.dir,next.edge.E.edge with
            | Some W,_ -> true
            | Some R,E.Rmw rmw -> E.RMW.is_one_instruction rmw
            | _ -> false in
          if next.evt.bank = Ord && (do_kvm || is_write) then Some next else None
      else find_fault_com tail

  let label_exception_faults n =
    let make_handler n =
      let check_fault = match n.evt.check_fault with
        | Some check -> Some {check with state=Handler}
        | None -> Some {label=Label.next_label "L"; state=Handler} in
      n.evt <- {n.evt with check_fault} in
    fold
      (fun n () -> match n.edge.E.edge with
        | E.Exception ExcEnter -> make_handler (find_non_pseudo n.next)
        | _ -> ())
      n ()

  let propagate_fault by_loc =
    let rec iter_with_tail f l =
      match l with
      | [] -> ()
      | h::t -> f h t; iter_with_tail f t in
    (* Collect all the node that might faults *)
    List.iter
    ( fun node_list ->
      (* Propagate fault cross thread.
         If there is a fault check in
        `node`, it will find the next
        ordinary write cross thread in the `tail`,
        under the condition there is no other
        write in between. If such next ordinary
        write exists, we propagate the fault
        check to it.*)
      iter_with_tail ( fun node tail ->
        match node.evt.check_fault with
          | None -> ()
          | Some {state;_} ->
            (* circulate `tail` back to `node_list` *)
            match find_fault_com (node :: tail @ node_list) with
            | Some n ->
              if n.evt.check_fault = None then
                let check_fault = Some {label=Label.next_label "L"; state} in
                n.evt <- { n.evt with check_fault }
            | None -> ()
        ) node_list
    ) by_loc

(* zyva... *)

let finish n =
  Label.reset ();
  reset_variable_counter ();
(* Set locations *)
  let sd,n =
    let no =
      try begin
        (* Find the first external communication edge,
           hence satisfying `diff_proc`. If no such edge,
           find the first internal communication edge as the
           start point, `start_n` to process the cycle.
           This allows cycle containing only internal
           communications edges but different locations *)
        let start_n =
          try find_edge_prev diff_proc n
          with Not_found -> find_edge_prev int_com n in
        Some (find_edge_prev diff_loc start_n)
      end with Not_found -> None in
    match no with
    | Some n ->
        Diff,
        begin try find_edge same_loc n
        with Not_found -> Warn.fatal "This cycle changes location at every step" end
    | None -> Same,n in

  let _nv,_st =
    let st = 0,Env.empty in
    match sd with
    | Diff -> set_diff_loc st n
    | Same -> set_same_loc st n in

  (* Check if the cycle is valid, function may fail hence
     terminate the program *)
  check_cycle n;

  if O.debug.Debug_gen.cycle then begin
    eprintf "LOCATIONS\n" ;
    debug_cycle stderr n
  end ;
(* Set read and write values *)
  let start_node,by_loc,initvals,vs = prepare_location_values n in
  if O.debug.Debug_gen.cycle then begin
    eprintf "INITIAL VALUES: %s\n"
      (String.concat "; "
         (List.map
            (fun (loc,k) -> sprintf "%s->%s" loc (Value.pp_v k))
            initvals)) ;
    eprintf "WRITE VALUES\n" ;
    debug_cycle stderr start_node
  end ;
  propagate_fault by_loc;
  label_exception_faults start_node;
  (* Do this after fault propagation, which can add positive fault checks to
     reads. A faulting read does not produce a value to check. *)
  iter (fun n ->
    match n.evt.dir,n.evt.check_fault with
    | Some R,Some {state=Pos;_} -> n.evt <- {n.evt with check_value=Some false}
    | _ -> ()) start_node;
(* Set dependency values *)
  (if do_morello then set_dep_v by_loc) ;
  if O.debug.Debug_gen.cycle then begin
    eprintf "READ VALUES\n" ;
    debug_cycle stderr start_node ;
    eprintf "FINAL VALUES [%s]\n"
      (vs |> List.map
        ( fun (loc,(v,_pte)) -> sprintf "%s -> %s"
          (Code.pp_loc loc) (Value.pp_v v) )
        |> String.concat "," )
  end ;
  if Variant_gen.has Variant_gen.Self O.variant then check_fetch start_node;
  start_node,initvals
(* END of finish *)


(* Re-extract edges, with irelevant directions solved *)
let extract_edges n =
  let rec do_rec m =
    let k =
      if m.next == n then []
      else do_rec m.next in
    let k = m.edge::k in
    let k =
      if m.store == nil then k
      else E.plain_edge m.store.edge.E.edge::k in
    k in
  do_rec n

let find_start_proc n =
  let ext_count =
    fold ( fun n acc -> if diff_proc n.edge then acc + 1 else acc ) n 0 in
  (* Reject cycle with precisely one external edge *)
  if ext_count = 1 then Warn.fatal "only one external edge";
  let p = find_non_pseudo_prev n.prev in
  if
    diff_proc p.edge
  then p.next
  else
    try begin
      let ext_n = find_edge diff_proc n in
      try find_edge same_proc ext_n
      with Not_found -> ext_n
    end with Not_found ->
      (* in the case of no external internal edges,
         find the first internal edge *)
      let int_n = find_edge int_com n in
      (* Shift to the next node, as the returning start_proc.
         This maintain the same behaviour when there is an
         external edge as the process above, especially,
         . `find_edge same_proc ext_n`, which find the first
         internal edge after the external edge.*)
      int_n.next


let resolve_edges = function
  | [] -> Warn.fatal "No edges at all!"
  | es ->
      let c = build_cycle es in
      let c = remove_store c in
      set_exception_sources c ;
      set_dir c ;
      extract_edges c,c

let make es =
  let es,c = resolve_edges es in
  let c,initvals = finish c in
  let c = remove_exception_edges c in
  es,c,initvals

(*************************)
(* Gather events by proc *)
(*************************)


let cons_not_nil k1 k2 = match k1 with
| [] -> k2
| _::_ -> k1::k2


let find_proc t  n =
  let rec array_rec j =
    assert (j < Array.length t) ;
    list_rec j t.(j)

  and list_rec j = function
    | [] -> array_rec (j+1)
    | m::ms -> if n == m then j else list_rec j ms in
  array_rec 0

let find_back n =

  let rec find_rec k m = match m.edge.E.edge with
  | E.Back _ ->
      if k = 0 then m
      else find_next (k-1) m
  | E.Leave _ ->
      find_next (k+1) m
  | _ -> find_next k m

  and find_next k m =
    if m.next == n then Warn.fatal "Non-matching Leave/Back"
    else find_rec k m.next in
  find_rec 0 n


let merge_changes n nss =
  let t = Array.of_list nss in
  let rec do_rec m =
    match m.edge.E.edge with
    | E.Leave _ ->
        let i = find_proc t m in
        let back = find_back m.next in
        let j = find_proc t back.next in
        if i=j then Warn.fatal "Useless Leave/Back" ;
        t.(i) <- t.(i) @ t.(j) ;
        t.(j) <- [] ;
        do_next m
    | _ -> do_next m

  and do_next m = if m.next != n then do_rec m.next in

  do_rec n ;
  List.filter Misc.consp (Array.to_list t)

  let value_before v1 v2 = v1 < v2


  let proc_back ns = match ns with
  | []|[_] -> false
  | fst::rem ->
      let lst = Misc.last rem in
      let e1 = fst.evt and e2 = lst.evt in
      e1.loc = e2.loc && value_before e2 e1

  let debug_proc ns =
    String.concat " " (List.map (fun n -> sprintf "<%s>" (str_node n)) ns)

  let debug_procs nss =  List.iter (fun ns -> eprintf "%s\n" (debug_proc ns)) nss

  let split_procs n =
    let n =
      try find_start_proc n
      with Not_found -> Warn.fatal "Cannot split in procs" in
    let rec do_rec m =
      let k1,k2 =
        if m.next == n then begin
            [],[]
        end else do_rec m.next in
      if same_proc m.edge then
        m::k1,k2
      else
        [m],cons_not_nil k1 k2 in
    let k1,k2 = do_rec n in
    let nss = cons_not_nil k1 k2 in
    let nss = merge_changes n nss in
    let num_rec k =
      List.iteri (fun index ns ->
        List.iter (fun n ->
          if n.store != nil then
            n.store.evt <-  { n.store.evt with proc = index + k; };
          n.evt <- { n.evt with proc = index + k; }
        ) ns
      ) in
    num_rec 0 nss ;
    if
      not O.allow_back &&
      List.exists proc_back nss
    then Warn.fatal "Forbidden po vs. com";
    if O.debug.Debug_gen.cycle then begin
      eprintf "SPLITTED:\n" ; debug_procs nss
    end ;
    nss

(****************************)
(* Compute coherence orders *)
(****************************)


(* find changing location *)
  let find_change n =
    let rec do_rec m =
      if m.evt.loc <> m.next.evt.loc then Some m.next
      else if m.next == n then
        None
      else do_rec m.next in
    do_rec n


  let do_get_writes pbank n =
    let rec do_rec m =
      let k =
        if m.next == n then []
        else do_rec m.next in
      let e = m.evt in
      let k =  match e.dir with
      | Some W ->
          if
            E.is_node m.edge.E.edge || not (pbank m.evt.bank)
          then k else (e.loc,m)::k
      | None| Some R -> k in
      if m.store == nil then k
      else begin
        let e = m.store.evt in
        if pbank e.bank then
          (e.loc,m.store)::k
        else k
      end in
    do_rec n

  let get_ord_writes =
    let open Code in
    do_get_writes (* Not so sure about capacity here... *)
      (function Ord|Tag|VecReg _|Pair|Instr -> true | CapaTag|CapaSeal|Pte -> false)

  let get_pte_writes =
    do_get_writes (function Code.Pte -> true | _ -> false)

  let to_tagloc = function
    | Data s -> Data (Misc.add_atag s)
    | Code s -> Code (Misc.add_atag s)

  let get_tag_locs (loc,n) =
    (to_tagloc loc,n)

  let coherence_by_physical_address nodes =
    List.map (fun (_,node) -> node.evt.pa,node) nodes |> by_loc

  let get_observers n =
    let e = n.evt in
    assert (e.dir = Some W) ;
    let k = IntSet.empty in
    let k = if e.proc >= 0 then IntSet.add e.proc k else k in
    let k = match n.edge.E.edge with
    | E.Communication (Rf,_) -> IntSet.add n.next.evt.proc k
    | _ -> k in
    k

  let coherence n =
    let start_node,changes_location =
      match find_change n,O.same_loc with
      | Some start_node,_ -> start_node,true
      | None,true -> n,false
      | None,false -> Warn.fatal "Unique location" in
    let ordinary_writes = get_ord_writes start_node in
    let write_set =
        let ord_ws = coherence_by_physical_address ordinary_writes in
        (* MTE locations shadow normal locations, so we need
         * to track them separately. As we may be interested
         * in the same graph nodes, lets just duplicate and
         * label accordingly. *)
        let tag_ws =
          if do_memtag && changes_location then
            ordinary_writes |> List.map get_tag_locs |> by_loc
          else [] in
        tag_ws@ord_ws in
    List.filter_map
      (fun (loc,ns) ->
        match loc with
        | Data loc ->
            Some (loc,
            List.map
              (List.map (fun n -> n,get_observers n))
              ns)
        | Code _ -> None)
      write_set

  let last_ptes n =
    match find_change n with
    | Some n ->
        let ws = get_pte_writes n in
        let r = by_loc ws in
        List.fold_right
          (fun (loc,ns) k -> match List.flatten ns with
          | []|[_]|_::_::_::_ -> k
          | [_;n;] ->
              let p = Value.to_pte n.evt.v in
              (Misc.add_pte (Code.as_data loc),p)::k)
          r []
    | None ->  []

(* Get all shared locations/labels *)

  let get_rec get m =
    let rec do_rec k n =
      if n.next == m then k
      else
        let k = get n.evt.loc k in
        do_rec k n.next in
    let locs = do_rec [] m in
    StringSet.elements (StringSet.of_list locs)


  let get_globals ?(init=[]) m =
    let init = List.map (fun (loc,_) -> loc) init in
    let code =
      get_rec
        (fun loc k -> match loc with Data loc -> loc::k | Code _ -> k)
        m in
    StringSet.elements (StringSet.of_list (init@code))

  let get_labels m =
    get_rec
      (fun loc k -> match loc with Code loc -> loc::k | Data _ -> k)
      m

end

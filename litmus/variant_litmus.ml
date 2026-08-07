(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2019-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)
module Misc = Base.Misc


type t =
  | Self (* Self modifying code *)
  | FaultHandling of Fault.Handling.t
  | Quad (* 128 bit signed ints*)
  | Mixed (* Ignored *)
  | Vmsa  (* Checked *)
  | ETS2
  | ExS  (* Enhanced Exception Synchronization *)
  | EIS  (* Set SCTLR_EL1.EIS=1 when variant present *)
  | EOS  (* Set SCTLR_EL1.EOS=1 when variant present *)
  | Telechat (* Telechat idiosyncrasies *)
  | SVE (* Do nothing *)
  | SME (* Do nothing *)
  | MemTag           (* Memory Tagging, synonym of MTE *)
  | MTEPrecision of Precision.t (* MTE tag mismatch handling *)
  | NoInit (* Do not initialise variables *)
  | PacVersion of [`PAuth1 | `PAuth2] (* Pointer Authentication Code *)
  | NoPacKey of PAC.key (* Disable a key *)
  | FPac (* Fault on pointer authentication *)
  | ConstPacField (* Bit 55 is used to compute the VA-range in ComputePAC *)
  | Statistics (* Produce statistics (presi and kvm mode only) *)

let (mode_variants, arch_variants) : t list * t list =
  let f = function
  | Self -> Self
  | FaultHandling p -> FaultHandling p 
  | Quad -> Quad
  | Mixed -> Mixed
  | Vmsa -> Vmsa
  | ETS2 -> ETS2
  | ExS -> ExS
  | EIS -> EIS
  | EOS -> EOS
  | Telechat -> Telechat
  | SVE -> SVE
  | SME -> SME
  | MemTag -> MemTag
  | MTEPrecision p -> MTEPrecision p
  | NoInit -> NoInit
  | PacVersion t -> PacVersion t
  | NoPacKey t -> NoPacKey t
  | FPac -> FPac
  | ConstPacField -> ConstPacField
  | Statistics -> Statistics
  in
  let base_modes =
    List.map f [NoInit; Quad; Telechat; Statistics]
  and archs =
    List.map f
    [SVE; SME; Self; Mixed; Vmsa; ETS2; ExS; EIS; EOS;
     PacVersion `PAuth1; PacVersion `PAuth2; FPac; ConstPacField;
     MemTag;]
  and no_pac_keys =
    List.map
      (fun tag ->
        f (NoPacKey (PAC.parse_key (Misc.lowercase tag))))
      PAC.tags
  and mte_precisions =
    List.map (fun precision -> f (MTEPrecision precision)) Precision.all
  and fault_modes =
    List.filter_map
      (fun tag ->
        match Fault.Handling.parse (Misc.lowercase tag) with
        | Some fh -> Some (f (FaultHandling fh))
        | None -> None)
      Fault.Handling.tags
  in
  (base_modes, archs @ no_pac_keys @ mte_precisions @ fault_modes)

let compare = compare

let parse s = match Misc.lowercase s with
| "noinit" -> Some NoInit
| "quad"|"s128" -> Some Quad
| "ifetch"|"self" -> Some Self
| "mixed" -> Some Mixed
| "vmsa"|"kvm" -> Some Vmsa
| "ets2" -> Some ETS2
| "exs" -> Some ExS
| "eis" -> Some EIS
| "eos" -> Some EOS
| "telechat" -> Some Telechat
| "sve" -> Some SVE
| "sme" -> Some SME
| "pauth1" -> Some (PacVersion `PAuth1)
| "pauth2" -> Some (PacVersion `PAuth2)
| "no-key-da" -> Some (NoPacKey PAC.DA)
| "no-key-db" -> Some (NoPacKey PAC.DB)
| "no-key-ia" -> Some (NoPacKey PAC.IA)
| "no-key-ib" -> Some (NoPacKey PAC.IB)
| "fpac" -> Some FPac
| "const-pac-field" -> Some ConstPacField
| "memtag" | "mte" -> Some MemTag
| "statistics"|"stats" -> Some Statistics
| tag when Misc.is_some (Fault.Handling.parse tag) ->
  let fh = Misc.as_some (Fault.Handling.parse tag) in
  Some (FaultHandling fh)
| tag when  Misc.is_some (Precision.parse tag) ->
  let p = Misc.as_some (Precision.parse tag) in
  Some (MTEPrecision p)
| tag ->
  let len = String.length tag in
  if len > 4 then
    let sve = String.sub tag 0 4 = "sve:" in
    let sme = String.sub tag 0 4 = "sme:" in
    if sve || sme then
      Warn.warn_always "Ignoring vector length setting %s" tag ;
    if sve then
      Some SVE
    else if sme then
      Some SME
    else None
  else None

let pp = function
  | NoInit -> "noinit"
  | Self -> "self"
  | Mixed -> "mixed"
  | Quad -> "s128"
  | Vmsa -> "vmsa"
  | ETS2 -> "ets2"
  | ExS -> "exs"
  | EIS -> "eis"
  | EOS -> "eos"
  | Telechat -> "telechat"
  | FaultHandling p -> Fault.Handling.pp p
  | SVE -> "sve"
  | SME -> "sme"
  | PacVersion `PAuth1 -> "pauth1"
  | PacVersion `PAuth2 -> "pauth2"
  | NoPacKey PAC.DA -> "no-key-da"
  | NoPacKey PAC.DB -> "no-key-db"
  | NoPacKey PAC.IA -> "no-key-ia"
  | NoPacKey PAC.IB -> "no-key-ib"
  | FPac -> "fpac"
  | ConstPacField -> "const-pac-field"
  | MemTag -> "memtag"
  | MTEPrecision p -> Precision.pp p
  | Statistics -> "statistics"

let ok v a = match v,a with
| Self,`AArch64 -> true
| _,_ -> false

let set_fault_handling r = function
| FaultHandling p -> r := p ; true
| _ -> false

let set_mte_precision r = function
  | MTEPrecision p -> r := p; true
  | _ -> false

let set_mte_store_only _ _ = false

let set_sve_length _ _ = None
let set_sme_length _ _ = None
let check_tag tag = [tag]

let mode_tags =
  List.map pp mode_variants

let arch_tags =
  List.concat
    (List.map
       (function
         | MTEPrecision p -> [Precision.pp p; Precision.alias p]
         | v -> [pp v])
       arch_variants)

let tags = 
  mode_tags @ arch_tags


let helper_message =
  Printf.sprintf
    "<tags> mode tags={%s}; arch tags={%s}"
    (String.concat "," mode_tags)
    (String.concat "," arch_tags)

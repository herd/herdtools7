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

open Constant

module Cst = SymbConstant.Make(Int64Scalar)(AArch64PteVal)(AArch64AddrReg)(AArch64Instr.Std)
module Op = AArch64Op.Make(Int64Scalar)(ArchOp.No(Cst))

let make_va base offset =
  Virtual {default_symbolic_data with name=Symbol.Data base; offset}

let cap token payload = SSCap (SSCap.make token payload)

(* Equality and comparison must agree in both argument orders. *)
let check expected a b =
  assert (Bool.equal (Cst.eq a b) expected);
  assert (Bool.equal (Cst.eq b a) expected);
  assert (Bool.equal (Cst.compare a b = 0) expected);
  assert (Bool.equal (Cst.compare b a = 0) expected)

let () =
  let a offset = make_va "y" offset in
  let v offset = cap SSCap.Valid (a offset) in
  let i offset = cap SSCap.In_progress (a offset) in
  (* With a 4KiBb-aligned base, valid caps compare equal within a 4 KiB region.
     In-progress caps compare equal within an 8-byte region. *)
  check true (v 0) (v 8);
  check true (v 0) (v 4088);
  check false (v 0) (v 4096);
  check false (v 0) (cap SSCap.Valid (make_va "z" 0));
  check true (i 8) (i 9);
  check false (i 8) (i 16);

  (* The token distinguishes caps made from the same address. Each cap also
     compares unequal to its original address and to its numeric token. *)
  check false (v 0) (i 0);
  check false (v 0) (Symbolic (a 0));
  check false (i 0) (Symbolic (a 0));
  check false (v 0) (Cst.intToV 1);
  check false (i 0) (Cst.intToV 5);

  (* Uncap recovers the saved outgoing pointer at the start of the slot. *)
  let extracted = Op.do_op1 AArch64Op.(SS_unop Uncap) (i 9) in
  check true (Option.get extracted) (Symbolic (a 8))

let () =
  let p offset = Physical ("x",offset) in
  let v offset = cap SSCap.Valid (p offset) in
  let i offset = cap SSCap.In_progress (p offset) in
  (* The same page and slot rules apply to physical addresses. Caps made from
     PA(x) and from the virtual address x are distinct. *)
  check true (v 0) (v 8);
  check false (v 0) (v 4096);
  check false (v 0) (cap SSCap.Valid (make_va "x" 0));
  check true (i 8) (i 9);

  (* Both the cap and the physical pointer recovered by Uncap use PA notation. *)
  assert (String.equal (Cst.pp_v (v 0)) "SSCap(PA(x),valid)");
  let extracted = Option.get (Op.do_op1 AArch64Op.(SS_unop Uncap) (i 9)) in
  check true extracted (Symbolic (p 8));

/*
 * SPDX-FileCopyrightText: Copyright 2022-2023 Arm Limited and/or its affiliates <open-source-office@arm.com>
 * SPDX-License-Identifier: BSD-3-Clause
 */

/*
    type-checking-implementations.asl
    ---------------------------------

This file is a list of function signatures, inferred from usage in
shared_pseudocode.asl. No functional behaviour should be expected from this
file, as all entries are the minimum requirement to satisfy type signatures.

*/

readonly func IsFeatureImplemented(f: Feature) => boolean
begin
  return FALSE;
end;

noreturn func ReservedEncoding()
begin
  Unimplemented();
end;

func See(s: string)
begin
  print "See", s;
end;

constant NUM_PMU_COUNTERS = 123456789;

type TRBSRType of TRBSR_EL1_Type;
type PMBSRType of PMBSR_EL1_Type;
type S1PIRType of PIR_EL1_Type;
type S2PIRType of PIR_EL2_Type;
type MAIRType of bits(64);
type S1PORType of POR_EL1_Type;
type SCTLRType of SCTLR_EL1_Type;
type ESRType of ESR_EL1_Type;

// No definition provided, taking inferred type from usage in
// shared_pseudocode.asl
// Positions are complitely made up by me, Hadrien Renaud, and do not reflect
// anything real.
var EDPCSRhi: bits(32) {
  [26:3] PC,
  [2:1] EL,
  [0] NS,
};

constant NUM_VMIDBITS = 16; /* Was the value before M.c */
constant NUM_ASIDBITS = 16; /* Was the value before M.c */

var AMCG1IDR_COUNTER_MASK: integer = 0;
var AMCG1IDR_OFFSET_MASK: integer = 0;
constant NUM_AMU_CG1_MONITORS = 4; // Needed for type-checking
constant NUM_AMU_CG0_MONITORS = 4; // Needed for type-checking
constant NUM_TRC_CLAIM_TAGS: integer {0..31} = 12; // Random number
constant NUM_CTX_CMPs = 42;
var INDEX_MAX_CTX_CMP = 42;
constant NUM_BREAKPOINTS = 43; // Needs to be bigger than INDEX_MAX_CTX_CMP in at least one assert in shared_pseudocode
constant NUM_WATCHPOINTS = 42;
constant NUM_ABL_CMPs = 42;
constant NUM_ERROR_RECORDS = 42;
constant NUM_SCA_GRANULE_BYTES = 42;


// Introduced by us:
config IGNORE_TRANSLATE_ADDRESS_ASSERTION: boolean = FALSE;

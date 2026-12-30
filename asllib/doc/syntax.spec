////////////////////////////////////////////////////////////////////////////////
// Concrete syntax and AST construction for the types declared in asl.spec.
// Tokens follow Tokens.mly; grammar structure follows the ASL Reference.

// Parameterised productions from Syntax.tex.
grammar {
  // Parameterised productions
  let clist1(x : T) : list1(T) :=
    | x=x; { make_singleton_list(x) }
    | h=x; COMMA; t=clist1(x); { cons(h, t) }

  let clist0(x : T) : list0(T) :=
    | { empty_list }
    | xs=clist1(x); { xs }

  let clist2(x : T) : list1(T) := ~=x; COMMA; li=clist1(x); { cons(x, li) }

  let tclist0(x : T) : list0(T) :=
    | { empty_list }
    | xs=tclist1(x); { xs }

  let tclist1(x : T) : list1(T) :=
    | x=x; trailing_comma=syntax_option(COMMA); { make_singleton_list(x) }
    | h=x; COMMA; t=tclist1(x); { cons(h, t) }

  let plist0(x : T) : list0(T) == LPAR; xs=clist0(x); RPAR; { xs }
  let plist2(x : T) : list1(T) == LPAR; xs=clist2(x); RPAR; { xs }

  let syntax_list1(x : T) : list1(T) @math_macro \ListOne :=
    | ~=x; { make_singleton_list(x) }
    | ~=x; l=syntax_list1(x); { cons(x, l) }

  // Optional symbols and possibly-empty lists.
  let syntax_option(x : T) : option(T) @math_macro \option :=
    | { none }
    | value=x; { some(value) }

  let list(x : T) : list0(T) @math_macro \maybeemptylist :=
    | { empty_list }
    | head=x; tail=list(x); { cons(head, tail) }
}

grammar {
  %token ACCESSOR @math_macro \Taccessor
  %token AND @math_macro \Tand
  %token ARBITRARY @math_macro \Tarbitrary
  %token ARRAY @math_macro \Tarray
  %token ARROW @math_macro \Tarrow
  %token AS @math_macro \Tas
  %token ASSERT @math_macro \Tassert
  %token BAND @math_macro \Tband
  %token BEGIN @math_macro \Tbegin
  %token BEQ @math_macro \Tbeq
  %token BIT @math_macro \Tbit
  %token BITS @math_macro \Tbits
  %token BNOT @math_macro \Tbnot
  %token BOOLEAN @math_macro \Tboolean
  %token BOR @math_macro \Tbor
  %token CASE @math_macro \Tcase
  %token CATCH @math_macro \Tcatch
  %token COLLECTION @math_macro \Tcollection
  %token COLON @math_macro \Tcolon
  %token COLON_COLON @math_macro \Tcoloncolon
  %token COMMA @math_macro \Tcomma
  %token CONFIG @math_macro \Tconfig
  %token CONSTANT @math_macro \Tconstant
  %token DIV @math_macro \Tdiv
  %token DIVRM @math_macro \Tdivrm
  %token DO @math_macro \Tdo
  %token DOT @math_macro \Tdot
  %token DOWNTO @math_macro \Tdownto
  %token ELSE @math_macro \Telse
  %token ELSIF @math_macro \Telseif
  %token END @math_macro \Tend
  %token ENUMERATION @math_macro \Tenumeration
  %token EOF // End of input.
  %token EQ @math_macro \Teq
  %token EQ_EQ @math_macro \Teqop
  %token EXCEPTION @math_macro \Texception
  %token FOR @math_macro \Tfor
  %token FUNC @math_macro \Tfunc
  %token GE @math_macro \Tgeq
  %token GETTER @math_macro \Tgetter
  %token GT @math_macro \Tgt
  %token IF @math_macro \Tif
  %token IMPDEF @math_macro \Timpdef
  %token IMPL @math_macro \Tbimpl
  %token IMPLEMENTATION @math_macro \Timplementation
  %token IN @math_macro \Tin
  %token INTEGER @math_macro \Tinteger
  %token LBRACE @math_macro \Tlbrace
  %token LBRACKET @math_macro \Tlbracket
  %token LE @math_macro \Tleq
  %token LET @math_macro \Tlet
  %token LLBRACKET @math_macro \Tllbracket
  %token LOOPLIMIT @math_macro \Tlooplimit
  %token LPAR @math_macro \Tlpar
  %token LT @math_macro \Tlt
  %token MINUS @math_macro \Tminus
  %token MOD @math_macro \Tmod
  %token MUL @math_macro \Tmul
  %token NE @math_macro \Tneq
  %token NORETURN @math_macro \Tnoreturn
  %token NOT @math_macro \Tnot
  %token OF @math_macro \Tof
  %token OR @math_macro \Tor
  %token OTHERWISE @math_macro \Totherwise
  %token PASS @math_macro \Tpass
  %token PLUS @math_macro \Tplus
  %token PLUS_COLON @math_macro \Tpluscolon
  %token PLUS_PLUS @math_macro \Tplusplus
  %token POW @math_macro \Tpow
  %token PRAGMA @math_macro \Tpragma
  %token PRINT @math_macro \Tprint
  %token PRINTLN @math_macro \Tprintln
  %token PURE @math_macro \Tpure
  %token RBRACE @math_macro \Trbrace
  %token RBRACKET @math_macro \Trbracket
  %token RDIV @math_macro \Trdiv
  %token READONLY @math_macro \Treadonly
  %token REAL @math_macro \Treal
  %token RECORD @math_macro \Trecord
  %token RECURSELIMIT @math_macro \Trecurselimit
  %token REPEAT @math_macro \Trepeat
  %token RETURN @math_macro \Treturn
  %token RPAR @math_macro \Trpar
  %token RRBRACKET @math_macro \Trrbracket
  %token SEMI_COLON @math_macro \Tsemicolon
  %token SETTER @math_macro \Tsetter
  %token SHL @math_macro \Tshl
  %token SHR @math_macro \Tshr
  %token SLICING @math_macro \Tslicing
  %token STAR_COLON // Deprecated syntax.
  %token STRING @math_macro \Tstring
  %token THEN @math_macro \Tthen
  %token THROW @math_macro \Tthrow
  %token TO @math_macro \Tto
  %token TRY @math_macro \Ttry
  %token TYPE @math_macro \Ttype
  %token UNREACHABLE @math_macro \Tunreachable
  %token UNTIL @math_macro \Tuntil
  %token VAR @math_macro \Tvar
  %token WHEN @math_macro \Twhen
  %token WHERE @math_macro \Twhere
  %token WHILE @math_macro \Twhile
  %token XOR @math_macro \Txor
  %token DEBUG // Internal token.
  %token <Identifier> IDENTIFIER @math_macro \Tidentifier
  %token <Strings> STRING_LIT @math_macro \Tstringlit
  %token <list0(constants_set(zero_bit, one_bit, x_bit))> MASK_LIT @math_macro \Tmasklit
  %token <list0(Bit)> BITVECTOR_LIT @math_macro \Tbitvectorlit
  %token <Z> INT_LIT @math_macro \Tintlit
  %token <Q> REAL_LIT @math_macro \Treallit
  %token <Bool> BOOL_LIT @math_macro \Tboollit

  let value : literal :=
    | i=INT_LIT; < L_Int >
    | b=BOOL_LIT; < L_Bool >
    | r=REAL_LIT; < L_Real >
    | b=BITVECTOR_LIT; < L_Bitvector >
    | s=STRING_LIT; < L_String >

  let unop : unop ==
    | BNOT; { BNOT }
    | MINUS; { NEG }
    | NOT; { NOT }

  let binop : binop ==
    | AND; { AND }
    | BAND; { BAND }
    | BOR; { BOR }
    | BEQ; { BEQ }
    | DIV; { DIV }
    | DIVRM; { DIVRM }
    | XOR; { XOR }
    | EQ_EQ; { EQ }
    | NE; { NE }
    | GT; { GT }
    | GE; { GE }
    | IMPL; { IMPL }
    | LT; { LT }
    | LE; { LE }
    | PLUS; { ADD }
    | MINUS; { SUB }
    | MOD; { MOD }
    | MUL; { MUL }
    | OR; { OR }
    | RDIV; { RDIV }
    | SHL; { SHL }
    | SHR; { SHR }
    | POW; { POW }
    | COLON_COLON; { BV_CONCAT }
    | PLUS_PLUS; { STR_CONCAT }

  let expr : expr := // Temporary: productions not yet migrated.

  let pattern : pattern :=
    | ~=expr; < Pattern_Single >
    | e1=expr; SLICING; e2=expr; < Pattern_Range >
    | MINUS; { Pattern_All }
    | LE; ~=expr; < Pattern_Leq >
    | GE; ~=expr; < Pattern_Geq >
    | m=MASK_LIT; < Pattern_Mask >

  let pattern_list : list1(pattern) := ps=clist1(pattern); { ps }

  let slice : slice :=
    | ~=expr; < Slice_Single >
    | e1=expr; COLON; e2=expr; < Slice_Range >
    | e1=expr; PLUS_COLON; e2=expr; < Slice_Length >

  let discard_or_identifier : option(Identifier) :=
    | MINUS; { none }
    | id=IDENTIFIER; { some(id) }

  let global_keyword_non_config : global_decl_keyword :=
    | LET; { GDK_Let }
    | CONSTANT; { GDK_Constant }
    | VAR; { GDK_Var }
}

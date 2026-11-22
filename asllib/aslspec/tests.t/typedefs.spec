// A type with no specification of its domain.
typedef Int @description "integer";

// Constants without a type.
constant One @description "1";
constant Two @description "2";

// A type can be defined as the union (denoted here as '|') of other types.
typedef B @description "B" =
    | C
      @description "the label C"
    | powerset(Int)
      @description "any subset of values from Int"
    | option(Int)
      @description "either the empty set or a singleton set with an Int value"
    | list0(Int)
      @description "a possibly-empty sequence of Int values"
    | list1(Int)
      @description "a non-empty sequence of Int values"
    | (Int)
      @description "a value from Int"
    | fun Int -> Int
      @description "a total function from Int to Int"
    | partial Int -> Int
      @description "a partial function from Int to Int"
    | constants_set(One, Two)
      @description "the set {One, Two}"
    | (Int, Int)
      @description "an ordered pair of Int values"
    | Rec(Int, Int)
      @description "a labelled ordered pair of Int values"
    | [anon_f: Int, anon_g: fun (Int, Int) -> powerset(Int)]
      @description "a record with two fields"
    | LRec[f: Rec(Int, Int), g: fun (Int, Int) -> powerset(Int)]
      @description "a labelled record with two fields"
;

// A type definition, identical to typedef, except that is is
// rendered in the style of context-free grammars.
ast expr @description "expression" =
    | Number(v: Int)
      @description "a number expression for {v}"
    | Plus(lhs: expr, rhs: expr)
      @description "a binary expression for {lhs} and {rhs}"
;

typedef RefVariants =
    | ( Number(Int) ) // reference a variant defined elsewhere.
;
ast literal = L_Int(value: Z);
ast expr = E_Literal(value: literal);
ast pair = Pair(first: Z, second: Bool);
ast marker = Marker;
ast unop = NEG;
constant zero: Z;

grammar {
  %token <Z> INT_LIT
  %token <Bool> BOOL_LIT
  %token LPAR
  %token RPAR
  %token PLUS
  %token MINUS

  // Forward references, child results and mutual recursion.
  let expr : expr :=
    | ~=value; < E_Literal > @case literal
    | LPAR; parsed=wrapped_expr; RPAR; { parsed } @case parenthesised

  let wrapped_expr : expr := ~=expr; { expr }

  // Authored case_1 remains distinct from the generated Spec_case_1.
  let value : literal :=
    | i=INT_LIT; < L_Int >
    | i=INT_LIT; {
        copy := i;
        case nonnegative {
          copy >= zero;
          --
          L_Int(copy);
        }
        case negative {
          copy < zero;
          --
          L_Int(copy);
        }
      } @case case_1

  // Shorthand arguments keep binding order and omit punctuation.
  let pair : pair := first=INT_LIT; PLUS; second=BOOL_LIT; < Pair >

  // An empty production and a nullary constructor shorthand.
  let marker : marker := < Marker >
  let unop : unop == MINUS; { NEG }

  // Authored names need not avoid the defaults used in the design examples.
  let named : Z := parsed=INT_LIT; { parsed }

  // Parameterised definitions have no builders. Direct users keep their
  // signatures, so their callers can still be checked.
  let template(X : T) : T := ~=X; { template_action(X) }
  let template_user : literal := x=template(value); { pending_action(x) }
  let indirect_template_user : literal := x=template_user; { x }

  // Empty definitions have signatures, so their callers can be checked.
  let unmigrated : literal := // Temporary: productions not yet migrated.
  let partial_user : literal := x=unmigrated; { x }
}

ast literal = Literal(value: Z);

grammar {
  %token <Z> INT_LIT_1 @math_macro \Tintlit
  %token LPAR
  %token RPAR
  %token COMMA

  let expr : Z :=
    | v=value; { v } @case literal
    | LPAR; ~=expr; RPAR; { expr }
}

grammar {
  let value : Z :=
    | i=INT_LIT_1; { i }
    | e=expr; { e }
    | i=INT_LIT_1; {
        equal(i, i);
        --
        i;
      } @case checked

  let literal : literal := i=INT_LIT_1; < Literal >

  let empty : Bool @math_macro \EmptySyntax == { True }

  let clist(X : T) : list0(T) :=
    | { empty_list }
    | head=X; COMMA; tail=clist(X); { cons(head, tail) }

  let wrapped(X : T) : T @math_macro \WrappedSyntax == LPAR; x=X; RPAR; { x }

  let syntax_option(X : T) : option(T) :=
    | { none }
    | x=X; { some(x) }

  let syntax_list1(X : T) : list1(T) :=
    | x=X; { make_singleton_list(x) }
    | head=X; tail=syntax_list1(X); { cons(head, tail) }

  let list_application : list0(Z) := xs=clist(expr); { xs }
  let nested_list_application : list0(list0(Z)) := ~=clist(clist(value)); { clist }
  let token_list_application : list0(Z) := xs=clist(INT_LIT_1); { xs }
  let wrapped_application : Z := xs=wrapped(value); { xs }
  let optional_list_application : option(list1(Z)) :=
    xs=syntax_option(syntax_list1(value)); { xs }

  let partial_value : Z := // Temporary: productions not yet migrated.
  let partial_values : list0(Z) := xs=clist(partial_value); { xs }
}

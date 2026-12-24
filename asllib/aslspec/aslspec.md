aslspec is both the name of the language for specifying the semantics of ASL as well
a [tool](README.md) for checking a given specification and for rendering the specification as LaTeX
to be included in the ASL Reference.

aslspec allows specifying the following kinds of elements:

1. Types
2. Constants
3. Relations with or without inference rules
4. Operators
5. Grammar definitions
6. Rendering elements

# Type definitions
Types definitions define mathematical types (like Booleans) and AST node types.

For example a *basic type*:
```
typedef N
  @description "natural number"
  @math_macro \N;
```
defines a type `N` whose domain of values is left unspecified (although it is
intended to represent natural numbers).
As the example shows, definitions can (and often are required) specify
attributes, which are used to produce LaTeX content.

The attribute `@description` is used when the description of the type `N`
is needed for producing prose. This attribute is mandatory for type definitions.

The optional `@math_macro` attribute specifies the LaTeX command used to display
the type in math mode. When omitted, ASLSpec generates a LaTeX macro from the
type's name.

In order to specify the the domain of values for a type, use *complex types*.
For example
```
typedef static_envs
  @description "static environment"
  @math_macro \staticenvs =
  (G: global_static_envs, L: local_static_envs)
    @description "static environment with global static environment {G} and local static environment {L}"
;
```
means that the type `static_envs` has the domain of all pairs of values where the first
component is from the type `global_static_envs` and the second is from the type `local_static_envs`.
The notation `G: global_static_envs` means that `G` can be used when describing values
of this form, based on the template given by `@description`.

aslspec supports the following type constructors:
- `powerset(T)`: any subset of elements from type `T`
- `powerset_finite(T)`: any finite subset of elements from type `T`
- `list0(T)`: a possibly-empty list of elements from type `T`
- `list1(T)`: a non-empty list of elements from type `T`
- `(T...T)`: a tuple of elements from respective types `T1`...`Tn`
- `L(T1...Tn)`: a tuple type affixed with the label `L`
- `{f_1: T1...f_n: Tn}`: a function mapping each identifier `f_i` to an element of `T_i`.
    This is conventionally referred to as a record type.
- `L{field: term...field: term}`: a record type affixed with the label `L`.
- `fun A -> B`: the type of total functions from `A` to `B`.
- `partial T -> T`: the type of partial functions from `A` to `B`.

Complex type definitions can also use *variants* where by a union of different type constructors
is used to define the domain of values.
For example:
```
ast lexpr @description "\assignableexpression{}" =
    | LE_Discard
      @description "discarding \assignableexpression{}"
    | LE_Var(var: Identifier)
;
```
means that the type `lexpr` is the union of the type defined by `LE_Discard`
(which defines only a single value) and the type defined by `LE_Var(var: Identifier)`.

The `ast` keyword serves the same role as `typedef`, except when rendering the
type definitions. A `typedef` definition uses `=` between the type name and variants,
and a union symbol between variants. An a `ast` definition uses `->` between the type
name and variants, and `|` between the variants.

## Type definition vs. type reference
A definition like `typedef A = L1(B) | L2(C(Z))` treats the labelled type term
appearing directly under `A`, which we refer to as variants, as type definitions.
So, `L1` and `L2` as defined along with `A`.
In contrast, nested type terms like `C(Z)` are considered references to types
defined elsewhere.
In order to refer to a labelled type in a variant, one can surround it by
parenthesis like so: `typedef A = (L(A))`.
This does not change the semantics of the type `A` as a singleton tuple
`(T)` is considered equivalent to `T`.

# Constant definitions
Constants definitions introduce a single (immutable) named value.
They support the following attributes, with the same meaning as type definitions:
- `@description`: A LaTeX string describing the constant in prose.
- `@math_macro`: Optional LaTeX macro name to use in LaTeX math mode.

Example:
```
constant empty_tenv
  @description "empty static environment"
    @math_macro \emptytenv;
```

# Relation definitions
Relations define the type, or *signature* of a relation symbol.

For example:
```
relation annotate_expr(tenv: static_envs, e: expr) -> (t: ty, new_e: expr, ses: powerset(TSideEffect)) | type_error
  @description "annotates the expression {e} in the \staticenvironmentterm{} {tenv},
                        resulting in the following:
                        {t} is the type inferred for {e};
                        {new_e} is the \typedast{} for {e}, also known as the \emph{annotated expression};
                        and {ses} is the \sideeffectsetterm{} inferred for {e}. \ProseOtherwiseTypeError"
  @application "annotating {e} in {tenv} yields
        {t}, the annotated expression {new_e} and {ses}\ProseOrTypeError"
  @math_layout ((_,_),(_,_));
```
defines a relation `annotate_expr` between input values of the type `(static_envs,expr)`
and output values of the type `(ty, expr, powerset(TSideEffect)) | type_error`
where `|` is a shorthand for union.

Relation definitions support the following attributes, with the same meaning as type definitions:
- `@description`: A LaTeX string describing the relation in prose.
- `@application`: A LaTeX string describing the relation in prose relative to given inputs
    and outputs (in the premise/conclusion of an inference rule).
- `@math_macro`: Optional LaTeX macro name to use in LaTeX math mode.

# Operator definitions
Operators define typed expression forms. They are written like function
signatures, may have type parameters, and do not have inference rules:

```
operator equal[T](a: T, b: T) -> Bool
  @math_macro \equal
  @application "{a} is equal to {b}";
```

An operator application can use ordinary application syntax, such as
`equal(a, b)`. Some operator names are also produced by built-in expression
syntax; for example, `a = b` is an application of the operator `equal`, and
`a + b` is an application of `num_plus`.

The keyword `variadic` defines an operator that accepts any number of actual
arguments. A variadic operator should have a single formal argument whose type
is `list0(T)` or `list1(T)`:

```
variadic operator union[T](sets: list1(powerset(T))) -> powerset(T)
  @associative
  @math_macro \unionop
  @application "the union of {sets}";
```

Operator definitions support the following attributes:

- `@math_macro`: Optional LaTeX macro name used when rendering the operator.
- `@application`: A LaTeX string describing the operator applied to its
  arguments.
- `@associative`: A flag. When present on a variadic operator,
  rendering separates the arguments with the operator macro instead of rendering
  the macro as a function applied to a comma-separated argument list.
- `@custom`: A flag. When present, binary operators use the general
  custom-operator rendering form instead of the default infix rendering form.
- `@typecast`: A flag used to guide typechecking for operators
  that behave as type conversions. It is transparent for rendering.

# Expressions
Expressions are used in constant initializers, rule premises, transition
outputs, and rule conclusions. Applications are resolved after parsing: a named
application such as `r(a)` becomes a relation or operator application if `r`
names a relation or operator; it becomes a labelled tuple construction if `r`
names a tuple variant; and application of a non-name expression becomes a map
application.

aslspec supports the following expression forms:

- Variables: `x`.
- Tuples: `(e1, e2)` and labelled tuples such as `Pair(e1, e2)`.
- Relation and operator applications: `r(e1, e2)`, `op(e)`, and nullary
  operator applications such as `always_true()`.
- Map applications, where the left-hand side is itself an expression:
  `ctx.pred(a)`.
- Field access: `r.f`.
- List indexing: `xs[i]`.
- Record construction: `[f: e1, g: e2]` and labelled records such as
  `Rec[f: e1, g: e2]`.
- Record updates: `r(f: e1, g: e2)`, meaning the record value `r` with the
  listed fields updated.
- Conditional expressions: `if c then e1 else e2`.
- Multi-way conditional expressions: `cond(c1: e1, c2: e2)`.
- Infix operator forms:
  `lhs := rhs`, `lhs =: rhs`, `lhs = rhs`, `lhs - rhs`, `lhs + rhs`,
  `lhs * rhs`, `lhs / rhs`, `lhs ^ rhs`, `lhs && rhs`, `lhs || rhs`,
  `lhs in rhs`, `lhs not_in rhs`, `lhs <=> rhs`, `lhs <= rhs`, `lhs < rhs`,
  `lhs >= rhs`, `lhs > rhs`, and `lhs != rhs`.
- Transition judgments: `lhs -> rhs`. These are only rule judgments, not
  general sub-expressions.
- Indexed judgments: `INDEX(i, xs: step(xs[i]) -> ys[i])`. These are also only
  rule judgments.

Transition judgments can optionally override short-circuiting alternatives:

```
eval_expr(env, e) -> ResultExpr((v, g), _) | DynErrorConfig(), DivergingConfig();
```

Writing `| ;` after the transition gives an explicit empty list of alternatives.
If no `|` is written, aslspec inserts the alternatives from the relation
definition, when applicable.

Transition outputs intentionally use a smaller expression language than general
premises. They can contain variables, tuples, labelled tuple constructors, list
indexing, and infix operators.

# Inference rules
Relations can include inference rules after their attributes by adding `=`
followed by one or more rule elements:

```
relation if_then_else(flag: Bool, a: Num, b: Num) -> Num =
    case Left {
        flag = True;
        --
        a;
    }
    case Right {
        flag = False;
        --
        b;
    }
;
```

A rule element is either a judgment followed by `;`, or a named `case`.
Cases can be nested. When rules are rendered, nested case names form a
dot-separated path such as `Outer.Inner`.

Judgments that are not prefixed by `--` are premises. A judgment prefixed by
`--` is the rule conclusion. Each expanded rule path must have exactly one
conclusion, and it must be the final judgment on that path.

The conclusion is written as an expression, but it is checked and rendered as
an application of the surrounding relation to its inputs. For example, in:

```
relation id(x: Num) -> Num =
    --
    x;
;
```

the conclusion `x` is treated as the transition judgment `id(x) -> x`. This is
why a conclusion-level `@math_layout` has a top-level left/right pair, as
described in the layout section below.

Premises can be ordinary Boolean expressions, transition judgments, or indexed
judgments. A transition judgment has the form `lhs -> rhs`:

```
relation step_one(x: Num) -> Num =
    id(x) -> y;
    --
    y;
;
```

An indexed judgment binds an index and a list variable for the body transition:

```
INDEX(i, xs: step(xs[i]) -> ys[i]);
```

Inference-rule checking type-checks every premise and conclusion. Ordinary
premises must have type `Bool`. Transition premises and conclusions must match
the signature of the relation they apply, including tuple-shaped outputs.
Judgment attributes currently support `@math_layout`, which is checked against
the resolved judgment shape before rendering.

# Grammar definitions

Grammar definitions use Menhir-style syntax inside `grammar { ... }` blocks.
They can appear alongside other definitions in the same `.spec` files.
Before processing, ASLSpec merges all grammar blocks from the input files into
one grammar. Productions can therefore refer to tokens and nonterminals declared
in any block.

ASLSpec checks result annotations for unparameterised definitions and their
construction actions when they do not use parameterised nonterminals. Empty
definitions and definitions using parameterised nonterminals have signatures
without rules.

## Tokens and nonterminals

```
ast literal = L_Int(value: Z);

grammar {
  %token <Z> INT_LIT @math_macro \Tintlit
  %token LPAR @math_macro \Tlpar
  %token RPAR @math_macro \Trpar

  let literal : literal := value=INT_LIT; < L_Int > @case integer

  let atom : literal :=
    | value=literal; { value }
    | LPAR; ~=atom; RPAR; { atom }
}
```

`INT_LIT` carries a payload of type `Z`; `LPAR` and `RPAR` have no payload.
Every nonterminal specifies the type of the value produced by its actions:
both `literal` and `atom` above produce values of type `literal`.

Use `==` for the inline derivation arrow:

```
grammar {
  let parenthesised : literal == LPAR; ~=literal; RPAR; { literal }
}
```

During migration, a commented empty definition can serve as a temporary
placeholder. This differs from a production that consumes no input:

```
grammar {
  let pattern : pattern := // Temporary: productions not yet migrated.
  let empty : Bool := { True } // One production consuming no input.
}
```

## Names and namespaces

Grammar symbols live in a different namespace from ordinary ASLSpec definitions.
For example, the AST type `literal` and the grammar nonterminal `literal` above
have the same spelling. Tokens and nonterminals share the grammar namespace
across all grammar blocks.

Identifiers starting with `Spec_` are reserved, including variable names.

## Bindings and actions

A binding holds a token's payload or the value produced by a child
nonterminal's action. These three definitions are equivalent:

```
grammar {
  let literal_explicit : literal := value=INT_LIT; { L_Int(value) }
  let literal_implicit : literal := ~=INT_LIT; { L_Int(INT_LIT) }
  let literal_shorthand : literal := value=INT_LIT; < L_Int >
}
```

The same binding shorthand works for nonterminals. These production fragments
are equivalent:

```
atom=atom; { atom }
~=atom; { atom }
```

Payload tokens and nonterminals require bindings; payload-free tokens such as
`LPAR` and `RPAR` must be unbound. Binding names must be unique within a
production.

Use a rule body when an action needs premises:

```
grammar {
  let checked_literal : literal := value=INT_LIT; {
    check_literal(value) -> True;
    --
    L_Int(value);
  } @case checked
}
```

Here `check_literal` is an ordinary relation defined elsewhere, and
`@case checked` names the production. Case names must be unique within a
nonterminal.

Rule bodies cannot contain case blocks. Put branching in helper relations.

## Parameterised nonterminals

A nonterminal can have one grammar-symbol parameter. The following examples
use a nonterminal, a token, and a nested list as arguments:

```
grammar {
  let list(X : T) : list0(T) @math_macro \maybeemptylist :=
    | { empty_list }
    | head=X; tail=list(X); { cons(head, tail) }

  let literals : list0(literal) := values=list(literal); { values }
  let integers : list0(Z) := values=list(INT_LIT); { values }
  let nested_literals : list0(list0(literal)) :=
    values=list(list(literal)); { values }
  let implicit_literals : list0(literal) :=
    ~=list(literal); { list } // Same binding as list=list(literal).
}
```

In `(X : T)`, `X` names the grammar-symbol parameter and `T` names its value
type. `@math_macro` selects the symbol's LaTeX notation; here it follows the
result type.
A `@math_macro` on a parameterised nonterminal should accept one argument.
Binding checks for formal parameters are deferred until full support for
parameterised productions is added.

# Type rendering definitions
Type rendering controls how types and their variants are displayed.
They allow rendering several types together,
which produces better results than rendering types separately.
They also allow rendering types with just a subset of their variants.

For example:
- `render calls = expr(E_Call), stmt(S_Call);` defines `calls` as a handle for rendering
   how `expr` with just its `E_Call` variant together with `stmt` with just its `S_Call` variant.
- `render ty_int_constraint_and_kind = ty(T_Int), int_constraint(-), constraint_kind(-);`
  specifies three types, where the notation `(-)` for `int_constraint` is used to select
  all of its variants.

Type renders support `@no_lhs_hypertargets`, which suppresses hyperlink targets
on the left-hand side of the rendered type definitions. Targets are generated
by default. Use the flag when rendering a type again to avoid duplicate targets:

```
render typed_expr @no_lhs_hypertargets = expr(E_Call);
```

# Inference rule rendering definitions
Rule rendering definitions select which inference rules are emitted as LaTeX
macros. The simplest form renders all expanded rules for a relation under the
same name:

```
render rule if_then_else;
```

This produces rule and prose macros named `if_then_else` for the relation `if_then_else`.
If a relation has inference rules and no explicit rule rendering definition,
aslspec adds this default form automatically.

The explicit form gives the generated macro a different name and selects a
case path from a relation:

```
render rule if_then_else_left = if_then_else(Left);
render rule if_then_else_nested = if_then_else(Outer.Inner);
render rule if_then_else_all = if_then_else(-);
```

The path in parentheses is a dot-separated prefix of the expanded case path.
For example, `if_then_else(Outer)` selects rules under `Outer` and
`if_then_else(Outer.Inner)` selects only rules under `Outer.Inner`. The special path
`-` is the empty path, which is a prefix of every expanded rule path, so
`if_then_else(-)` selects all rules of `if_then_else`.

# Laying out mathematical expressions

The `@math_layout` attribute controls whether a compound mathematical object is
rendered horizontally or vertically, and how layouts are passed to its
sub-objects. A layout is structural: it must have the same shape as the term or
expression it is attached to.

Layouts use the following notation:

- `_`: no specific layout. This can always be used as the default layout for any
  term or expression.
- `(_, ..., _)`: a horizontal layout. Each cell is the layout for the
  corresponding sub-object.
- `[_, ..., _]`: a vertical layout. Each cell is the layout for the corresponding
  sub-object.

For example, `(a, (b, c)) @math_layout (_, (_, _))` lays out the outer tuple
horizontally, passes `_` to `a`, and passes `(_, _)` to the nested tuple
`(b, c)`.

## Default-layout shorthands

The single-cell layouts `(_)` and `[_]` are also accepted as default-layout
shorthands. For a list-shaped term or expression, the single `_` is repeated to
match the number of immediate components being rendered. Thus, `[_]` means
`[_, ..., _]`, with one `_` for each immediate component, and similarly `(_)`
means `(_, ..., _)`. The enclosing parentheses or brackets control only the
layout of those immediate components; each `_` gives its corresponding
component the default layout rather than recursively making it horizontal or
vertical. For example, `(a, (b, c)) @math_layout [_]` is equivalent to
`(a, (b, c)) @math_layout [_, _]`: `a` and `(b, c)` are arranged vertically,
while the nested tuple `(b, c)` uses its default layout. Consequently,
`x @math_layout [_]`, `r(a, b) @math_layout (_)`, and
`make_set(a, b, c) @math_layout [_]` are all valid.

## Layouts for type terms

For type terms, `_` is always valid. Any more specific layout follows the type
constructor:

- Atomic type terms such as `Num` or `Bool` accept only the default layouts `_`,
  `(_)`, and `[_]`.
- Tuple and labelled tuple terms use one layout cell per component:
  `Pair(Num, (Bool, Num))` can use `(_, (_, _))`. The shorthand `(_)` or `[_]`
  defaults all components.
- Record terms use one layout cell per field value, in field order:
  `[f: Num, g: (Bool, Num)]` can use `(_, (_, _))`. The shorthand `(_)` or
  `[_]` defaults all fields.
- Function terms use two layout cells, one for the left-hand side and one for
  the right-hand side: `fun (A, B) -> C` can use `((_, _), _)`. As with other
  pair renderers, `(_)` or `[_]` defaults both sides.
- Type operators such as `powerset(T)` and parameterized types pass their layout
  through to the enclosed term.

Relation `@math_layout` attributes are checked against a pair consisting of the
relation inputs and outputs. For example, this relation has a top-level
input/output pair; the input side has two arguments, and the output side has two
components:

```
relation r(a: Num, b: Num) -> (c: Num, d: Num)
  @math_layout ((_, _), (_, _));
```

## Layouts for rule expressions

For rule judgments and premises, `_` is always valid. Any more specific layout
follows the resolved expression:

- Variables are atomic leaves: `x @math_layout _` and `x @math_layout (_)` are
  valid, but `x @math_layout (_, _)` is not.
- Nullary operators are also atomic leaves: `op @math_layout _`,
  `op @math_layout (_)`, and `op @math_layout [_]` are valid, but
  `op @math_layout ()` and `op @math_layout []` are not.
- Unary operators pass their layout to their single argument.
- Relations, tuples, maps, and non-unary operators use one layout cell per
  argument: `r(a, (b, c)) @math_layout (_, (_, _))` is valid. The shorthand
  `(_)` or `[_]` defaults all arguments, so `r(a, b) @math_layout (_)` is also
  valid, while `r(a, b) @math_layout (_, _, _)` is not.
- Records use one layout cell per field value:
  `[f: a, g: (b, c)] @math_layout (_, (_, _))`. The shorthand `(_)` or `[_]`
  defaults all field values.
- Record updates are a pair of the base record expression and the update fields:
  `r(f: a, g: b) @math_layout (_, (_, _))`. Record updates do not use the
  pair-renderer shorthand, so `r(f: a) @math_layout (_)` is not valid.
- List indexing and field access pass the layout through to the expression they
  contain: `xs[(a, b)] @math_layout (_, _)` checks the index expression, and
  `r.f @math_layout _` checks the base expression.
- Transition judgments are a pair around the arrow:
  `r(a) -> (b, c) @math_layout (_, (_, _))`. The shorthand `(_)` or `[_]`
  defaults both sides.

Constant initializer layouts are checked as expression layouts. For example,
`constant c = (True, False) @math_layout (_, _);` is valid, and
`constant c = (True, False) @math_layout (_, _, _);` is not.

## Layouts for conclusion judgments

Output judgments in rules are written as expressions:

```
--
(b, c) @math_layout (_, (_, _));
```

Before rendering and layout checking, aslspec rewrites the output expression into
a transition judgment whose left-hand side is the relation applied to its input
arguments:

```
r(a) -> (b, c)
```

Therefore, the layout attached to an output judgment is checked against the
rewritten transition, not just against the output expression. A specific
top-level layout must be a pair: one cell for the left-hand side of `->`, and
one cell for the right-hand side. The single-cell layouts `(_)` and `[_]` are
also accepted as shorthands for defaulting both sides.

For a relation `r(a: Num) -> (b: Num, c: Num)`, this is legal:

```
--
(b, c) @math_layout (_, (_, _));
```

The first `_` is the layout for the implicit left-hand side `r(a)`, and
`(_, _)` is the layout for the output tuple `(b, c)`. This is illegal:

```
--
(b, c) @math_layout (_, _, _);
```

because the rewritten transition has two top-level parts, not three.

# Attribute syntax
Every attribute starts with `@`. Attributes follow the element they describe,
without enclosing braces, commas between attributes, or `=` before values:

```
typedef Count
  @description "count"
  @math_macro \Count;
```

The flags `@associative`, `@custom`, `@typecast`, and `@no_lhs_hypertargets`
take no value. Their presence enables the named behavior; omitting them disables
it. In particular, omitting `@no_lhs_hypertargets` keeps hyperlink targets enabled.

# Inspecting the specification

Use `--pp-source` to pretty-print the input, or `--pp-final-spec` to
pretty-print the finished specification after checking and processing, including
built-ins and generated definitions:

```
aslspec asl.spec --pp-final-spec > processed.txt
```

For grammar inputs, `--pp-final-spec` also shows the generated token and parse-tree
types and the supported build relations. Their names use these prefixes:

1. `Spec_Nonterminal_` names generated parse-tree types, such as
   `Spec_Nonterminal_literal`.
2. `Spec_Token_` names generated token types and labels, such as
   `Spec_Token_Type_INT_LIT` and `Spec_Token_Value_INT_LIT`.
3. `Spec_Production_` names generated production labels, such as
   `Spec_Production_literal_1`. Productions are numbered from one within each
   nonterminal definition.
4. `Spec_Build_` names generated build relations, such as `Spec_Build_literal`.

# Using definitions in LaTeX
Running aslspec with `--render` writes a generated LaTeX file, named
`generated_macros.tex` by default. Generated filenames are reported only with
`--debug`. The generated file contains `\Define...`
commands for the checked specification. The wrapper macros in
[rendering_macros.sty](../doc/rendering_macros.sty) expose those definitions
through `\Render...` commands.

A standalone `.tex` file should load the wrapper macros and then input the
generated definitions:

```
\usepackage{rendering_macros}
\input{generated_macros.tex}
```

Each kind of definition produces a render command:

- A type `T` produces `\RenderType{T}`.
- A constant `c` produces `\RenderConstant{c}`.
- A relation `r` produces `\RenderRelation{r}`.
- A type rendering definition `d` produces `\RenderTypes{d}`.
- A rule rendering definition `rr` produces `\RenderRule{rr}` and
  `\RenderProse{rr}`.

For example, consider these grammar definitions:

```
ast literal = L_Int(value: Z);

grammar {
  %token <Z> INT_LIT

  let value : literal := i=INT_LIT; < L_Int >
  let atom : literal := v=value; { v }
}
```

`\RenderNonterminal{value}` shows `value --> INT_LIT`, omitting the binding
and action. `\RenderNonterminalBuild{value}` puts `i` above `INT_LIT` and
`{ L_Int(i) }` below the production: `i` is the integer carried by the token.
Similarly, `\RenderNonterminalBuild{atom}` puts `v` above `value` and `{ v }`
below the production: `v` is the literal AST built from that child.

Only premises written in the action are shown. This command requires generated
build rules for all productions of the nonterminal. Production subsets and
grouped nonterminals are not yet rendered.

For example, a `.tex` file that has loaded the generated macros can use:

```
\RenderType{expr}
\RenderTypes[remove_hypertargets]{expr_literal}
\RenderConstant{empty_tenv}
\RenderRelation{annotate_expr}
\RenderRule{annotate_expr_ELit}
\RenderProse{annotate_expr_ELit}
\RenderNonterminal{value}
\RenderNonterminal[remove_hypertargets]{value}
\RenderNonterminalBuild[remove_hypertargets]{value}
```

When the ASL document macros are also loaded,
`\RenderProseAndFormally{name}` renders the prose form followed by the formal
inference rule for the same rule-rendering name:

```
\RenderProseAndFormally{annotate_expr_ELit}
```

The optional argument `[remove_hypertargets]` is supported by `\RenderType`,
`\RenderTypes`, `\RenderConstant`, `\RenderNonterminal`, and
`\RenderNonterminalBuild`.
It is not supported by `\RenderRule`,
`\RenderProse`, or `\RenderRelation`.

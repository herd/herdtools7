typedef t2;
typedef A_B;
typedef Prime';

typedef Explicit @math_macro \UseExplicit;
typedef Use_Explicit;

typedef SpecSymbol;
typedef DefineSpecSymbol;

typedef Tree_1[[T]] = Leaf_1(value: T);
typedef RecordContainer = [entry: t2, field_1: t2];

ast expr_1 = Production_expr_1(value: t2);
constant value_1: t2;

operator unary_1(x: t2) -> t2;
operator binary_1(x: t2, y: t2) -> t2;
variadic operator join_1(values: list1(t2)) -> t2 @associative;

function identity_1(x: t2) -> t2 =
  a := unary_1(x);
  b := binary_1(a, x);
  c := join_1(b, x);
  --
  c;
;

render types_1 = expr_1(-), Tree_1(-);
render rule identity_1;

typedef Item
  @description "item"
  @math_macro \Item
  @math_layout _
  @short_circuit_macro \SomeItem
= ItemNode @description "item node";

constant without_layout = ItemNode;
constant with_layout = ItemNode @math_layout _;
constant nested_layout = (ItemNode, (ItemNode, ItemNode))
  @math_layout [_, [_, _] ];

variadic operator join[T](values: list1(T)) -> T
  @associative
  @custom
  @math_macro \joinop
  @application "joining {values}";

operator cast[T](value: T) -> T
  @typecast
  @application "{value}";

relation identity(x: Item) -> (y: Item)
  @description "maps {x} to {y}"
  @application "the identity of {x}"
  @transition "mapping {x} yields"
  @math_layout ((_), _)
=
  --
  x @math_layout _;
;

render default_items = Item(-);
render repeated_items @no_lhs_hypertargets = Item(-);

variadic operator collect(values: list1(Z)) -> Z;

function build(x: Z) -> Z =
  y := collect(x, x);
  --
  y;
;

render rule build;

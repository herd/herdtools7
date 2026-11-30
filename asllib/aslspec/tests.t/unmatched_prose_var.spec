typedef A @description "A";

relation transform(a: A) -> (b: A)
  @description "transforms {a} to {b}"
  @application "";

relation transform_description_unmatched_b(a: A) -> A
  @description "transforms {a} to {b}"
  @application "";

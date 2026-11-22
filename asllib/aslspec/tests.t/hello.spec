typedef t @description "t";

typedef s @description "s" = powerset(t)
    | A
      @description "A"
    | B(s, s)
      @description "B"
;

# Basic tests
  $ aslspec hello.spec --render; diff -w generated_macros.tex hello.expected; rm -f generated_macros.tex
  $ aslspec relations.spec --render; diff -w generated_macros.tex relations.expected; rm -f generated_macros.tex
  $ aslspec rule.spec --render; diff -w generated_macros.tex rule.expected; rm -f generated_macros.tex
  $ aslspec operators.spec --render; diff -w generated_macros.tex operators.expected; rm -f generated_macros.tex
  $ aslspec symbol_registrations.spec --render
  $ aslspec layout_correct.spec
  $ aslspec expressions_correct.spec
  $ aslspec symbol_names.spec --render

# Grammar actions cannot contain case blocks.
  $ aslspec grammar_action_cases.bad
  Specification Error: grammar_action_cases.bad:2:23: Grammar actions cannot contain case blocks. Use a helper relation instead.
  [1]

# A build action must produce the declared result type.
  $ aslspec grammar_build_output.bad
  Specification Error: grammar_build_output.bad:4:32: The type Bool inferred for the output judgment child does not match any of the output types Z
  [1]

# Identifiers beginning with Spec_ are reserved.
  $ aslspec reserved_identifier.bad
  Syntax Error: reserved_identifier.bad:1:9: Identifier Spec_Custom uses the reserved prefix Spec_.
  [1]

# Undeclared nonterminals remain errors.
  $ aslspec grammar_undefined_symbol.bad
  Specification Error: grammar_undefined_symbol.bad:2:20: Undefined reference to missing in use
  [1]

# Parameterised nonterminals require arguments, including nested ones and forward references.
  $ aslspec grammar_missing_argument.bad
  Specification Error: grammar_missing_argument.bad:2:20: Parameterised nonterminal wrapped requires an argument.
  [1]
  $ aslspec grammar_missing_nested_argument.bad
  Specification Error: grammar_missing_nested_argument.bad:3:28: Parameterised nonterminal wrapped requires an argument.
  [1]

# Non-parameterised nonterminals do not accept arguments.
  $ aslspec grammar_unexpected_argument.bad
  Specification Error: grammar_unexpected_argument.bad:3:23: Grammar symbol plain does not accept an argument.
  [1]

# Formal parameters do not accept arguments.
  $ aslspec grammar_unexpected_parameter_argument.bad
  Specification Error: grammar_unexpected_parameter_argument.bad:2:31: Grammar symbol X does not accept an argument.
  [1]

# Tokens and nonterminals share the grammar namespace.
  $ aslspec grammar_duplicate_symbol.bad
  Specification Error: grammar_duplicate_symbol.bad:3:3: Duplicate definition of value
  [1]

# Result types are required, including on temporary placeholders.
  $ aslspec grammar_missing_result_type.bad
  Syntax Error: grammar_missing_result_type.bad:2:13: Syntax error at grammar_missing_result_type.bad line 2 column 13
  [1]

# Payload tokens require bindings.
  $ aslspec grammar_missing_binding.bad
  Specification Error: grammar_missing_binding.bad:3:23: Grammar symbol INT_LIT requires a binding.
  [1]

# Payload-free tokens must be unbound.
  $ aslspec grammar_unexpected_binding.bad
  Specification Error: grammar_unexpected_binding.bad:3:23: Token LPAR has no payload and cannot be bound.
  [1]

# Production binding names are unique, including implicit names.
  $ aslspec grammar_duplicate_binding.bad
  Specification Error: grammar_duplicate_binding.bad:3:37: Duplicate binding of INT_LIT
  [1]

# With --debug, rendering reports the generated files.
  $ aslspec hello.spec --render-debug debug.tex --debug
  Generated LaTeX macros into generated_macros.tex
  Generated stand-alone LaTeX file into debug.tex

# Test that --pp-source generates legal output
  $ aslspec typedefs.spec --pp-source > tmp.spec; aslspec tmp.spec
  $ aslspec relations.spec --pp-source > tmp.spec; aslspec tmp.spec
  $ aslspec pretty_print.spec --pp-source > tmp.spec && aslspec tmp.spec
  $ aslspec symbol_names.spec --pp-source > tmp.spec && aslspec tmp.spec
  $ aslspec symbol_registrations.spec --pp-source > tmp.spec && aslspec tmp.spec
  $ aslspec grammar.spec --pp-source > tmp.spec && aslspec tmp.spec

# Test that --pp-source is idempotent
  $ aslspec typedefs.spec --pp-source > tmp1.spec; aslspec tmp1.spec --pp-source > tmp2.spec; diff --ignore-all-space tmp1.spec tmp2.spec
  $ aslspec relations.spec --pp-source > tmp1.spec; aslspec tmp1.spec --pp-source > tmp2.spec; diff --ignore-all-space tmp1.spec tmp2.spec
  $ aslspec pretty_print.spec --pp-source > tmp1.spec && aslspec tmp1.spec --pp-source > tmp2.spec && diff --ignore-all-space tmp1.spec tmp2.spec
  $ aslspec symbol_names.spec --pp-source > tmp1.spec && aslspec tmp1.spec --pp-source > tmp2.spec && diff --ignore-all-space tmp1.spec tmp2.spec
  $ aslspec symbol_registrations.spec --pp-source > tmp1.spec && aslspec tmp1.spec --pp-source > tmp2.spec && diff --ignore-all-space tmp1.spec tmp2.spec
  $ aslspec grammar.spec --pp-source > tmp1.spec && aslspec tmp1.spec --pp-source > tmp2.spec && diff --ignore-all-space tmp1.spec tmp2.spec

# Attribute syntax, round trips, and the negated hyperlink-target flag
  $ aslspec attributes.spec --render-out attributes.tex
  $ aslspec attributes.spec --pp-source > tmp.spec; aslspec tmp.spec --render-out roundtrip.tex
# Pretty-printing preserves rendering.
  $ diff -w attributes.tex roundtrip.tex

# A constant initializer accepts at most one layout attribute.
  $ aslspec constant_duplicate_layout.bad
  Syntax Error: constant_duplicate_layout.bad:1:34: Syntax error at constant_duplicate_layout.bad line 1 column 34
  [1]

  $ aslspec unmatched_prose_var.spec
  Specification Error: Unknown location: The prose template "transforms {a} to {b}" contains the following unmatched variables: {b}
  [1]

# Check that all type terms are well-formed
  $ aslspec --render instantiation_expansion.spec
  $ aslspec --render instantiation_expansion_depth.spec
  $ aslspec instantiation_labelled_tuple2.bad
  Specification Error: instantiation_labelled_tuple2.bad:9:8: The type term `L(O, A, B)` cannot be instantiated since it has 3 type terms and `L` requires 2 type terms
  [1]
  $ aslspec instantiation_labelled_tuple.bad
  Specification Error: instantiation_labelled_tuple.bad:6:17: The type term `A(Int)` cannot be instantiated since A is not a labelled tuple type
  [1]
  $ aslspec instantiation_function.bad
  Specification Error: instantiation_function.bad:9:25: Unable to determine that `fun O -> P` is subsumed by `fun P -> P`
  [1]
  $ aslspec instantiation_constant.bad
  Specification Error: instantiation_constant.bad:3:29: Int is used as a constant even though it is not defined as one
  [1]
  $ aslspec instantiation_record.bad
  Specification Error: instantiation_record.bad:6:17: The type term `A[f: Int]` cannot be instantiated since A is not a labelled record type
  [1]
  $ aslspec instantiation_label.bad
  Specification Error: instantiation_label.bad:7:8: The type term `B` cannot be instantiated since B is not a type
  [1]
  $ aslspec instantiation_recursion.bad
  Specification Error: instantiation_recursion.bad:9:11: Unable to determine that `B` is subsumed by `A`
  [1]
  $ aslspec parameterized_type_instantiation.bad
  Specification Error: parameterized_type_instantiation.bad:10:3: Unable to determine that `Leaf(Int)` is subsumed by `Leaf(value: T)`
  [1]
  $ aslspec relation_unnamed_arguments.bad
  Specification Error: relation_unnamed_arguments.bad:6:38: The term Num in relation unnamed_arg_has_rule does not provide a name for at least one of its sub-terms.
  [1]
  $ aslspec operator_arity.bad
  Specification Error: operator_arity.bad:7:10: The application of relation unary in expression unary(a, b) has an invalid number of arguments: expected 1 but found 2
  [1]
  $ aslspec variadic_operator_type.bad
  Specification Error: variadic_operator_type.bad:3:46: Could not unify types N and Bool for parameter T of relation make_set
  [1]
  $ aslspec record_extra_field.bad
  Specification Error: record_extra_field.bad:8:5: The record expression [rf : a, rg : a] has missing or invalid field names: expected rf but found rf, rg
  [1]
  $ aslspec field_access_unknown.bad
  Specification Error: field_access_unknown.bad:8:5: The non-field identifier rg is used as a field in r.rg
  [1]
  $ aslspec record_update_unknown_field.bad
  Specification Error: record_update_unknown_field.bad:8:5: The non-field identifier rg is used as a field in r[rg : a]
  [1]
  $ aslspec layout_type.bad
  Specification Error: layout_type.bad:1:1: layout (_,_) is inconsistent with BadAtomicType. Here's a consistent layout: _
  [1]
  $ aslspec layout_tuple.bad
  Specification Error: layout_tuple.bad:2:7: layout (_,_,_) is inconsistent with (N, Bool). Here's a consistent layout: (_,_)
  [1]
  $ aslspec layout_expr_atomic.bad
  Specification Error: layout_expr_atomic.bad:6:5: layout (_,_) is inconsistent with expression flag. Here's a consistent layout: _
  [1]
  $ aslspec layout_expr_nullary.bad
  Specification Error: layout_expr_nullary.bad:6:5: layout () is inconsistent with expression always_true(). Here's a consistent layout: _
  [1]
  $ aslspec layout_expr_list.bad
  Specification Error: layout_expr_list.bad:6:5: layout (_,_,_) is inconsistent with expression two_args(a, b). Here's a consistent layout: (_,_)
  [1]
  $ aslspec layout_record_update.bad
  Specification Error: layout_record_update.bad:7:5: layout (_) is inconsistent with expression r[rf : a, rg : b]. Here's a consistent layout: (_,(_,_))
  [1]
  $ aslspec rule_layout.bad
  Specification Error: rule_layout.bad:5:5: layout (_,_,_) is inconsistent with expression r(a) -> (a, a). Here's a consistent layout: ((_),(_,_))
  [1]
  $ aslspec --render constants.spec
  $ aslspec --render parameterized_types.spec

%{
open AST
open AST.AttributeKey

module Grammar = GrammarAST

(** Converts Menhir's [$sloc] pair into a [source_location] record. *)
let loc (start_pos, end_pos) = { AST.start_pos; end_pos }

(** Checks that the given string has balanced braces, which avoids LaTeX compilation errors. *)
let check_balanced_braces loc s =
  let rec scan i depth =
    if i >= String.length s then
      depth = 0
    else
      let c = s.[i] in
      let new_depth =
        match c with
        | '{' -> depth + 1
        | '}' -> depth - 1
        | _ -> depth
      in
      if new_depth < 0 then
        false (* More closing braces than opening *)
      else
        scan (i + 1) new_depth
  in
  if not (scan 0 0) then
    let msg = Format.sprintf "unbalanced braces in: %s" s in
    raise (SpecError {loc; msg })
%}

%type <AST.source> spec
%start spec

%token EOF

%token <string> IDENTIFIER LATEX_MACRO STRING

(* Keyword tokens *)
%token ASSOCIATIVE
%token AST
%token AT_CASE
%token CASE
%token COLON_EQ
%token EQ_COLON
%token COND
%token CONSTANT
%token CONSTANTS_SET
%token CUSTOM
%token FUN
%token FUNCTION
%token GRAMMAR
%token INDEX
%token LET
%token LIST0
%token LIST1
%token MATH_MACRO
%token MATH_LAYOUT
%token NO_LHS_HYPERTARGETS
%token OPTION
%token OPERATOR
%token PARTIAL
%token PERCENT_TOKEN
%token POWERSET
%token POWERSET_FINITE
%token PROSE_APPLICATION
%token PROSE_DESCRIPTION
%token PROSE_TRANSITION
%token RENDER
%token RELATION
%token RULE
%token SEMANTICS
%token SHORT_CIRCUIT_MACRO
%token TYPECAST
%token TYPEDEF
%token TYPING
%token VARIADIC

%token IFF

(* Punctuation and operator tokens *)
%token ARROW
%token COMMA
%token COLON
%token DOT
%token EQ
%token EQ_EQ
%token IN
%token NOT_IN
%token SEMI
%token TILDE
%token VDASH
%token LPAR
%token RPAR
%token LBRACKET
%token LLBRACKET
%token RBRACKET
%token RRBRACKET
%token LBRACE
%token RBRACE
%token MINUS
%token MINUS_MINUS

%nonassoc COLON_EQ
%nonassoc EQ_COLON

%token PLUS
%token TIMES
%token DIVIDE
%token EXPONENT
%token AND
%token OR
%token LE
%token LT
%token GE
%token GT
%token NEQ

%token IF THEN ELSE
%right AND
%right OR
%right ELSE

%nonassoc EQ
%nonassoc IN
%nonassoc NOT_IN
%nonassoc IFF
%nonassoc LE
%nonassoc LT
%nonassoc GE
%nonassoc GT
%nonassoc NEQ

%right MINUS
%right PLUS
%right TIMES
%right DIVIDE
%right EXPONENT

%left LPAR
%left DOT

%%

(* ------------------------------------------------------------------------
   Parameterized helper productions
  ------------------------------------------------------------------------- *)

(* Pair matching *)
let     pared(x) == delimited(    LPAR, x, RPAR    )
let    braced(x) == delimited(  LBRACE, x, RBRACE  )
let bracketed(x) == delimited(LBRACKET, x, RBRACKET)
let    angled(x) == delimited(      LT, x, GT      )

(* Option handling *)
(* [some] returns an option, but ensures it is there. *)
let some(x) == ~ = x ; <Some>

(* We reverse the standard [terminated] to increase clarity on some complex
   rules. *)
let terminated_by(x, y) == terminated(y, x)

(* ------------------------------------------------------------------------- *)
(* Parameterized lists *)

(* A non-empty comma-separated list. *)
let clist1(x) :=
  | x=x; { [ x ] }
  | h=x; COMMA; t=clist1(x); { h :: t }

(* A comma separated list. *)
let clist0(x) := { [] } | clist1(x)

(* A comma separated list with at least 2 elements. *)
let clist2(x) := ~=x; COMMA; li=clist1(x); { x :: li }

(* A comma-separated trailing list. *)
let tclist0(x) := { [] } | tclist1(x)

(* A comma-separated non-empty trailing list. *)
let tclist1(x) :=
  | x=x; ioption(COMMA); { [ x ] }
  | h=x; COMMA; t=tclist1(x); { h :: t }

(* A parenthesised comma-separated list *)
let plist0(x) == pared(clist0(x))

(* A parenthesised comma-separated list with at least one element. *)
let plist1(x) == pared(clist1(x))

(* A parenthesised comma-separated list with at least 2 elements. *)
let plist2(x) == pared(clist2(x))

(* A parameterized list with at least 1 element *)
let list1(x) :=
  | ~=x; { [ x ] }
  | ~=x; l=list1(x); { x :: l }

(* ---------------------------------------- *)
(* Actual AST rules                         *)
(* ---------------------------------------- *)

let spec := elems=terminated(list(source_elem), EOF); { elems }

let source_elem :=
    | definition=terminated(elem, SEMI); { Elem_Ordinary definition }
    | grammar_definition

let elem :=
    | type_definition
    | relation_definition
    | operator_definition
    | constant_definition
    | render_types
    | render_rule

let type_kind := TYPEDEF; { Term.TypeKind_Generic }
    | AST; { Term.TypeKind_AST }

let type_definition :=
    | ~=type_kind; type_name=IDENTIFIER; ~=type_parameter; ~=type_attributes; ~=type_variants_with_attributes;
    {   Elem_Type (Type.make
            (loc $sloc)
            ~type_kind
            ~name:type_name
            ~param_opt:type_parameter
            ~variants:type_variants_with_attributes
            ~attribute_pairs:type_attributes) }
    | type_kind; type_name=IDENTIFIER; type_attributes; list1(type_variant_with_attributes);
    {   let msg = Format.sprintf "Definition of 'typedef %s' is missing '='" type_name in
        raise (SpecError { loc = (loc $sloc); msg }) }

let type_parameter ==
    | LLBRACKET; param=IDENTIFIER; RRBRACKET; { Some param }
    | { None }

let relation_definition :=
    ~=relation_category; ~=relation_property; name=IDENTIFIER; input=plist0(opt_named_type_term); ARROW; output=type_variants;
    ~=relation_attributes; ~=opt_relation_rule;
    {   Elem_Relation (Relation.make (loc $sloc) name relation_property relation_category input output relation_attributes opt_relation_rule) }

let operator_definition :=
    ~=is_variadic; OPERATOR; name=IDENTIFIER; ~=parameters; input=plist0(opt_named_type_term); ARROW; output=type_term;
    ~=operator_attributes;
    {   Elem_Relation (Relation.make_operator (loc $sloc) name parameters input output is_variadic operator_attributes) }

let is_variadic :=
    | VARIADIC; { true }
    | { false }

let parameters :=
    | LBRACKET; params=tclist1(IDENTIFIER); RBRACKET; { params }
    | { [] }

let constant_definition := CONSTANT; name=IDENTIFIER; ~=opt_type; att=type_attributes; ~=opt_value_and_attributes;
    {   Elem_Constant (Constant.make (loc $sloc) name opt_type opt_value_and_attributes att) }

let opt_type :=
    | { None }
    | COLON; type_term=type_term; { Some type_term }

let opt_value_and_attributes :=
    | { None }
    | EQ; ~=expr; att=constant_value_attributes; { Some (expr, att) }

let constant_value_attributes ==
    | { [] }
    | attr=math_layout_attribute; { [attr] }

let relation_property :=
    | RELATION; { Relation.RelationProperty_Relation }
    | FUNCTION; { Relation.RelationProperty_Function }

let relation_category :=
    | { None }
    | TYPING; { Some Relation.RelationCategory_Typing }
    | SEMANTICS; { Some Relation.RelationCategory_Semantics }

let type_attributes == list(type_attribute)

let type_attribute :=
    | prose_description_attribute
    | math_macro_attribute
    | math_layout_attribute
    | short_circuit_macro_attribute

let checked_template_attribute == template=STRING; {
    check_balanced_braces (loc $sloc) template;
    StringAttribute template
}

let prose_description_attribute ==
    | PROSE_DESCRIPTION; template=checked_template_attribute; {
        (Prose_Description, template)
    }

let math_macro_attribute ==
    MATH_MACRO; macro=LATEX_MACRO; { (Math_Macro, MathMacroAttribute macro) }

let math_layout_attribute ==
    MATH_LAYOUT; ~=math_layout; { (Math_Layout, MathLayoutAttribute math_layout) }

let short_circuit_macro_attribute ==
    SHORT_CIRCUIT_MACRO; macro=LATEX_MACRO; { (Short_Circuit_Macro, MathMacroAttribute macro) }

let relation_attributes ==
    pairs=list(relation_attribute); { pairs }

let relation_attribute :=
    | prose_application_attribute
    | prose_transition_attribute
    | type_attribute

let operator_attributes ==
    pairs=list(operator_attribute); { pairs }

let operator_attribute :=
    | math_macro_attribute
    | operator_style_attribute
    | prose_application_attribute

let operator_style_attribute ==
    | ASSOCIATIVE; { (Associative, FlagAttribute) }
    | CUSTOM; { (Custom, FlagAttribute) }
    | TYPECAST; { (Typecast, FlagAttribute) }

let prose_application_attribute ==
    PROSE_APPLICATION; template=checked_template_attribute; {
        (Prose_Application, template)
    }

let prose_transition_attribute ==
    PROSE_TRANSITION; template=checked_template_attribute; {
        (Prose_Transition, template)
    }

let type_variants_with_attributes :=
    | { [] }
    | EQ; head=type_term_with_attributes; tail=list(type_variant_with_attributes); { head :: tail }
    | EQ;  VDASH; head=type_term_with_attributes; tail=list(type_variant_with_attributes); { head :: tail }
let type_variant_with_attributes :=
    | VDASH; term_with_attributes=type_term_with_attributes; { term_with_attributes }

let type_variants :=
    | head=type_term; tail=list(type_variant); { head :: tail }
    | VDASH; head=type_term; tail=list(type_variant); { head :: tail }
let type_variant := VDASH; term=type_term; { term }

let type_term_with_attributes := ~=type_term; ~=type_attributes;
    { TypeVariant.make TypeKind_Generic type_term type_attributes }

let type_term :=
    | name=IDENTIFIER; { Term.make_label (loc $sloc) name }
    | op=type_operator; LPAR; ~=opt_named_type_term; RPAR; { Term.make_type_operation (loc $sloc) op opt_named_type_term }
    | typename=IDENTIFIER; LLBRACKET; ~=opt_named_type_term; RRBRACKET; { Term.make_param_type (loc $sloc) typename opt_named_type_term }
    | LPAR; args=tclist1(opt_named_type_term); RPAR; { Term.make_tuple (loc $sloc) args }
    | label=IDENTIFIER; LPAR; args=tclist1(opt_named_type_term); RPAR;
    {   Term.make_labelled_tuple (loc $sloc) label args }
    | LBRACKET; fields=tclist1(record_field); RBRACKET; { Term.make_record (loc $sloc) fields }
    | label=IDENTIFIER; LBRACKET; fields=tclist1(record_field); RBRACKET;
    {   Term.make_labelled_record (loc $sloc) label fields }
    | CONSTANTS_SET; LPAR; labels=tclist1(IDENTIFIER); RPAR; { ConstantsSet {loc=(loc $sloc); labels} }
    | FUN; from_type=opt_named_type_term; ARROW; to_type=opt_named_type_term; { Function {loc=(loc $sloc); from_type; to_type; total = true}}
    | PARTIAL; from_type=opt_named_type_term; ARROW; to_type=opt_named_type_term; { Function {loc=(loc $sloc); from_type; to_type; total = false}}

let type_operator :=
    | POWERSET; { Powerset }
    | POWERSET_FINITE; { Powerset_Finite }
    | LIST0; { List0 }
    | LIST1; { List1 }
    | OPTION; { Option }

let named_type_term ==
    name=IDENTIFIER; COLON; ~=type_term; { (name, type_term) }

let opt_named_type_term ==
    | name=IDENTIFIER; COLON; ~=type_term; { (Some name, type_term) }
    | ~=type_term; { (None, type_term) }

let record_field := ~=named_type_term; ~=type_attributes;
    { Term.make_record_field (loc $sloc) named_type_term type_attributes }

let math_layout :=
    | IDENTIFIER; { Unspecified }
    | LPAR; inner=clist0(math_layout); RPAR; { Horizontal inner }
    | IDENTIFIER; LPAR; inner=clist0(math_layout); RPAR; { Horizontal inner }
    | LBRACKET; inner=clist0(math_layout); RBRACKET; { Vertical inner }
    | IDENTIFIER; LBRACKET; inner=clist0(math_layout); RBRACKET; { Vertical inner }

let render_types :=
    RENDER; name=IDENTIFIER; ~=render_types_attributes; EQ; pointers=clist1(type_subset_pointer);
    {   Elem_RenderTypes (TypesRender.make (loc $sloc) name pointers render_types_attributes) }

let type_subset_pointer :=
    | type_name=IDENTIFIER; LPAR; MINUS; RPAR; { (type_name, []) }
    | type_name=IDENTIFIER; LPAR; variant_names=tclist1(IDENTIFIER); RPAR; { (type_name, variant_names) }

let render_types_attributes ==
    pairs=list(render_types_attribute); { pairs }

let render_types_attribute :=
    | NO_LHS_HYPERTARGETS; { (No_LHS_Hypertargets, FlagAttribute) }

let opt_relation_rule := { None }
    | EQ; ~=rule; { Some rule }

let rule := rule_elements=list1(rule_element); { rule_elements }

let rule_element :=
    | ~=judgment; SEMI; { Rule.Judgment judgment }
    | ~=rule_case; { Rule.Cases [ rule_case ] }

let rule_case := CASE; name=IDENTIFIER; LBRACE; elements=list(rule_element); RBRACE;
      { Rule.make_case name elements }

let judgment :=
    | ~=maybe_output_expr; ~=expr; ~=judgment_attributes;
      { Rule.make_judgement expr ~is_output:maybe_output_expr judgment_attributes  }
    | ~=judgment_expr; ~=judgment_attributes;
      { Rule.make_judgement judgment_expr ~is_output:false judgment_attributes }

let index_judgement :=
    | INDEX; LPAR; index=IDENTIFIER; COMMA; list_var=IDENTIFIER; COLON; body=transition_expr; RPAR;
      { Expr.Indexed { loc=(loc $sloc); index; list_var; body } }

let var_expr := id=IDENTIFIER; { Expr.make_var (loc $sloc) id }

let expr :=
    | var_expr
    | args=plist1(expr);
      { Expr.make_tuple (loc $sloc) args }
    | lhs=expr; args=plist0(expr);
      { Expr.make_application (loc $sloc) lhs args }
    | base=expr; DOT; field=IDENTIFIER;
      { Expr.FieldAccess { loc=(loc $sloc); base; field } }
    | list_var=IDENTIFIER; LBRACKET; index=expr; RBRACKET;
      { Expr.make_list_index (loc $sloc) list_var index }
    | label_opt=ioption(IDENTIFIER); LBRACKET; fields=tclist1(field_and_value); RBRACKET;
      { Expr.make_record (loc $sloc) label_opt fields }
    | base=expr; LPAR; fields=tclist1(field_and_value); RPAR;
      { Expr.make_record_update (loc $sloc) base fields }
    | lhs=expr; ~=infix_expr_operator; rhs=expr;
      { Expr.make_operator_application (loc $sloc) infix_expr_operator [lhs; rhs] }
    | IF; cond=expr; THEN; then_branch=expr; ELSE; else_branch=expr;
      { Expr.make_operator_application (loc $sloc) "if_then_else" [cond; then_branch; else_branch] }
    | cond_expr

let cond_expr :=
    | COND; LPAR; cases=tclist1(cond_case); RPAR;
      { Expr.make_operator_application (loc $sloc) "cond_op" cases }
let cond_case :=
    | condition=expr; COLON; result=expr; { Expr.make_operator_application (loc $sloc) "cond_case" [condition; result] }

let maybe_output_expr ==
    | { false }
    | MINUS_MINUS; { true }

let judgment_expr :=
    | transition_expr
    | LPAR; ~=transition_expr; RPAR;
      { Expr.make_tuple (loc $sloc) [ transition_expr ] }
    | index_judgement
    | LPAR; ~=index_judgement; RPAR;
      { Expr.make_tuple (loc $sloc) [ index_judgement ] }

let transition_expr :=
    | lhs=expr; ARROW; rhs=transition_output_expr; ~=short_circuit;
      { Expr.Transition { loc=(loc $sloc); lhs; rhs; short_circuit } }

let transition_output_expr :=
    | var_expr
    | args=plist1(transition_output_expr);
      { Expr.make_tuple (loc $sloc) args }
    | label_as_var=var_expr; args=plist1(transition_output_expr);
      { Expr.make_application (loc $sloc) label_as_var args }
    | list_var=IDENTIFIER; LBRACKET; index=transition_output_expr; RBRACKET;
      { Expr.make_list_index (loc $sloc) list_var index }
    | lhs=transition_output_expr; ~=infix_expr_operator; rhs=transition_output_expr;
      { Expr.make_operator_application (loc $sloc) infix_expr_operator [lhs; rhs] }

let short_circuit :=
    | { None } (* Short-circuiting expressions will be inserted automatically. *)
    | VDASH; (* Explicitly no alternatives. *)
      { Some [] }
    | VDASH; alternatives=clist1(short_circuit_expr);
      { Some alternatives }

let short_circuit_expr :=
    | var_expr
    | lhs=var_expr; args=plist0(var_expr);
      { Expr.make_application (loc $sloc) lhs args }

let infix_expr_operator ==
    | COLON_EQ; { "assign" }
    | EQ_COLON; { "reverse_assign" }
    | EQ; { "equal" }
    | MINUS; { "num_minus" }
    | PLUS;  { "num_plus" }
    | TIMES; { "num_times" }
    | DIVIDE; { "num_divide" }
    | EXPONENT; { "num_exponent" }
    | AND; { "and" }
    | OR; { "or" }
    | IN; { "member" }
    | NOT_IN; { "not_member" }
    | IFF; { "iff" }
    | LE; { "less_or_equal" }
    | LT; { "less_than" }
    | GE; { "greater_or_equal" }
    | GT; { "greater_than" }
    | NEQ; { "not_equal" }

let field_and_value == field=IDENTIFIER; COLON; value=expr; { (field, value) }

let judgment_attributes ==
    pairs=list(judgment_attribute); { pairs }

let judgment_attribute == math_layout_attribute

let render_rule :=
  | RENDER; RULE; name=IDENTIFIER; EQ; relation_name=IDENTIFIER; rule_name=pared(rule_name);
    { Elem_RenderRule (RuleRender.make (loc $sloc) ~name ~relation_name rule_name) }
  | RENDER; RULE; name=IDENTIFIER;
    { Elem_RenderRule (RuleRender.make (loc $sloc) ~name ~relation_name:name []) }
    (** Stands for the entire rule for the given relation. *)

let rule_name :=
  | ~=rule_path; { rule_path }
  | MINUS; { [ "" ] }
    (** The empty string is a prefix of every rule name. *)

let rule_path := name=IDENTIFIER; { [name] }
  | name=IDENTIFIER; DOT; rest=rule_path; { name :: rest }

(* ---------------------------------------- *)
(* Grammar declarations                     *)
(* ---------------------------------------- *)

let grammar_definition :=
    GRAMMAR; declarations=braced(list(grammar_declaration));
    { Elem_Grammar (Grammar.make (loc $sloc) declarations) }

let grammar_declaration :=
    | PERCENT_TOKEN; opt_value_term=ioption(angled(type_term)); name=IDENTIFIER;
      attributes=list(grammar_attribute);
      { Grammar.Token (Grammar.make_token (loc $sloc) name opt_value_term attributes) }
    | LET; name=IDENTIFIER; param_opt=ioption(pared(grammar_parameter));
      COLON; result_type=type_term; attributes=list(grammar_attribute);
      is_inline=grammar_definition_kind;
      productions=grammar_productions;
      { Grammar.make_nonterminal (loc $sloc) ~name ~param_opt ~result_type ~is_inline ~productions
          ~attribute_pairs:attributes }

let grammar_parameter ==
    symbol_name=IDENTIFIER; COLON; result_type_name=IDENTIFIER;
    { Grammar.{ symbol_name; result_type_name } }

let grammar_definition_kind :=
    | COLON_EQ; { false }
    | EQ_EQ; { true }

let grammar_productions :=
    | { [] }
    | ioption(VDASH); productions=separated_nonempty_list(VDASH, grammar_production);
      { productions }

let grammar_production :=
    components=list(terminated(grammar_production_component, SEMI)); action=grammar_action;
    case_name=ioption(grammar_case_attribute);
    { Grammar.{ loc=loc $sloc; components; action; case_name } }

let grammar_binding ==
    | { Grammar.Unbound }
    | name=IDENTIFIER; EQ; { Grammar.Named name }
    | TILDE; EQ; { Grammar.Implicit }

let grammar_production_component :=
    binding=grammar_binding; symbol=grammar_symbol;
    { Grammar.make_production_component (loc $sloc) symbol binding }

let grammar_symbol :=
    name=IDENTIFIER; argument_opt=ioption(pared(grammar_symbol));
    { Grammar.make_symbol (loc $sloc) name argument_opt }

let grammar_action :=
    | expression=braced(expr);
      { Grammar.ActionExpression expression }
    | body=braced(rule);
      { Grammar.ActionRule body }
    | label=angled(IDENTIFIER);
      { Grammar.ActionTupleLabel label }

let grammar_attribute := math_macro_attribute

let grammar_case_attribute :=
    | AT_CASE; name=IDENTIFIER; { name }

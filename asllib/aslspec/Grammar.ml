(** Grammar lowering, independent of specification checking. *)

open AST
open GrammarAST
module StringMap = Map.Make (String)
module StringSet = Set.Make (String)

(** Build generated identifiers and recover source grammar names. *)
module Names = struct
  let token_prefix = AST.reserved_prefix ^ "Token_"
  let token_type_prefix = token_prefix ^ "Type_"
  let token_value_prefix = token_prefix ^ "Value_"
  let nonterminal_type_prefix = AST.reserved_prefix ^ "Nonterminal_"
  let production_prefix = AST.reserved_prefix ^ "Production_"
  let build_relation_prefix = AST.reserved_prefix ^ "Build_"
  let case_name_prefix = AST.reserved_prefix ^ "case_"
  let child_node_prefix = AST.reserved_prefix ^ "node_"

  (** The input variable of each generated builder, named [Spec_parsed]. *)
  let parsed_variable = AST.reserved_prefix ^ "parsed"

  (** [token_type name] returns the generated token type name, for example
      ["Spec_Token_Type_INT_LIT"] for ["INT_LIT"]. *)
  let token_type name = token_type_prefix ^ name

  (** [token_value name] returns the generated token label, for example
      ["Spec_Token_Value_INT_LIT"] for ["INT_LIT"]. *)
  let token_value name = token_value_prefix ^ name

  (** [nonterminal_type name] returns the generated parse-tree type name, for
      example ["Spec_Nonterminal_value"] for ["value"]. *)
  let nonterminal_type name = nonterminal_type_prefix ^ name

  (** [production name number] returns the label for production [number] of
      [name], for example ["Spec_Production_value_1"] for ["value"] and [1]. *)
  let production name number =
    production_prefix ^ name ^ "_" ^ string_of_int number

  (** [build_relation name] returns the builder name, for example
      ["Spec_Build_value"] for ["value"]. *)
  let build_relation name = build_relation_prefix ^ name

  (** [case_name number] returns a generated case name, for example
      ["Spec_case_1"] for [1]. *)
  let case_name number = case_name_prefix ^ string_of_int number

  (** [child_node binding_name] returns a child parse-node variable name, for
      example ["Spec_node_e"] for binding ["e"]. *)
  let child_node binding_name = child_node_prefix ^ binding_name

  (** [nonterminal_name id] returns the source nonterminal name, for example
      ["value"] for ["Spec_Nonterminal_value"]. *)
  let nonterminal_name id =
    Utils.string_remove_prefix ~prefix:nonterminal_type_prefix id

  (** [token_name_opt id] returns the source token name when [id] names a
      generated token type, for example [Some "INT_LIT"] for
      ["Spec_Token_Type_INT_LIT"]. *)
  let token_name_opt id =
    if String.starts_with ~prefix:token_type_prefix id then
      Some (Utils.string_remove_prefix ~prefix:token_type_prefix id)
    else None
end

type production_case = { build_relation_name : string; case_name : string }
(** Identifies a production's case in its generated build relation. *)

type env = {
  symbol_to_type_reference : Term.t StringMap.t;
      (** Type references: ["INT_LIT"] maps to a [Term.Label] for
          [Spec_Token_Type_INT_LIT], and ["value"] to one for
          [Spec_Nonterminal_value]. *)
  symbol_to_parse_type : Type.t StringMap.t;
      (** Generated type definitions: ["INT_LIT"] maps to the definition named
          [Spec_Token_Type_INT_LIT], and ["value"] to the definition named
          [Spec_Nonterminal_value]. *)
  build_relations : Relation.t StringMap.t;
      (** Build relations: ["value"] maps to the definition named
          [Spec_Build_value]. *)
  production_cases : production_case StringMap.t;
      (** Production labels to case references: ["Spec_Production_value_1"] maps
          to relation [Spec_Build_value] and case [Spec_case_1]. *)
}
(** Generated definitions and type references. Symbol maps use source grammar
    names as keys. Parameterised definitions use names without arguments, such
    as ["clist"]. *)

let nonterminal_name = Names.nonterminal_name
let token_name_opt = Names.token_name_opt

(** [declarations_of ast] returns declarations from all grammar blocks in [ast],
    in source order. *)
let declarations_of ast =
  List.concat_map
    (function
      | Elem_Grammar { declarations } -> declarations | Elem_Ordinary _ -> [])
    ast

(** Generate token and parse-tree type definitions from grammar declarations. *)
module ParseTrees = struct
  (** [register_type_references env declarations] records parse-tree type
      references in [env.symbol_to_type_reference]. Parameterised nonterminals
      are registered by name, without their arguments. *)
  let register_type_references env declarations =
    let symbol_to_type_reference =
      List.fold_left
        (fun types declaration ->
          let loc, name, type_name =
            match declaration with
            | Token { loc; name } -> (loc, name, Names.token_type name)
            | Nonterminal { loc; name } ->
                (loc, name, Names.nonterminal_type name)
          in
          let term = Term.make_label loc type_name in
          StringMap.add name term types)
        env.symbol_to_type_reference declarations
    in
    { env with symbol_to_type_reference }

  (** [lower_token token] generates the ordinary type definition for [token].
      For example, [%token <Z> INT_LIT] becomes
      [typedef Spec_Token_Type_INT_LIT = Spec_Token_Value_INT_LIT(Z);], and
      [%token PLUS] becomes
      [typedef Spec_Token_Type_PLUS = Spec_Token_Value_PLUS;]. Token attributes
      are attached to the generated type. *)
  let lower_token (token : token) =
    let type_name = Names.token_type token.name in
    let token_label = Names.token_value token.name in
    let term =
      match token.opt_value_term with
      | None -> Term.make_label token.loc token_label
      | Some payload ->
          Term.make_labelled_tuple token.loc token_label [ (None, payload) ]
    in
    let variant = TypeVariant.make Term.TypeKind_Generic term [] in
    Type.make token.loc ~type_kind:Term.TypeKind_Generic ~name:type_name
      ~param_opt:None ~variants:[ variant ]
      ~attribute_pairs:(Attributes.bindings token.att)

  (** [lower_symbol_type env ~param_name_opt symbol] returns the parse-tree type
      for [symbol], handling three cases:

      1. A registered symbol uses its registered type: [expr] becomes
      [Spec_Nonterminal_expr], and [INT_LIT] becomes [Spec_Token_Type_INT_LIT].

      2. For [clist(X)] with [param_name_opt] set to [Some "X"], the argument
      names the formal parameter and keeps its name. The result is
      [Spec_Nonterminal_clist[[X]]].

      3. For [clist(expr)] with no formal parameter or a different one, the
      argument uses its registered type. The result is
      [Spec_Nonterminal_clist[[Spec_Nonterminal_expr]]].

      Arguments are lowered recursively, so these cases also handle nested
      parameterised nonterminals. *)
  let rec lower_symbol_type env ~param_name_opt symbol =
    let type_name =
      match param_name_opt with
      | Some parameter when String.equal parameter symbol.name ->
          (* [X] in [let clist(X) := ...] keeps its name as a type parameter. *)
          parameter
      | Some _ | None -> (
          (* This lookup succeeds: [Check.check_symbol] rejects undeclared
             names, and [register_type_references] registers every declaration. *)
          match StringMap.find symbol.name env.symbol_to_type_reference with
          | Term.Label { label } -> label
          | Term.Parameter _ | Term.TypeOperator _ | Term.ParamType _
          | Term.Tuple _ | Term.Record _ | Term.ConstantsSet _ | Term.Function _
            ->
              (* [register_type_references] stores only [Term.Label] values. *)
              assert false)
    in
    match symbol.argument_opt with
    | None -> Term.make_label symbol.loc type_name
    | Some argument ->
        let argument_term = lower_symbol_type env ~param_name_opt argument in
        Term.make_param_type symbol.loc type_name (None, argument_term)

  (** [lower_production_symbol env ~param_name_opt symbol] returns the
      parse-tree type of [symbol], with its binding name, if any. An implicit
      binding uses the symbol's name, so [~=expr] binds [expr] and
      [~=clist(expr)] binds [clist]. *)
  let lower_production_symbol env ~param_name_opt symbol =
    let binding_name_opt =
      match symbol.binding with
      | Named name -> Some name
      | Implicit -> Some symbol.symbol.name
      | Unbound -> None
    in
    (binding_name_opt, lower_symbol_type env ~param_name_opt symbol.symbol)

  (** [lower_production env ~param_name_opt ~type_kind name number production]
      generates a labelled tuple for [production] of nonterminal [name], using
      its [type_kind]. [number] is the one-based position of [production] within
      the definition of its containing nonterminal [name]. For example,
      production 1 of [value] gets the label [Spec_Production_value_1].
      Component order is preserved. *)
  let lower_production env ~param_name_opt ~type_kind name number production =
    let label = Names.production name number in
    let args =
      List.map (lower_production_symbol env ~param_name_opt) production.symbols
    in
    let term = Term.make_labelled_tuple production.loc label args in
    TypeVariant.make type_kind term []

  (** [lower_nonterminal env ~loc ~name ~param_name_opt ~is_inline ~attributes
       productions] generates the parse-tree type for [name], with one labelled
      tuple per production. The type parameter, if any, is [param_name_opt]. The
      type kind records whether the definition uses [==]. Child nonterminals use
      their generated names, allowing forward references and recursion.
      Attributes are passed to the generated type. An empty production list
      generates an empty type, allowing references to nonterminals not yet
      migrated. *)
  let lower_nonterminal env ~loc ~name ~param_name_opt ~is_inline ~attributes
      productions =
    let type_kind = Term.TypeKind_Grammar { is_inline } in
    let variants =
      List.mapi
        (fun i production ->
          lower_production env ~param_name_opt ~type_kind name (i + 1)
            production)
        productions
    in
    Type.make loc ~type_kind
      ~name:(Names.nonterminal_type name)
      ~param_opt:param_name_opt ~variants
      ~attribute_pairs:(Attributes.bindings attributes)

  (** [lower_declaration env declaration] generates ordinary definitions (e.g.,
      parse tree types) for [declaration] in [env]. *)
  let lower_declaration env = function
    | Token token ->
        let definition = lower_token token in
        {
          env with
          symbol_to_parse_type =
            StringMap.add token.name definition env.symbol_to_parse_type;
        }
    | Nonterminal { loc; name; param_opt; productions; is_inline; att } ->
        let param_name_opt =
          Option.map (fun parameter -> parameter.symbol_name) param_opt
        in
        let definition =
          lower_nonterminal env ~loc ~name ~param_name_opt ~is_inline
            ~attributes:att productions
        in
        {
          env with
          symbol_to_parse_type =
            StringMap.add name definition env.symbol_to_parse_type;
        }

  (** [lower env declarations] registers grammar symbols and generates their
      token and parse-tree types in [env]. *)
  let lower env declarations =
    let env = register_type_references env declarations in
    List.fold_left lower_declaration env declarations
end

(** Check grammar declarations and symbol references before lowering. *)
module Check = struct
  (** Information used to check grammar symbol references. *)
  type symbol_kind =
    | TokenKind of { has_payload : bool }
    | NonterminalKind of { is_parameterised : bool }

  (** [is_formal_parameter ~param_name_opt name] tests whether [name] is the
      enclosing nonterminal's formal grammar-symbol parameter. For
      [let list(X : T) : list0(T) := ...], only ["X"] matches. Without a
      parameter, no name matches. *)
  let is_formal_parameter ~param_name_opt name =
    match param_name_opt with
    | None -> false
    | Some param_name -> String.equal param_name name

  (** [check_symbol symbols ~param_name_opt ~containing_nonterminal symbol]
      checks that [symbol] and its arguments are declared in [symbols] and that
      required arguments are present. The formal parameter name [param_name_opt]
      is also accepted. [containing_nonterminal] names the nonterminal
      containing the production. *)
  let rec check_symbol symbols ~param_name_opt ~containing_nonterminal symbol =
    (* Formal parameters are declared in the nonterminal header, so skip
       their lookup in the global symbol map. *)
    (if not (is_formal_parameter ~param_name_opt symbol.name) then
       match StringMap.find_opt symbol.name symbols with
       | None ->
           Error.undefined_reference symbol.loc symbol.name
             containing_nonterminal
       | Some (NonterminalKind { is_parameterised = true }) ->
           if Option.is_none symbol.argument_opt then
             Error.missing_grammar_argument symbol.loc symbol.name
       | Some (TokenKind _)
       | Some (NonterminalKind { is_parameterised = false }) ->
           ());
    (* check the parameter's argument, if there is one. *)
    Option.iter
      (check_symbol symbols ~param_name_opt ~containing_nonterminal)
      symbol.argument_opt

  (** [check_binding symbols ~param_name_opt production_symbol] checks that
      payload tokens and nonterminals are bound, and payload-free tokens are
      unbound. Checks for formal parameters are deferred until full support for
      parameterised productions is added.

      Precondition:

      1. Checked symbol: [check_symbol] has validated
      [production_symbol.symbol]. This is established by [check_production]. *)
  let check_binding symbols ~param_name_opt production_symbol =
    let { symbol; binding; loc } = production_symbol in
    (* Formal parameters can represent nonterminals or tokens with or without
       payloads. TODO: Check their bindings when adding full support for
       parameterised productions. *)
    if not (is_formal_parameter ~param_name_opt symbol.name) then
      let requires_binding =
        (* The "Checked symbol" precondition guarantees this lookup succeeds. *)
        match StringMap.find symbol.name symbols with
        | TokenKind { has_payload } -> has_payload
        | NonterminalKind _ -> true
      in
      match binding with
      | Unbound ->
          if requires_binding then Error.missing_grammar_binding loc symbol.name
      | Named _ | Implicit ->
          if not requires_binding then
            Error.unexpected_grammar_binding loc symbol.name

  (** [check_no_case_blocks loc action] rejects case blocks in [action] at
      [loc]. *)
  let check_no_case_blocks loc = function
    | ActionExpression _ | ActionTupleLabel _ -> ()
    | ActionRule elements ->
        List.iter
          (function
            | Rule.Judgment _ -> ()
            | Rule.Cases _ -> Error.cases_in_grammar_action loc)
          elements

  (** [check_production symbols ~param_name_opt ~containing_nonterminal
       production] checks symbol references, required bindings, and unique
      binding names in [production]. For example, [~=value; value=expr] binds
      [value] twice. The action must not contain case blocks. *)
  let check_production symbols ~param_name_opt ~containing_nonterminal
      production =
    let _bindings =
      List.fold_left
        (fun bindings symbol ->
          check_symbol symbols ~param_name_opt ~containing_nonterminal
            symbol.symbol;
          check_binding symbols ~param_name_opt symbol;
          let binding_name_opt =
            match symbol.binding with
            | Unbound -> None
            | Named name -> Some name
            | Implicit -> Some symbol.symbol.name
          in
          match binding_name_opt with
          | None -> bindings
          | Some name ->
              if StringSet.mem name bindings then
                Error.duplicate_grammar_binding symbol.loc name;
              StringSet.add name bindings)
        StringSet.empty production.symbols
    in
    check_no_case_blocks production.loc production.action

  (** [add_unique_definition symbols loc name kind] records [name] and [kind],
      or reports a duplicate definition at [loc]. *)
  let add_unique_definition symbols loc name kind =
    if StringMap.mem name symbols then Error.duplicate_definition loc name;
    StringMap.add name kind symbols

  (** [add_declaration symbols declaration] records the name and kind of
      [declaration] in [symbols], rejecting duplicate names. *)
  let add_declaration symbols = function
    | Token { loc; name; opt_value_term } ->
        add_unique_definition symbols loc name
          (TokenKind { has_payload = Option.is_some opt_value_term })
    | Nonterminal { loc; name; param_opt } ->
        add_unique_definition symbols loc name
          (NonterminalKind { is_parameterised = Option.is_some param_opt })

  (** [check_case_names nonterminal productions] rejects repeated [@case] names
      within [nonterminal]. (Other nonterminals may reuse these names.) *)
  let check_case_names nonterminal productions =
    let _names =
      List.fold_left
        (fun seen_names { loc; case_name } ->
          match case_name with
          | None ->
              seen_names
              (* Unnamed productions are skipped: their generated names
               are unique via the reserved Spec_ prefix.*)
          | Some name ->
              if StringSet.mem name seen_names then
                Error.duplicate_grammar_case loc nonterminal name;
              StringSet.add name seen_names)
        StringSet.empty productions
    in
    ()

  (** [check declarations] checks declarations for duplicate names, then checks
      the symbols used in productions. *)
  let check declarations =
    (* Maps symbol names to their kinds. *)
    let empty_symbols = StringMap.empty in
    let symbols = List.fold_left add_declaration empty_symbols declarations in
    (* Check all symbol references inside productions, including arguments of
       parameterised nonterminals, using the complete symbol map. *)
    List.iter
      (function
        | Nonterminal { name; param_opt; productions } ->
            check_case_names name productions;
            let param_name_opt =
              Option.map (fun parameter -> parameter.symbol_name) param_opt
            in
            List.iter
              (check_production symbols ~param_name_opt
                 ~containing_nonterminal:name)
              productions
        | Token _ -> ())
      declarations
end

(** Generate ordinary build relations for unparameterised grammars. *)
module Build = struct
  (** [build_relation_for_nonterminal env name] returns the registered builder
      for the source nonterminal [name], for example [Spec_Build_value] for
      ["value"]. *)
  let build_relation_for_nonterminal env name =
    (* [lower] registers every non-parameterised builder first, so this lookup
       succeeds. *)
    StringMap.find name env.build_relations

  exception Unsupported_nonterminal
  (** Raised when a builder needs a parameterised nonterminal. *)

  type resolved_symbol =
    | TokenSymbol of { token_label : string; binding_name_opt : string option }
        (** A token with its generated label and optional payload binding. *)
    | NonterminalSymbol of { relation : Relation.t; binding_name : string }
        (** A nonterminal with its registered builder and binding. . *)

  type lowered_symbol = {
    node_pattern : Expr.t;
        (** Matches this symbol's component in the parent parse node. This is
            used for deconstructing the parse tree node. *)
    build_premise_opt : Rule.rule_element option;
        (** Builds the child node, if this component is a nonterminal. *)
    built_value_opt : Expr.t option;
        (** The token payload or built child value; [None] for valueless tokens.
            This is used as an argument for actions of the form [< Label >]. *)
  }
  (** The pieces generated for one production component. For [e=expr], the
      fields represent:
      {v
node_pattern        = Spec_node_e
build_premise_opt   = Some (Spec_Build_expr(Spec_node_e) -> e)
built_value_opt     = Some e
      v}
      [Spec_node_e] is the child parse node; [e] is its built value. *)

  (** [register_signature env loc name result_type] records the builder's
      signature in [env]. A builder relation accepts one argument - the parse
      tree node - and returns [result_type]. *)
  let register_signature env loc nonterminal_name result_type =
    let nonterminal_parse_type = Names.nonterminal_type nonterminal_name in
    let input_arg =
      [
        (Some Names.parsed_variable, Term.make_label loc nonterminal_parse_type);
      ]
    in
    let relation =
      Relation.make loc
        (Names.build_relation nonterminal_name)
        Relation.RelationProperty_Relation None input_arg [ result_type ] []
        (* No rule. *) None
    in
    {
      env with
      build_relations =
        StringMap.add nonterminal_name relation env.build_relations;
    }

  (** [resolve_symbol env production_symbol] returns [TokenSymbol] with label
      [Spec_Token_Value_LPAR] and no binding for [LPAR], or [NonterminalSymbol]
      with binding ["e"] and builder [Spec_Build_expr] for [e=expr]. A
      nonterminal's binding is checked before constructing the result.
      Parameterised symbols raise [Unsupported_nonterminal].

      Preconditions:

      1. Checked symbol: [Check.check_symbol] has validated
      [production_symbol.symbol].

      2. Registered builders: the signature pass of [Build.lower] is complete.
  *)
  let resolve_symbol env { loc; binding; symbol } =
    let () =
      match symbol.argument_opt with
      | Some _ -> raise Unsupported_nonterminal
      | None -> ()
    in
    match StringMap.find_opt symbol.name env.build_relations with
    | None ->
        (* After rejecting parameterised symbols, the "Checked symbol" and
           "Registered builders" preconditions ensure only tokens lack builders. *)
        (* [i=INT_LIT] gives [Some "i"]; [LPAR] gives [None]. *)
        let binding_name_opt =
          match binding with
          | Unbound -> None
          | Named name -> Some name
          | Implicit -> Some symbol.name
        in
        let token_label = Names.token_value symbol.name in
        TokenSymbol { token_label; binding_name_opt }
    | Some relation ->
        let binding_name =
          match binding with
          | Named name -> name
          | Implicit -> symbol.name
          | Unbound -> Error.missing_grammar_binding loc symbol.name
        in
        NonterminalSymbol { binding_name; relation }

  (** [lower_production_symbol env production_symbol] returns the parse-tree
      pattern, child-building premise and built value for [production_symbol].
      For the production [LPAR; e=expr; RPAR; { e }], [LPAR] and [RPAR]
      contribute only token patterns [Spec_Token_Value_LPAR] and
      [Spec_Token_Value_RPAR]. The component [e=expr] contributes the pattern
      [Spec_node_e], the premise [Spec_Build_expr(Spec_node_e) -> e], and the
      built value [e].

      An implicit binding [~=expr] instead uses [Spec_node_expr] and [expr].

      Preconditions:

      1. Checked bindings: [Check.check] has validated symbol references and
      ensured bindings are valid and unique within the production.

      2. Registered builders: the signature pass of [Build.lower] is complete.
  *)
  let lower_production_symbol env production_symbol =
    let resolved_symbol = resolve_symbol env production_symbol in
    let loc = production_symbol.loc in
    match resolved_symbol with
    | TokenSymbol { token_label; binding_name_opt } ->
        let bound_var_opt = Option.map (Expr.make_var loc) binding_name_opt in
        (* [LPAR] matches [Spec_Token_Value_LPAR]. A payload token such as
           [i=INT_LIT] matches [Spec_Token_Value_INT_LIT(i)] and binds [i]. *)
        let node_pattern =
          (* By "Checked bindings", a binding exists exactly when the token
             has a payload, so this selects the correct constructor form. *)
          match bound_var_opt with
          | None -> Expr.make_var loc token_label
          | Some payload -> Expr.make_labelled_tuple loc token_label [ payload ]
        in
        {
          node_pattern;
          (* Tokens need no building premise. *)
          build_premise_opt = None;
          built_value_opt = bound_var_opt;
        }
    | NonterminalSymbol { binding_name; relation } ->
        (* Use [Spec_node_e] for this child. "Checked bindings" ensures child
           names are distinct. *)
        let child_node = Expr.make_var loc (Names.child_node binding_name) in
        (* Construct the call [Spec_Build_expr(Spec_node_e)]. *)
        let lhs =
          Expr.make_application loc
            (Expr.make_var loc relation.name)
            [ child_node ]
        in
        (* The child builder returns [e], which the action can then use. *)
        let rhs = Expr.make_var loc binding_name in
        (* Form the premise [Spec_Build_expr(Spec_node_e) -> e]. *)
        let expr = Expr.Transition { loc; lhs; rhs; short_circuit = None } in
        (* Keep this premise for checking, but hide it when rendering actions. *)
        let premise =
          Rule.Judgment
            (Rule.make_judgement expr ~is_output:false
               [ (AttributeKey.Hide, FlagAttribute) ])
        in
        {
          node_pattern = child_node;
          build_premise_opt = Some premise;
          built_value_opt = Some rhs;
        }

  (** [lower_action loc arguments action] expands action shorthands into an
      ordinary rule body. *)
  let lower_action loc arguments = function
    | ActionRule rule -> rule
    | ActionExpression expr ->
        [ Rule.Judgment (Rule.make_judgement expr ~is_output:true []) ]
    | ActionTupleLabel label ->
        let expr =
          match arguments with
          | [] -> Expr.make_var loc label
          | _ :: _ ->
              (* [Spec.Check.CheckRules.check_expr_well_formed] checks that
                 [arguments] has the number of components required by [label]. *)
              Expr.make_application loc (Expr.make_var loc label) arguments
        in
        [ Rule.Judgment (Rule.make_judgement expr ~is_output:true []) ]

  (** [lower_production env name number production] generates a rule body.

      We use the following example to demonstrate the construction using inline
      comments. For [name = "pattern"] and [number = 2], with production:
      {v
e1=expr; SLICING; e2=expr; < Pattern_Range >
      v}
      the returned body is:
      {v
// match_premise
Spec_parsed =: Spec_Production_pattern_2(
  Spec_node_e1, Spec_Token_Value_SLICING, Spec_node_e2);

// child_premises
Spec_Build_expr(Spec_node_e1) -> e1;
Spec_Build_expr(Spec_node_e2) -> e2;

// lowered_author_action
--
Pattern_Range(e1, e2);
      v}
      [match_premise] and [child_premises] carry the internal [@hide] flag. *)
  let lower_production env name number { loc; symbols; action } =
    (* Lower [e1=expr], [SLICING] and [e2=expr] separately. *)
    let components = List.map (lower_production_symbol env) symbols in
    (* Collect [Spec_node_e1; Spec_Token_Value_SLICING; Spec_node_e2]. *)
    let node_patterns =
      List.map (fun { node_pattern } -> node_pattern) components
    in
    (* Combine [node_patterns] under the label [Spec_Production_pattern_2]. *)
    let production_label = Names.production name number in
    let production_pattern =
      Expr.make_labelled_tuple loc production_label node_patterns
    in
    (* Form [Spec_parsed =: production_pattern]. *)
    let match_expr =
      Expr.make_operator_application loc "reverse_assign"
        [ Expr.make_var loc Names.parsed_variable; production_pattern ]
    in
    (* Add the parse node deconstruction premise. *)
    let match_premise =
      Rule.Judgment
        (Rule.make_judgement match_expr ~is_output:false
           [ (AttributeKey.Hide, FlagAttribute) ])
    in
    (* Add the builder calls for each nonterminal symbol, in source order.
       For example [e1] and [e2]. *)
    let child_premises =
      List.filter_map
        (fun { build_premise_opt } -> build_premise_opt)
        components
    in
    (* [built_values] is [e1; e2]; [SLICING] contributes no value. *)
    let built_values =
      (* Collect token payloads and built nonterminal values, in source order,
         as arguments for [< Label >] actions. *)
      List.filter_map (fun { built_value_opt } -> built_value_opt) components
    in
    (* Handle shorthand rule expressions and turn [< Pattern_Range >]
       into the conclusion [Pattern_Range(e1, e2)]. *)
    let lowered_author_action = lower_action loc built_values action in
    (match_premise :: child_premises) @ lowered_author_action

  (** [lower_rule env name productions] generates one case per production,
      preserving authored [@case] names, and records each production's case in
      the returned environment. *)
  let lower_rule env name productions =
    let numbered_productions =
      List.mapi (fun i production -> (i + 1, production)) productions
    in
    let env, cases =
      List.fold_left_map
        (fun env (number, (production : production)) ->
          let case_name =
            match production.case_name with
            | Some name ->
                (* [Check.check_case_names] rejects duplicates within this rule,
                   so the authored name can be used directly. *)
                name
            | None -> Names.case_name number
          in
          let elements = lower_production env name number production in
          let production_case =
            { build_relation_name = Names.build_relation name; case_name }
          in
          let env =
            {
              env with
              production_cases =
                StringMap.add
                  (Names.production name number)
                  production_case env.production_cases;
            }
          in
          (env, Rule.make_case case_name elements))
        env numbered_productions
    in
    (env, [ Rule.make_cases cases ])

  (** [generate_and_update_rule env nonterminal_name productions] adds rules to
      the registered builder for the non-parameterised nonterminal
      [nonterminal_name] with list of [productions]. Empty definitions and
      definitions using parameterised nonterminals keep their signatures without
      rules. *)
  let generate_and_update_rule env nonterminal_name productions =
    let relation = build_relation_for_nonterminal env nonterminal_name in
    let env, rule_opt =
      try
        match productions with
        | [] -> (env, None)
        | _ :: _ ->
            let env, rule = lower_rule env nonterminal_name productions in
            (env, Some rule)
      with Unsupported_nonterminal -> (env, None)
    in
    {
      env with
      build_relations =
        StringMap.add nonterminal_name
          { relation with Relation.rule_opt }
          env.build_relations;
    }

  (** [lower env declarations] Generates relation signatures and rules for all
      non-paramteterised nonterminals and generates rules for nonterminals that
      do not depend on parameterised nonterminal. *)
  let lower env declarations =
    (* Register signatures for all non-parameterised nonterminals
       before generating their rules, allowing mutual recursion. *)
    let env =
      List.fold_left
        (fun env -> function
          | Nonterminal { loc; name; result_type; param_opt = None } ->
              register_signature env loc name result_type
          | Token _ | Nonterminal { param_opt = Some _ } -> env)
        env declarations
    in
    (* Generate rules for nonterminals that do not depend
       on parameterised nonterminals. *)
    List.fold_left
      (fun env -> function
        | Nonterminal { name; productions; param_opt = None } ->
            generate_and_update_rule env name productions
        | Token _ | Nonterminal { param_opt = Some _ } -> env)
      env declarations
end

let lower ast =
  let declarations = declarations_of ast in
  (* Check declarations, symbol references, bindings and case names before
     lowering. [ParseTrees.lower] then registers type references and generates
     parse-tree types. [Build.lower] registers all builder signatures before
     generating rules, allowing forward references and mutual recursion. *)
  let () = Check.check declarations in
  let ordinary = ASTUtils.ordinary_elements ast in
  let empty_env =
    {
      symbol_to_type_reference = StringMap.empty;
      symbol_to_parse_type = StringMap.empty;
      build_relations = StringMap.empty;
      production_cases = StringMap.empty;
    }
  in
  let env = ParseTrees.lower empty_env declarations in
  let env = Build.lower env declarations in
  let generated_types =
    StringMap.bindings env.symbol_to_parse_type
    |> List.map (fun (_, definition) -> Elem_Type definition)
  in
  let generated_builders =
    StringMap.bindings env.build_relations
    |> List.map (fun (_, relation) -> Elem_Relation relation)
  in
  (ordinary @ generated_types @ generated_builders, env.production_cases)

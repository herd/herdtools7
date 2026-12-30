(** Grammar checking and lowering. *)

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

  (** [token_name_opt id] returns the source token name when [id] names a
      generated token type, for example [Some "INT_LIT"] for
      ["Spec_Token_Type_INT_LIT"]. *)
  let token_name_opt id =
    if String.starts_with ~prefix:token_type_prefix id then
      Some (Utils.string_remove_prefix ~prefix:token_type_prefix id)
    else None

  (** [token_type name] returns the generated token type name, for example
      ["Spec_Token_Type_INT_LIT"] for ["INT_LIT"]. *)
  let token_type name = token_type_prefix ^ name

  (** [token_value name] returns the generated token label, for example
      ["Spec_Token_Value_INT_LIT"] for ["INT_LIT"]. *)
  let token_value name = token_value_prefix ^ name

  (** [nonterminal_name id] returns the source nonterminal name, for example
      ["value"] for ["Spec_Nonterminal_value"]. *)
  let nonterminal_name id =
    Utils.string_remove_prefix ~prefix:nonterminal_type_prefix id

  (** [nonterminal_type name] returns the generated parse-tree type name, for
      example ["Spec_Nonterminal_value"] for ["value"]. *)
  let nonterminal_type name = nonterminal_type_prefix ^ name

  (** [production name number] returns the label for production [number] of
      [name], for example ["Spec_Production_value_1"] for ["value"] and [1]. *)
  let production name number =
    Format.sprintf "%s%s_%d" production_prefix name number

  (** [build_relation name] returns the builder name, for example
      ["Spec_Build_value"] for ["value"]. *)
  let build_relation name = build_relation_prefix ^ name

  (** [case_name number] returns a generated case name, for example
      ["Spec_case_1"] for [1]. *)
  let case_name number = case_name_prefix ^ string_of_int number

  (** [child_node binding_name] returns a child parse-node variable name, for
      example ["Spec_node_e"] for binding ["e"]. *)
  let child_node binding_name = child_node_prefix ^ binding_name
end

let nonterminal_name = Names.nonterminal_name
let token_name_opt = Names.token_name_opt

type production_case = { build_relation_name : string; case_name : string }
(** Identifies a production's case in its generated build relation. *)

(** Environment for grammar lowering. *)
module Env : sig
  type t

  val empty : t

  val add_unique_declaration : t -> declaration -> t
  (** [add_unique_declaration env declaration] records the source [declaration]
      in [env], rejecting duplicate grammar-symbol names. *)

  val find_declaration : t -> string -> declaration
  (** [find_declaration env name] returns the source declaration for grammar
      symbol [name]. Raises [Not_found] if [name] has not been added. *)

  val find_declaration_opt : t -> string -> declaration option
  (** [find_declaration_opt env name] returns the source declaration for grammar
      symbol [name], or [None] if [name] has not been added. *)

  val add_type_name : t -> symbol_name:string -> type_name:string -> t
  (** [add_type_name env ~symbol_name ~type_name] records the generated
      [type_name] for grammar symbol [symbol_name] in [env]. *)

  val find_type_name : t -> string -> string
  (** [find_type_name env name] returns the generated type name for grammar
      symbol [name]. Raises [Not_found] if [name] has not been added. *)

  val add_parse_type : t -> string -> Type.t -> t
  (** [add_parse_type env name definition] records the generated parse-tree
      [definition] for grammar symbol [name] in [env]. *)

  val parse_types : t -> Type.t list
  (** [parse_types env] returns the generated parse-tree definitions, sorted by
      symbol name. *)

  val add_build_relation : t -> string -> Relation.t -> t
  (** [add_build_relation env name relation] records the build [relation] for
      nonterminal [name] in [env]. *)

  val find_build_relation : t -> string -> Relation.t
  (** [find_build_relation env name] returns the build relation for nonterminal
      [name]. Raises [Not_found] if no relation has been added. *)

  val find_build_relation_opt : t -> string -> Relation.t option
  (** [find_build_relation_opt env name] returns the build relation for
      nonterminal [name], or [None] if no relation has been added. *)

  val build_relations : t -> Relation.t list
  (** [build_relations env] returns the build relations, sorted by nonterminal
      name. *)

  val add_production_case : t -> string -> production_case -> t
  (** [add_production_case env label production_case] records the build-relation
      case for production [label] in [env]. *)

  val production_cases : t -> production_case StringMap.t
  (** [production_cases env] returns the map from generated production labels to
      build-relation cases. *)
end = struct
  type t = {
    symbol_to_declaration : declaration StringMap.t;
        (** Names to declarations: ["INT_LIT"] maps to its [Token] node, and
            ["value"] to its [Nonterminal] node. *)
    symbol_to_type_name : string StringMap.t;
        (** Generated type names: ["INT_LIT"] maps to
            ["Spec_Token_Type_INT_LIT"], and ["value"] to
            ["Spec_Nonterminal_value"]. *)
    symbol_to_parse_type : Type.t StringMap.t;
        (** Generated type definitions: ["INT_LIT"] maps to the definition named
            [Spec_Token_Type_INT_LIT], and ["value"] to the definition named
            [Spec_Nonterminal_value]. *)
    build_relations : Relation.t StringMap.t;
        (** Build relations: ["value"] maps to the definition named
            [Spec_Build_value]. *)
    production_cases : production_case StringMap.t;
        (** Production labels to case references: ["Spec_Production_value_1"]
            maps to relation [Spec_Build_value] and case [Spec_case_1]. *)
  }

  let empty =
    {
      symbol_to_declaration = StringMap.empty;
      symbol_to_type_name = StringMap.empty;
      symbol_to_parse_type = StringMap.empty;
      build_relations = StringMap.empty;
      production_cases = StringMap.empty;
    }

  let add_unique_declaration env declaration =
    let loc, name =
      match declaration with
      | Token { loc; name } | Nonterminal { loc; name } -> (loc, name)
    in
    if StringMap.mem name env.symbol_to_declaration then
      Error.duplicate_definition loc name;
    {
      env with
      symbol_to_declaration =
        StringMap.add name declaration env.symbol_to_declaration;
    }

  let find_declaration env name = StringMap.find name env.symbol_to_declaration

  let find_declaration_opt env name =
    StringMap.find_opt name env.symbol_to_declaration

  let add_type_name env ~symbol_name ~type_name =
    {
      env with
      symbol_to_type_name =
        StringMap.add symbol_name type_name env.symbol_to_type_name;
    }

  let find_type_name env name = StringMap.find name env.symbol_to_type_name

  let add_parse_type env name definition =
    {
      env with
      symbol_to_parse_type =
        StringMap.add name definition env.symbol_to_parse_type;
    }

  let parse_types env =
    StringMap.bindings env.symbol_to_parse_type |> List.map snd

  let add_build_relation env name relation =
    {
      env with
      build_relations = StringMap.add name relation env.build_relations;
    }

  let find_build_relation env name = StringMap.find name env.build_relations

  let find_build_relation_opt env name =
    StringMap.find_opt name env.build_relations

  let build_relations env =
    StringMap.bindings env.build_relations |> List.map snd

  let add_production_case env label production_case =
    {
      env with
      production_cases =
        StringMap.add label production_case env.production_cases;
    }

  let production_cases env = env.production_cases
end

(** [declarations_of ast] returns declarations from all grammar blocks in [ast],
    in source order. *)
let declarations_of ast =
  List.concat_map
    (function
      | Elem_Grammar { declarations } -> declarations | Elem_Ordinary _ -> [])
    ast

(** [register_declarations declarations] builds an environment containing all
    source declarations, rejecting duplicate grammar-symbol names. *)
let register_declarations declarations =
  List.fold_left Env.add_unique_declaration Env.empty declarations

(** [binding_name_opt production_component] returns its binding name, if any.
    [e=expr] returns [Some "e"], [~=expr] returns [Some "expr"], and an unbound
    symbol returns [None]. *)
let binding_name_opt production_component =
  match production_component.binding with
  | Unbound -> None
  | Named name -> Some name
  | Implicit -> Some production_component.symbol.name

(** Generate parse-tree types from grammar declarations.

    [lower] first records the generated type name for every declared grammar
    symbol, so lowering can look up symbols regardless of declaration order.

    It then generates each type definition: [lower_token] handles tokens, and
    [lower_nonterminal] creates one labelled tuple per production. Within those
    tuples, [lower_symbol_type] replaces grammar-symbol references with their
    parse-tree types. *)
module ParseTrees : sig
  val lower : Env.t -> declaration list -> Env.t
  (** [lower env declarations] generates parse-tree types for [declarations] and
      adds their names and definitions to [env]. *)
end = struct
  (** [register_type_names env declarations] records parse-tree type names in
      [env]. Parameterised nonterminals are registered by name, without their
      arguments. *)
  let register_type_names env declarations =
    List.fold_left
      (fun env declaration ->
        let name, type_name =
          match declaration with
          | Token { name } -> (name, Names.token_type name)
          | Nonterminal { name } -> (name, Names.nonterminal_type name)
        in
        Env.add_type_name env ~symbol_name:name ~type_name)
      env declarations

  (** [lower_token token] generates the parse-tree type for [token]. For
      example, [%token <Z> INT_LIT] becomes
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
  let rec lower_symbol_type env ~param_name_opt (symbol : symbol) =
    let type_name =
      match param_name_opt with
      | Some parameter when String.equal parameter symbol.name ->
          (* [X] in [let clist(X) := ...] keeps its name as a type parameter. *)
          parameter
      | Some _ | None ->
          (* This lookup succeeds: [Check.check_symbol] rejects undeclared
             names, and [register_type_names] records all declared symbols. *)
          Env.find_type_name env symbol.name
    in
    match symbol.argument_opt with
    | None -> Term.make_label symbol.loc type_name
    | Some argument ->
        let argument_term = lower_symbol_type env ~param_name_opt argument in
        Term.make_param_type symbol.loc type_name (None, argument_term)

  (** [lower_production_component env ~param_name_opt component] returns the
      parse-tree type of [component.symbol], with its binding name, if any. An
      implicit binding uses the symbol's name, so [~=expr] binds [expr] and
      [~=clist(expr)] binds [clist]. *)
  let lower_production_component env ~param_name_opt component =
    ( binding_name_opt component,
      lower_symbol_type env ~param_name_opt component.symbol )

  (** [lower_production env ~param_name_opt ~type_kind name number production]
      generates a labelled tuple for [production] of nonterminal [name], using
      its [type_kind]. [number] is the one-based position of [production] within
      the definition of its containing nonterminal [name]. For example,
      production 1 of [value] gets the label [Spec_Production_value_1].
      Component order is preserved. *)
  let lower_production env ~param_name_opt ~type_kind name number production =
    let label = Names.production name number in
    let args =
      List.map
        (lower_production_component env ~param_name_opt)
        production.components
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

  (** [lower_declaration env declaration] generates the parse-tree type for
      [declaration] and records it in [env]. *)
  let lower_declaration env declaration =
    let name, definition =
      match declaration with
      | Token token -> (token.name, lower_token token)
      | Nonterminal { loc; name; param_opt; productions; is_inline; att } ->
          let param_name_opt =
            Option.map (fun parameter -> parameter.symbol_name) param_opt
          in
          let definition =
            lower_nonterminal env ~loc ~name ~param_name_opt ~is_inline
              ~attributes:att productions
          in
          (name, definition)
    in
    Env.add_parse_type env name definition

  let lower env declarations =
    let env = register_type_names env declarations in
    List.fold_left lower_declaration env declarations
end

(** Check grammar declarations and symbol references before lowering. *)
module Check = struct
  (** [is_formal_parameter ~containing_nonterminal name] tests whether [name] is
      [containing_nonterminal]'s formal grammar-symbol parameter. For
      [let list(X : T) : list0(T) := ...], only ["X"] matches. Without a
      parameter, no name matches. *)
  let is_formal_parameter ~containing_nonterminal name =
    match containing_nonterminal.param_opt with
    | None -> false
    | Some parameter -> String.equal parameter.symbol_name name

  (** [check_symbol env ~containing_nonterminal symbol] checks [symbol] in a
      production of [containing_nonterminal]. It checks that [symbol] and its
      arguments are declared in [env] and that required arguments are present.
      For example, in:
      {v
        let pattern : pattern :=
          e1=expr; SLICING; e2=expr; < Pattern_Range >
      v}
      Both [expr] and [SLICING] must be declared in [env]. *)
  let rec check_symbol env ~containing_nonterminal (symbol : symbol) =
    (* In [let clist(X : T) : list0(T) := ...], references to [X] use its
       local parameter declaration. *)
    if is_formal_parameter ~containing_nonterminal symbol.name then (
      if Option.is_some symbol.argument_opt then
        Error.unexpected_grammar_argument symbol.loc symbol.name)
    else
      match Env.find_declaration_opt env symbol.name with
      | None ->
          (* For example, reject [expr] above if it has not been declared. *)
          Error.undefined_reference symbol.loc symbol.name
            containing_nonterminal.name
      | Some (Nonterminal { param_opt = Some _ }) -> (
          (* [clist1(pattern)] supplies an argument; [clist1] alone does not. *)
          match symbol.argument_opt with
          | None -> Error.missing_grammar_argument symbol.loc symbol.name
          | Some argument -> check_symbol env ~containing_nonterminal argument)
      | Some (Token _) | Some (Nonterminal { param_opt = None }) ->
          (* Both [expr] and [SLICING] above reach this branch. *)
          if Option.is_some symbol.argument_opt then
            Error.unexpected_grammar_argument symbol.loc symbol.name

  (** [check_binding env ~containing_nonterminal production_component] checks
      that payload tokens and nonterminals are bound, and payload-free tokens
      are unbound. For example:
      {v
        let pattern : pattern :=
          | e1=expr; SLICING; e2=expr; < Pattern_Range >
          | m=MASK_LIT; < Pattern_Mask >
      v}
      Binding checks for formal parameters are deferred until template
      instantiation replaces them with concrete symbols.

      Precondition:

      1. Checked symbol: [check_symbol] has validated
      [production_component.symbol]. This is established by [check_production].
  *)
  let check_binding env ~containing_nonterminal production_component =
    let { symbol; binding; loc } = production_component in
    (* TODO: Check bindings after template instantiation, when every symbol
       is concrete. Formal parameters should then be unreachable here. *)
    if not (is_formal_parameter ~containing_nonterminal symbol.name) then
      let requires_binding =
        (* The "Checked symbol" precondition guarantees this lookup succeeds. *)
        match Env.find_declaration env symbol.name with
        | Token { opt_value_term } ->
            (* [MASK_LIT] requires a binding; [SLICING] must be unbound. *)
            Option.is_some opt_value_term
        | Nonterminal _ ->
            (* Both occurrences of [expr] require bindings: [e1] and [e2]. *)
            true
      in
      match binding with
      | Unbound ->
          if requires_binding then Error.missing_grammar_binding loc symbol.name
      | Named _ | Implicit ->
          if not requires_binding then
            Error.unexpected_grammar_binding loc symbol.name

  (** [add_unique_grammar_binding bindings loc name] records [name] in
      [bindings], or reports a duplicate binding at [loc]. *)
  let add_unique_grammar_binding bindings loc name =
    if StringSet.mem name bindings then Error.duplicate_grammar_binding loc name;
    StringSet.add name bindings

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

  (** [check_production env ~containing_nonterminal production] checks symbol
      references, required bindings, and unique binding names in [production].
      For example, [~=value; value=expr] binds [value] twice. The action must
      not contain case blocks. *)
  let check_production env ~containing_nonterminal production =
    let _bindings =
      List.fold_left
        (fun bindings component ->
          check_symbol env ~containing_nonterminal component.symbol;
          check_binding env ~containing_nonterminal component;
          match binding_name_opt component with
          | None -> bindings
          | Some name -> add_unique_grammar_binding bindings component.loc name)
        StringSet.empty production.components
    in
    check_no_case_blocks production.loc production.action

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

  (** [check env declarations] checks symbol references, arguments, bindings and
      case names in [declarations], using the declarations registered in [env].
  *)
  let check env declarations =
    (* Check all symbol references inside productions, including arguments of
       parameterised nonterminals, using the complete declaration map. *)
    List.iter
      (function
        | Nonterminal containing_nonterminal ->
            check_case_names containing_nonterminal.name
              containing_nonterminal.productions;
            List.iter
              (check_production env ~containing_nonterminal)
              containing_nonterminal.productions
        | Token _ -> ())
      declarations
end

(** Generate ordinary build relations for unparameterised grammars.

    It first creates all build-relation signatures, allowing forward references
    and mutual recursion, then generates their rules.

    For each production component, [lower_production_component] calls
    [lower_token_component] or [lower_nonterminal_component] to produce the node
    pattern, optional child-building premise, and value used by the action.
    [lower_production] combines these pieces with the authored action to form
    one rule case. *)
module Build : sig
  val lower : Env.t -> declaration list -> Env.t
  (** [lower env declarations] adds build-relation signatures and supported
      rules to [env]. *)
end = struct
  exception Unsupported_nonterminal
  (** Raised when a builder needs a parameterised nonterminal. *)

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
        (* Rules are added in [Build.lower]'s second pass, after all signatures
           have been registered. *)
        None
    in
    Env.add_build_relation env nonterminal_name relation

  (** [lower_token_component component] returns the token pattern and optional
      payload value for [component]. For [i=INT_LIT], [i] names the token's
      payload; a payload-free token such as [LPAR] has no binding.

      Precondition: [Check.check] has ensured that a binding exists exactly when
      the token carries a payload. *)
  let lower_token_component ({ loc; symbol } as component) =
    let bound_var_opt =
      Option.map (Expr.make_var loc) (binding_name_opt component)
    in
    let token_label = Names.token_value symbol.name in
    (* [LPAR] matches [Spec_Token_Value_LPAR]. A payload token such as
       [i=INT_LIT] matches [Spec_Token_Value_INT_LIT(i)] and binds [i]. *)
    let node_pattern =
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

  (** [lower_nonterminal_component relation component] returns the child-node
      pattern, build premise and built value for [component]. For [e=expr],
      [relation] is [Spec_Build_expr], [Spec_node_e] names the child parse node,
      and [e] names its built value. An implicit binding [~=expr] instead uses
      [Spec_node_expr] and [expr].

      Precondition: [Check.check] has ensured bindings are valid and unique
      within the production. *)
  let lower_nonterminal_component relation { loc; binding; symbol } =
    let binding_name =
      match binding with
      | Named name -> name
      | Implicit -> symbol.name
      | Unbound -> Error.missing_grammar_binding loc symbol.name
    in
    (* Use [Spec_node_e] for this child. The checked bindings ensure child
       names are distinct. *)
    let child_node = Expr.make_var loc (Names.child_node binding_name) in
    (* Construct the call [Spec_Build_expr(Spec_node_e)]. *)
    let lhs =
      Expr.make_application loc
        (Expr.make_var loc relation.Relation.name)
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

  (** [lower_production_component env component] returns the parse-tree pattern,
      child-building premise and built value for [component]. For the production
      [LPAR; e=expr; RPAR; { e }], [LPAR] and [RPAR] contribute only token
      patterns [Spec_Token_Value_LPAR] and [Spec_Token_Value_RPAR]. The
      component [e=expr] contributes the pattern [Spec_node_e], the premise
      [Spec_Build_expr(Spec_node_e) -> e], and the built value [e].

      An implicit binding [~=expr] instead uses [Spec_node_expr] and [expr].
      Parameterised symbols raise [Unsupported_nonterminal].

      Preconditions:

      1. Checked bindings: [Check.check] has validated symbol references and
      ensured bindings are valid and unique within the production.

      2. Registered builders: the signature pass of [Build.lower] is complete.
  *)
  let lower_production_component env component =
    let () =
      match component.symbol.argument_opt with
      | Some _ -> raise Unsupported_nonterminal
      | None -> ()
    in
    match Env.find_build_relation_opt env component.symbol.name with
    | None ->
        (* With symbols checked and signatures registered, only tokens lack a
           build relation. *)
        lower_token_component component
    | Some relation -> lower_nonterminal_component relation component

  (** [lower_action loc components action] expands action shorthands into an
      ordinary rule body, using built values from [components] for [< Label >]
      actions. *)
  let lower_action loc components = function
    | ActionRule rule -> rule
    | ActionExpression expr ->
        [ Rule.Judgment (Rule.make_judgement expr ~is_output:true []) ]
    | ActionTupleLabel label ->
        (* Collect token payloads and built nonterminal values, in source order.
           For [e1=expr; SLICING; e2=expr], this gives [e1; e2]. *)
        let arguments =
          List.filter_map
            (fun { built_value_opt } -> built_value_opt)
            components
        in
        let expr =
          if Utils.list_is_empty arguments then Expr.make_var loc label
          else
            (* [Spec.Check.CheckRules.check_expr_well_formed] checks that
                 [arguments] has the number of components required by [label]. *)
            Expr.make_application loc (Expr.make_var loc label) arguments
        in
        [ Rule.Judgment (Rule.make_judgement expr ~is_output:true []) ]

  (** [make_match_prmise name number components loc] generates the (hidden)
      premise that matches [Spec_parsed] against a production. For
      [name = "pattern"], [number = 2], and components lowered from
      [e1=expr; SLICING; e2=expr], it produces:
      {v
Spec_parsed =: Spec_Production_pattern_2(
  Spec_node_e1, Spec_Token_Value_SLICING, Spec_node_e2);
      v} *)
  let make_match_prmise name number components loc =
    (* Collect [Spec_node_e1; Spec_Token_Value_SLICING; Spec_node_e2]. *)
    let node_patterns =
      List.map (fun { node_pattern; _ } -> node_pattern) components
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
    Rule.Judgment
      (Rule.make_judgement match_expr ~is_output:false
         [ (AttributeKey.Hide, FlagAttribute) ])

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
  let lower_production env name number
      { loc; components = production_components; action } =
    (* Lower [e1=expr], [SLICING] and [e2=expr] separately. *)
    let components =
      List.map (lower_production_component env) production_components
    in
    let match_premise = make_match_prmise name number components loc in
    (* Add the builder calls for each nonterminal symbol, in source order.
       For example [e1] and [e2]. *)
    let child_premises =
      List.filter_map
        (fun { build_premise_opt } -> build_premise_opt)
        components
    in
    (* Handle shorthand rule expressions and turn [< Pattern_Range >]
       into the conclusion [Pattern_Range(e1, e2)]. *)
    let lowered_author_action = lower_action loc components action in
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
            Env.add_production_case env
              (Names.production name number)
              production_case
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
    let relation = Env.find_build_relation env nonterminal_name in
    let env, rule_opt =
      try
        if Utils.list_is_empty productions then (env, None)
        else
          let env, rule = lower_rule env nonterminal_name productions in
          (env, Some rule)
      with Unsupported_nonterminal -> (env, None)
    in
    Env.add_build_relation env nonterminal_name
      { relation with Relation.rule_opt }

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
     lowering. [ParseTrees.lower] then records type names and generates
     parse-tree types. [Build.lower] registers all builder signatures before
     generating rules, allowing forward references and mutual recursion. *)
  let env = register_declarations declarations in
  let () = Check.check env declarations in
  let ordinary = ASTUtils.ordinary_elements ast in
  let env = ParseTrees.lower env declarations in
  let env = Build.lower env declarations in
  let generated_types =
    Env.parse_types env |> List.map (fun definition -> Elem_Type definition)
  in
  let generated_builders =
    Env.build_relations env |> List.map (fun relation -> Elem_Relation relation)
  in
  (ordinary @ generated_types @ generated_builders, Env.production_cases env)

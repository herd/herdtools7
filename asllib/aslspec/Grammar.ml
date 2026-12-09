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

type env = {
  symbol_to_type_reference : Term.t StringMap.t;
      (** Type references: ["INT_LIT"] maps to a [Term.Label] for
          [Spec_Token_Type_INT_LIT], and ["value"] to one for
          [Spec_Nonterminal_value]. *)
  symbol_to_parse_type : Type.t StringMap.t;
      (** Generated type definitions: ["INT_LIT"] maps to the definition named
          [Spec_Token_Type_INT_LIT], and ["value"] to the definition named
          [Spec_Nonterminal_value]. *)
}
(** Generated definitions and type references. All maps use source grammar names
    as keys. Parameterised definitions use names without arguments, such as
    ["clist"]. *)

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

  (** [check_production symbols ~param_name_opt ~containing_nonterminal
       production] checks symbol references, required bindings, and unique
      binding names in [production]. For example, [~=value; value=expr] binds
      [value] twice. *)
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
    ()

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

let lower ast =
  let declarations = declarations_of ast in
  let () = Check.check declarations in
  let ordinary = ASTUtils.ordinary_elements ast in
  let empty_env =
    {
      symbol_to_type_reference = StringMap.empty;
      symbol_to_parse_type = StringMap.empty;
    }
  in
  let env = ParseTrees.lower empty_env declarations in
  let generated =
    StringMap.bindings env.symbol_to_parse_type
    |> List.map (fun (_, definition) -> Elem_Type definition)
  in
  ordinary @ generated

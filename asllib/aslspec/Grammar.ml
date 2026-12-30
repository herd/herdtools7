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
end

let nonterminal_name = Names.nonterminal_name
let token_name_opt = Names.token_name_opt

(** Environment for grammar lowering. *)
module Env : sig
  type t

  val empty : t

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
end = struct
  type t = {
    symbol_to_type_name : string StringMap.t;
        (** Generated type names: ["INT_LIT"] maps to
            ["Spec_Token_Type_INT_LIT"], and ["value"] to
            ["Spec_Nonterminal_value"]. *)
    symbol_to_parse_type : Type.t StringMap.t;
        (** Generated type definitions: ["INT_LIT"] maps to the definition named
            [Spec_Token_Type_INT_LIT], and ["value"] to the definition named
            [Spec_Nonterminal_value]. *)
  }

  let empty =
    {
      symbol_to_type_name = StringMap.empty;
      symbol_to_parse_type = StringMap.empty;
    }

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
end

(** [declarations_of ast] returns declarations from all grammar blocks in [ast],
    in source order. *)
let declarations_of ast =
  List.concat_map
    (function
      | Elem_Grammar { declarations } -> declarations | Elem_Ordinary _ -> [])
    ast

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
  val lower : declaration list -> Env.t
  (** [lower declarations] generates parse-tree types for [declarations] and
      returns the environment containing their names and definitions. *)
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

  let lower declarations =
    let env = register_type_names Env.empty declarations in
    List.fold_left lower_declaration env declarations
end

(** Check grammar declarations and symbol references before lowering. *)
module Check = struct
  (** Information used to check grammar symbol references. *)
  type symbol_kind =
    | TokenKind of { has_payload : bool }
    | NonterminalKind of { is_parameterised : bool }

  (** [is_formal_parameter ~containing_nonterminal name] tests whether [name] is
      [containing_nonterminal]'s formal grammar-symbol parameter. For
      [let list(X : T) : list0(T) := ...], only ["X"] matches. Without a
      parameter, no name matches. *)
  let is_formal_parameter ~containing_nonterminal name =
    match containing_nonterminal.param_opt with
    | None -> false
    | Some parameter -> String.equal parameter.symbol_name name

  (** [check_symbol symbols ~containing_nonterminal symbol] checks [symbol] in a
      production of [containing_nonterminal]. It checks that [symbol] and its
      arguments are declared in [symbols] and that required arguments are
      present. For example, in:
      {v
        let pattern : pattern :=
          e1=expr; SLICING; e2=expr; < Pattern_Range >
      v}
      Both [expr] and [SLICING] must be declared in [symbols]. *)
  let rec check_symbol symbols ~containing_nonterminal (symbol : symbol) =
    (* In [let clist(X : T) : list0(T) := ...], references to [X] use its
       local parameter declaration. *)
    if is_formal_parameter ~containing_nonterminal symbol.name then (
      if Option.is_some symbol.argument_opt then
        Error.unexpected_grammar_argument symbol.loc symbol.name)
    else
      match StringMap.find_opt symbol.name symbols with
      | None ->
          (* For example, reject [expr] above if it has not been declared. *)
          Error.undefined_reference symbol.loc symbol.name
            containing_nonterminal.name
      | Some (NonterminalKind { is_parameterised = true }) -> (
          (* [clist1(pattern)] supplies an argument; [clist1] alone does not. *)
          match symbol.argument_opt with
          | None -> Error.missing_grammar_argument symbol.loc symbol.name
          | Some argument ->
              check_symbol symbols ~containing_nonterminal argument)
      | Some (TokenKind _) | Some (NonterminalKind { is_parameterised = false })
        ->
          (* Both [expr] and [SLICING] above reach this branch. *)
          if Option.is_some symbol.argument_opt then
            Error.unexpected_grammar_argument symbol.loc symbol.name

  (** [check_binding symbols ~containing_nonterminal production_component]
      checks that payload tokens and nonterminals are bound, and payload-free
      tokens are unbound. For example:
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
  let check_binding symbols ~containing_nonterminal production_component =
    let { symbol; binding; loc } = production_component in
    (* TODO: Check bindings after template instantiation, when every symbol
       is concrete. Formal parameters should then be unreachable here. *)
    if not (is_formal_parameter ~containing_nonterminal symbol.name) then
      let requires_binding =
        (* The "Checked symbol" precondition guarantees this lookup succeeds. *)
        match StringMap.find symbol.name symbols with
        | TokenKind { has_payload } ->
            (* [MASK_LIT] requires a binding; [SLICING] must be unbound. *)
            has_payload
        | NonterminalKind _ ->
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

  (** [check_production symbols ~containing_nonterminal production] checks
      symbol references, required bindings, and unique binding names in
      [production]. For example, [~=value; value=expr] binds [value] twice. *)
  let check_production symbols ~containing_nonterminal production =
    let _bindings =
      List.fold_left
        (fun bindings component ->
          check_symbol symbols ~containing_nonterminal component.symbol;
          check_binding symbols ~containing_nonterminal component;
          match binding_name_opt component with
          | None -> bindings
          | Some name -> add_unique_grammar_binding bindings component.loc name)
        StringSet.empty production.components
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
        | Nonterminal containing_nonterminal ->
            List.iter
              (check_production symbols ~containing_nonterminal)
              containing_nonterminal.productions
        | Token _ -> ())
      declarations
end

let lower ast =
  let declarations = declarations_of ast in
  let () = Check.check declarations in
  let ordinary = ASTUtils.ordinary_elements ast in
  let env = ParseTrees.lower declarations in
  let generated =
    Env.parse_types env |> List.map (fun definition -> Elem_Type definition)
  in
  ordinary @ generated

(** A module for rendering an ASL semantics-specification for inclusion in a
    LaTeX document. *)

open AST
open ASTUtils
open Format
open Latex
open LayoutUtils
open Macros
open Spec

(** * A signature for modules that provide a specification to the Make functor.
*)
module type SPEC_VALUE = sig
  val spec : Spec.t
end

(** A functor module for rendering an ASL semantics-specification for a given
    specification. *)
module Make (S : SPEC_VALUE) = struct
  (** Choose how symbols appear in LaTeX, and generate their macro definitions,
      references, and hyperlink targets. *)
  module SymbolMacros : sig
    val latex_command : string -> string
    (** [latex_command id] returns the LaTeX command [\SpecSymbol{id}], for
        example [\SpecSymbol{E_Literal}]. *)

    val pp_latex_command : formatter -> string -> unit
    (** [pp_latex_command fmt id] writes [latex_command id] to [fmt]. *)

    val pp_latex_command_opt : formatter -> string option -> unit
    (** [pp_latex_command_opt fmt id_opt] calls [pp_latex_command fmt id] for
        [Some id] and prints nothing for [None]. *)

    val short_circuit_macro : string -> string option
    (** [short_circuit_macro id] returns the type's short-circuit macro if [id]
        names a type with one, or [None] otherwise. *)

    val hypertarget : string -> string
    (** [hypertarget id] returns the hyperlink target for [id], for example
        [ast-E_Literal] for [E_Literal]. *)

    val pp_definitions : formatter -> unit
    (** [pp_definitions fmt] writes each symbol's macro definitions to [fmt],
        including the entry used by [\SpecSymbol]. *)
  end = struct
    (** [pp_define_spec_symbol fmt id nargs macro_body] writes the
        [\DefineSpecSymbol[nargs]{id}{macro_body}] command followed by a comment
        naming [id]. *)
    let pp_define_spec_symbol fmt id nargs macro_body =
      fprintf fmt {|\%s[%d]{%s}{%s} %% Generated from %s|}
        define_spec_symbol_macro_name nargs id macro_body id

    (** [compatibility_command node id] returns a command for existing LaTeX
        documents, if [id] only contains letters and underscores. Otherwise, it
        returns [None].

        For example, [E_Literal] gets [\ELiteral], forwarding to
        [\SpecSymbol{E_Literal}]. For [expr_1], it returns [None] because
        [expr1] contains a digit; [\SpecSymbol{expr_1}] still renders the
        symbol. *)
    let compatibility_command node id =
      (* Keep the FIELD prefix for existing LaTeX documents. Once all field
         commands such as [\FIELDname] are replaced by [\SpecSymbol{name}],
         this special case can go. *)
      let prefix = match node with Node_RecordField _ -> "FIELD" | _ -> "" in
      let name = StringOps.remove_underscores (prefix ^ id) in
      if Str.string_match regexp_only_letters name 0 then Some ("\\" ^ name)
      else None

    let latex_command id = sprintf {|\%s{%s}|} spec_symbol_macro_name id

    let short_circuit_macro id =
      assert (not (String.equal id ""));
      let node = Spec.defining_node_for_id S.spec id in
      match node with
      | Node_Type def -> Type.short_circuit_macro def
      | _ -> None

    let pp_latex_command fmt id = pp_print_string fmt (latex_command id)

    let pp_latex_command_opt fmt id_opt =
      match id_opt with
      | Some id -> pp_print_string fmt (latex_command id)
      | None -> ()

    let hypertarget id =
      let open Spec in
      let category =
        match defining_node_for_id S.spec id with
        | Node_Relation _ -> "relation"
        | Node_Type { Type.type_kind } -> (
            match type_kind with
            | TypeKind_Generic | TypeKind_Grammar _ -> "type"
            | TypeKind_AST -> "ast")
        | Node_TypeVariant { TypeVariant.type_kind } -> (
            match type_kind with
            | TypeKind_Generic | TypeKind_Grammar _ -> "type"
            | TypeKind_AST -> "ast")
        | Node_Constant _ -> "constant"
        | Node_RecordField _ -> "recordfield"
      in
      sprintf "%s-%s" category id

    (** [default_notation node id] returns the display name and font for [id]
        defined by [node]. For example, [Spec_Nonterminal_expr] uses ["expr"]
        and [TextTT], while [Spec_Token_Type_INT_LIT] uses ["INT_LIT"] and
        [TextBF]. *)
    let default_notation node id =
      let open Term in
      match node with
      | Node_Type { Type.type_kind = TypeKind_Grammar _ } ->
          (Grammar.nonterminal_name id, Latex.TextTT)
      | Node_Type { Type.type_kind = TypeKind_Generic | TypeKind_AST } -> (
          match Grammar.token_name_opt id with
          | Some name -> (name, Latex.TextBF)
          | None -> (id, Latex.TextSF))
      | Node_TypeVariant { TypeVariant.type_kind = TypeKind_AST } ->
          (id, Latex.TextSC)
      | Node_TypeVariant
          { TypeVariant.type_kind = TypeKind_Generic | TypeKind_Grammar _ }
      | Node_Constant _ | Node_RecordField _ ->
          (id, Latex.TextSF)
      | Node_Relation _ -> (id, Latex.TextIT)

    (** [pp_generated_macro fmt id node] writes the [\DefineSpecSymbol]
        definition for [id], using [node] to choose its default notation. *)
    let pp_generated_macro fmt id node =
      let display_name, font_type = default_notation node id in
      let typeset_macro = Latex.spec_var_to_latex_var ~font_type display_name in
      let symbol_with_optional_link =
        match Grammar.token_name_opt id with
        | Some _ ->
            (* Tokens have no separate rendered definitions to link to. *)
            typeset_macro
        | None -> sprintf {|\hyperlink{%s}{%s}|} (hypertarget id) typeset_macro
      in
      let macro_body, nargs =
        match Spec.type_parameter_name_opt S.spec id with
        | None ->
            (* Without a type parameter, the macro takes no arguments.
               For example, [Colour] uses [\SpecSymbol{Colour}]. *)
            let macro_body = asprintf {| %s |} symbol_with_optional_link in
            (macro_body, 0)
        | Some _ ->
            (* A parameterised type needs one macro argument. For example,
               [Tree] with parameter [T] uses [\SpecSymbol{Tree}{\Z}] when
               applied to [Z]. *)
            let macro_body = asprintf {| %s(#1) |} symbol_with_optional_link in
            (macro_body, 1)
      in
      pp_define_spec_symbol fmt id nargs macro_body

    (** [pp_definition fmt id] defines [\SpecSymbol{id}], using the
        [@math_macro] command if supplied or generating the notation otherwise.
        Generated notation also gets a compatibility command when possible, such
        as [\Colour] forwarding to [\SpecSymbol{Colour}]. *)
    let pp_definition fmt id =
      let node = Spec.defining_node_for_id S.spec id in
      match math_macro_opt_for_node node with
      | Some command ->
          (* For [Colour @math_macro \MyColour], emit
             [\DefineSpecSymbol[0]{Colour}{\MyColour}].
             This lets [\SpecSymbol{Colour}] call the existing [\MyColour]
             command; it does not define or redefine [\MyColour]. *)
          pp_define_spec_symbol fmt id 0 command
      | None -> (
          (* Define the [\SpecSymbol] for [id]. *)
          pp_generated_macro fmt id node;
          (* If [id] is used in handwritten LaTeX files, we need to keep the
             old names. *)
          match compatibility_command node id with
          | Some command ->
              fprintf fmt
                {|@.\newcommand%s{%s} %% Keeping compatibility command from %s|}
                command (latex_command id) id
          | None -> ())

    let pp_definitions fmt =
      pp_print_list
        ~pp_sep:(fun fmt () -> fprintf fmt "@.")
        pp_definition fmt (Spec.defined_ids S.spec)
  end

  (** Renders the application of the type operator [op] to [arg] with [fmt].
      [arg] is rendered by [pp_arg fmt arg]. *)
  let pp_type_operator fmt op pp_arg arg =
    let open Term in
    let operator_to_macro_name = function
      | Powerset -> pow_macro_name
      | Powerset_Finite -> powfin_macro_name
      | List0 -> kleene_star_macro_name
      | List1 -> kleene_plus_macro_name
      | Option -> option_macro_name
    in
    pp_one_arg_macro (operator_to_macro_name op) pp_arg fmt arg

  (** [pp_parameterized_type fmt typename pp_arg arg] renders the application of
      the parameterized type [typename] to [arg] with [fmt]. *)
  let pp_parameterized_type fmt typename pp_arg arg =
    let type_name_macro = SymbolMacros.latex_command typename in
    fprintf fmt "%s{%a}" type_name_macro pp_arg arg

  let pp_field_name fmt field_name =
    SymbolMacros.pp_latex_command fmt field_name

  (** [pp_type_term fmt (type_term, layout)] renders [type_term] with [fmt],
      laid out according to [layout]. *)
  let rec pp_type_term fmt (type_term, layout) =
    let open Term in
    match type_term with
    | Label { label } -> (
        match SymbolMacros.short_circuit_macro label with
        | Some short_circuit_macro ->
            (* We like to render short-circuit expressions above type names that define them. *)
            pp_overtext fmt SymbolMacros.pp_latex_command label pp_print_string
              short_circuit_macro
        | None -> SymbolMacros.pp_latex_command fmt label)
    | Parameter { name } -> pp_var fmt name
    | TypeOperator { op; term = sub_term } ->
        pp_type_operator fmt op pp_opt_named_type_term (sub_term, layout)
    | ParamType { typename; term } ->
        pp_parameterized_type fmt typename pp_opt_named_type_term (term, layout)
    | Tuple { label_opt = None; args = [ type_term ] } ->
        (* Singleton unlabelled tuples are a special case -
           they are used to reference type terms, rather than defining them. *)
        pp_opt_named_type_term fmt (type_term, layout)
    | Tuple { label_opt; args } ->
        fprintf fmt "%a%a" SymbolMacros.pp_latex_command_opt label_opt
          (pp_parenthesized Parens true pp_opt_named_type_terms)
          (args, layout)
    | Record { label_opt; fields } ->
        let pp_record_fields_as_pairs =
          List.map (fun field -> (field.name, field)) fields
        in
        fprintf fmt "%a%a" SymbolMacros.pp_latex_command_opt label_opt
          (pp_fields pp_field_name pp_record_field_as_pair)
          (pp_record_fields_as_pairs, layout)
    | ConstantsSet { labels } ->
        let layout_contains_vertical = LayoutUtils.contains_vertical layout in
        pp_parenthesized Braces layout_contains_vertical
          (PP.pp_sep_list ~sep:", " SymbolMacros.pp_latex_command)
          fmt labels
    | Function { from_type; to_type; total } ->
        let arrow_macro_name =
          if total then rightarrow_macro_name else partialto_macro_name
        in
        pp_connect_pair ~alignment:"r" fmt pp_opt_named_type_term from_type
          ("\\" ^ arrow_macro_name) pp_opt_named_type_term to_type layout

  (** [pp_opt_named_type_term fmt ((name_opt, term), layout)] formats the type
      term [term] with the optional name [name_opt] above it using [fmt] and
      laid out according to [layout]. *)
  and pp_opt_named_type_term fmt ((name_opt, term), layout) =
    match name_opt with
    | None -> pp_type_term fmt (term, layout)
    | Some name -> pp_overtext fmt pp_type_term (term, layout) pp_var name

  (** [pp_opt_named_type_terms fmt (opt_type_terms, layout)] formats a list of
      optionally-named type terms [opt_type_terms] using [fmt] and laid out
      according to [layout]. *)
  and pp_opt_named_type_terms fmt (opt_type_terms, layout) =
    pp_aligned_elements ~pp_sep:pp_comma ~alignment:"c" pp_opt_named_type_term
      layout fmt opt_type_terms

  and pp_record_field_as_pair fmt ({ term }, layout) =
    pp_type_term fmt (term, layout)

  (** [pp_output_types fmt (terms, layout)] renders the relation output [terms]
      in with the given [layout]. *)
  let pp_output_types fmt (terms, layout) =
    if Utils.is_singleton_list terms then
      pp_type_term fmt (List.hd terms, layout)
    else
      let pp_multiple_terms fmt (terms, layout) =
        pp_aligned_elements_and_operators
          ~pp_sep:(fun fmt () -> pp_macro fmt union_macro_name)
          ~alignment:"c" pp_type_term layout fmt terms
      in
      pp_parenthesized Parens true pp_multiple_terms fmt (terms, layout)

  (** Renders the mathematical formula for the relation signature [def] using
      [layout] and referencing elements in [S.spec]. *)
  let pp_relation_math layout fmt
      { Relation.name; property; input; output; loc } =
    (* Reuse the rendering for type terms. *)
    let input_as_labelled_tuple =
      Term.Tuple { loc; label_opt = Some name; args = input }
    in
    let property_macro_name =
      match property with
      | RelationProperty_Relation -> bigtimes_macro_name
      | RelationProperty_Function -> longrightarrow_macro_name
    in
    pp_connect_pair ~alignment:"c" fmt pp_type_term input_as_labelled_tuple
      ("\\" ^ property_macro_name)
      pp_output_types output layout

  let pp_relation_definition fmt
      ({ Relation.name; property; input; output } as def) =
    let input_vars = vars_of_opt_named_type_terms input in
    let output_vars = List.concat_map vars_of_type_term output in
    let vars = input_vars @ output_vars in
    let instantiated_prose_description =
      substitute_spec_vars_by_latex_vars ~math_mode:true
        (Relation.prose_description def)
        vars
      (* necessary to avoid spurious line breaks. *)
      |> StringOps.shrink_whitespace
    in
    let layout = Layout.math_layout_for_node (Node_Relation def) in
    let hyperlink_target = SymbolMacros.hypertarget name in
    let relation_property_description =
      match property with
      | RelationProperty_Relation -> "relation"
      | RelationProperty_Function -> "function"
    in
    fprintf fmt {|The %s
\[@.%a%a@.\]
%a|} relation_property_description
      pp_mathhypertarget hyperlink_target (pp_relation_math layout) def
      pp_print_text instantiated_prose_description

  let pp_relation_definition_macro fmt def =
    fprintf fmt {|\%s{%s}{@.%a} %% End%s|} define_relation_macro_name
      def.Relation.name pp_relation_definition def define_relation_macro_name

  (** [pp_production ~bindings fmt (term, layout)] renders a grammar production
      without its generated label. If [bindings] is true, the render includes
      token payload and child result bindings.

      For example, the tuple generated for [e1=expr; SLICING; e2=expr],
      {v
        Spec_Production_pattern_2(
          Spec_Nonterminal_expr,
          Spec_Token_Type_SLICING,
          Spec_Nonterminal_expr)
      v}
      renders as [expr .. expr] when [bindings] is false. *)
  let pp_production ~bindings fmt (term, layout) =
    let open Term in
    match term with
    | Tuple { label_opt = _; args } -> (
        match args with
        | [] -> pp_macro fmt empty_sentence_macro_name
        | _ :: _ ->
            (* Ignore the tuple's label and print the symbols separated by spaces. *)
            let pp_component fmt (((_name, term), layout) as component) =
              if bindings then pp_opt_named_type_term fmt component
              else pp_type_term fmt (term, layout)
            in
            pp_aligned_elements
              ~pp_sep:(fun fmt () ->
                fprintf fmt " %a " pp_macro parse_separator_macro_name)
              ~alignment:"c" pp_component layout fmt args)
    | Label _ | Parameter _ | TypeOperator _ | ParamType _ | Record _
    | ConstantsSet _ | Function _ ->
        pp_type_term fmt (term, layout)

  (** [pp_variant ~bindings fmt variant] renders [variant], showing only the
      components of grammar productions. [bindings] includes their bindings. *)
  let pp_variant ~bindings fmt ({ TypeVariant.term; type_kind } as variant) =
    let layout =
      match TypeVariant.math_layout variant with
      | Some layout -> layout
      | None -> Layout.for_type_term term
    in
    match type_kind with
    | TypeKind_Generic | TypeKind_AST -> pp_type_term fmt (term, layout)
    | TypeKind_Grammar _ -> pp_production ~bindings fmt (term, layout)

  (** [pp_type fmt type_name] renders the type name [type_name] in the context
      of rendering a type definition, with special handling for types with
      parameters, using the formatter [fmt]. *)
  let pp_type fmt type_name =
    match Spec.type_parameter_name_opt S.spec type_name with
    | Some param ->
        (* Special handling for types with parameters. *)
        pp_parameterized_type fmt type_name pp_var param
    | None -> SymbolMacros.pp_latex_command fmt type_name

  (** [pp_typename_with_hypertarget fmt type_name] renders the type name
      [type_name] along with its hypertarget. *)
  let pp_typename_with_hypertarget fmt type_name =
    let hyperlink_target = SymbolMacros.hypertarget type_name in
    (* The hypertarget macro must come after the type name macro.
       Otherwise LaTeX compilation fails. *)
    fprintf fmt "%a%a" pp_type type_name pp_mathhypertarget hyperlink_target

  (** [pp_variant_with_hypertarget ~bindings fmt variant] renders [variant] and
      its hypertarget. [bindings] includes token payload and child result
      bindings. *)
  let pp_variant_with_hypertarget ~bindings fmt
      ({ TypeVariant.term } as variant) =
    let pp_variant_with_bindings = pp_variant ~bindings in
    let variant_name_opt = variant_to_label_opt variant in
    let hyperlink_target_opt =
      Option.map SymbolMacros.hypertarget variant_name_opt
    in
    match term with
    | Record { fields } ->
        (* Records are a special case, since each field has its own hypertarget. *)
        let field_hyperlink_targets =
          List.map (fun { Term.name } -> SymbolMacros.hypertarget name) fields
        in
        fprintf fmt "%a%a%a"
          (pp_print_option pp_mathhypertarget)
          hyperlink_target_opt
          (PP.pp_sep_list ~sep:"" pp_mathhypertarget)
          field_hyperlink_targets pp_variant_with_bindings variant
    | _ ->
        fprintf fmt "%a%a" pp_variant_with_bindings variant
          (pp_print_option pp_mathhypertarget)
          hyperlink_target_opt

  (** [pp_type_and_variants ?pp_action ~is_first ~is_last fmt (type_def,
       variants)] renders the type definition [type_def] along with its list of
      variants [variants] using the formatter [fmt]. The boolean flags
      [is_first] and [is_last] indicate whether this is the first or last type
      in a list of types being rendered. If supplied, [pp_action] adds bindings
      and renders the action below each grammar production. *)
  let pp_type_and_variants ?pp_action ?(lhs_hypertargets = true)
      ?(is_first = true) ?(is_last = true) fmt
      ({ Type.type_kind; Type.name }, variants) =
    let pp_variant_with_action fmt variant =
      pp_variant_with_hypertarget ~bindings:(Option.is_some pp_action) fmt
        variant;
      (* If an action printer is supplied, the action is rendered in the right column,
         under the variant itself. *)
      Option.iter
        (fun render_action -> fprintf fmt {|\\@.\ & %a|} render_action variant)
        pp_action
    in
    let equality_symbol, join_symbol =
      match type_kind with
      | TypeKind_Grammar { is_inline } ->
          let arrow =
            if is_inline then inline_derivation_macro_name
            else derivation_macro_name
          in
          (arrow, pipe_macro_name)
      | TypeKind_AST -> (derivation_macro_name, pipe_macro_name)
      | TypeKind_Generic -> (triangleq_macro_name, union_macro_name)
    in
    let first_variant, variants_tail =
      match variants with
      | [] -> (* Expected to be called with non-empty list *) assert false
      | first_variant :: variants_tail -> (first_variant, variants_tail)
    in
    let _render_begin_flalign =
      if is_first then fprintf fmt {|@.\begin{flalign*}|} else ()
    in
    let _render_newline = if not is_first then fprintf fmt {|\\|} else () in
    let pp_typename =
      if lhs_hypertargets then pp_typename_with_hypertarget
      else SymbolMacros.pp_latex_command
    in
    let _first_line =
      fprintf fmt {|@.%a %a\ & %a|} pp_typename name pp_macro equality_symbol
        pp_variant_with_action first_variant
    in
    let _add_latex_line_break_only_if_more_variants =
      if List.length variants > 1 then fprintf fmt {|\\@.|}
      else fprintf fmt "@."
    in
    let num_variants_tail = List.length variants_tail in
    let _render_variants_tail =
      List.iteri
        (fun counter variant ->
          let () =
            fprintf fmt {|@[<h>%a\ & %a@]|} pp_macro join_symbol
              pp_variant_with_action variant
          in
          let _add_latex_line_break_except_on_last_line =
            if counter < num_variants_tail - 1 then fprintf fmt {|\\@.|}
          in
          ())
        variants_tail
    in
    let _end_flalign = if is_last then fprintf fmt {|\end{flalign*}|} else () in
    ()

  (** [pp_basic_type fmt basic_type] renders the basic type (a type with no
      variants) [basic_type] with the formatter [fmt]. *)
  let pp_basic_type fmt { Type.name } =
    let hyperlink_target = SymbolMacros.hypertarget name in
    fprintf fmt "%a$%a$" pp_texthypertarget hyperlink_target pp_type name

  (** [pp_type_definition ?pp_action fmt def] renders the type definition [def]
      with the formatter [fmt]. For grammar types, [pp_action] adds bindings and
      the action for each production. *)
  let pp_type_definition ?pp_action fmt ({ Type.variants } as def) =
    match variants with
    | [] ->
        (* A basic type like `typedef A` *)
        pp_basic_type fmt def
    | _ :: _ ->
        (* A complex type like `typedef A = V1 | ... | Vk` *)
        pp_type_and_variants ?pp_action fmt (def, variants)

  (** [pp_type_definition_macro fmt def] renders [def] using [\DefineType]. *)
  let pp_type_definition_macro fmt def =
    fprintf fmt {|\%s{%s}{%a} %% End%s|} define_type_macro_name def.Type.name
      (pp_type_definition ?pp_action:None)
      def define_type_macro_name

  (** A module for rendering subsets of type definitions. *)
  module RenderTypeSubsets : sig
    val pp_render_types : formatter -> TypesRender.t -> unit
    (** [pp_render_types fmt render_types] renders the named list of subsets of
        type definitions [render_types] with the formatter [fmt]. *)

    val pp_render_types_macro : formatter -> TypesRender.t -> unit
    (** [pp_render_types_macro fmt def] renders the LaTeX wrapper macro
        [\DefineRenderTypes{name}{...}] around the rendering of a list of
        subsets of type definitions [def] with the formatter [fmt]. *)
  end = struct
    (** [pp_pointer ~is_first ~is_last fmt pointer] renders a subset of type
        definitions [pointer] with the formatter [fmt]. The boolean flags
        [is_first] and [is_last] indicate whether this is the first or last
        pointer in a list of pointers being rendered. *)
    let pp_pointer ~lhs_hypertargets ~is_first ~is_last fmt
        ({ TypesRender.type_name; variant_names } as pointer) =
      let ({ Type.variants } as def) =
        match Spec.defining_node_for_id S.spec type_name with
        | Node_Type def -> def
        | _ -> assert false
      in
      let selected_variants =
        (* If [variant_names] is empty, we use all the variants from the defining type.
       Otherwise, list the labelled tuples and records whose labels are in [variant_names].
    *)
        if Utils.list_is_empty variant_names then variants
        else
          List.map
            (fun variant_name ->
              match Spec.defining_node_for_id S.spec variant_name with
              | Node_TypeVariant def -> def
              | _ ->
                  Format.kasprintf failwith "Can't find variant %s in %a"
                    variant_name PP.pp_type_subset_pointer pointer)
            variant_names
      in
      pp_type_and_variants ~lhs_hypertargets ~is_first ~is_last fmt
        (def, selected_variants)

    (** [pp_pointers fmt pointers] renders [pointers] - a list of subsets of
        type definitions - with the formatter [fmt]. *)
    let pp_pointers ~lhs_hypertargets fmt pointers =
      let num_pointers = List.length pointers in
      List.iteri
        (fun i pointer ->
          pp_pointer ~lhs_hypertargets ~is_first:(i = 0)
            ~is_last:(i = num_pointers - 1)
            fmt pointer)
        pointers

    let pp_render_types fmt ({ TypesRender.pointers } as def) =
      let lhs_hypertargets = TypesRender.lhs_hypertargets def in
      pp_pointers ~lhs_hypertargets fmt pointers

    let pp_render_types_macro fmt def =
      fprintf fmt {|\%s{%s}{%a} %% End%s|} define_render_types_macro_name
        def.TypesRender.name pp_render_types def define_render_types_macro_name
  end

  (** A module for rendering rules that comprise relation definitions.*)
  module RenderRule = struct
    open Rule

    (** Returns the macro for a given relation category and a default long right
        arrow for [None]. *)
    let arrow_macro_name_for_category_opt =
      let open Relation in
      function
      | Some RelationCategory_Typing -> typearrow_macro_name
      | Some RelationCategory_Semantics -> evalarrow_macro_name
      | None -> longrightarrow_macro_name

    (** [short_circuit_macros_for_type_term type_term] returns the list of
        short-circuit macros for the given [type_term]. Currently only called
        for type terms that are either type names or sets of constants. *)
    let short_circuit_macros_for_type_term type_term =
      let open Term in
      match type_term with
      | Label { label } -> (
          match Spec.defining_node_for_id S.spec label with
          | Node_Type typedef ->
              [
                Type.short_circuit_macro typedef |> Option.get
                (* get is ensured to succeed by [Spec.check_relations_outputs] *);
              ]
          | Node_TypeVariant { term = Label { label } } ->
              [ SymbolMacros.latex_command label ]
          | _ -> assert false)
      | ConstantsSet { labels } -> List.map SymbolMacros.latex_command labels
      | _ -> assert false (* Checked in spec.ml *)

    (** [pp_expr fmt (expr, layout)] renders the expression [expr] with the
        formatter [fmt] and laid out according to [layout]. *)
    let rec pp_expr fmt (expr, layout) =
      let open Expr in
      match expr with
      | NamedExpr { expr = sub_expr; name; same_name } ->
          if same_name then pp_expr fmt (sub_expr, layout)
          else pp_overtext fmt pp_expr (sub_expr, layout) pp_var name
      | Var { id } -> (
          (* Constants/labels should render via their macros.
          Plain variables should be rendered as text. *)
          match Spec.defining_node_opt_for_id S.spec id with
          | Some (Node_Constant _) | Some (Node_TypeVariant { term = Label _ })
            ->
              SymbolMacros.pp_latex_command fmt id
          | Some (Node_Type _)
          (* type names cannot be used as expressions so this case
             corresponds to a variable that happens to share a name with a type. *)
          | _ ->
              pp_var fmt id)
      | Relation { name; is_operator; args } when is_operator ->
          (* operators often use custom macros, which might not mix well with arrays,
             so it's better to put them inside braces. *)
          fprintf fmt "{ %a }" (pp_operator name layout) args
      | Relation { args } | Tuple { args } | Map { args } ->
          let pp_lhs fmt lhs =
            match lhs with
            | Relation { name } -> SymbolMacros.pp_latex_command fmt name
            | Tuple { label_opt = None } -> ()
            | Tuple { label_opt = Some label } ->
                SymbolMacros.pp_latex_command fmt label
            | Map { lhs } -> pp_expr fmt (lhs, layout)
            | _ -> assert false
          in
          fprintf fmt "%a%a" pp_lhs expr
            (pp_parenthesized Parens (contains_vertical layout)
               (pp_aligned_elements ~pp_sep:pp_comma ~alignment:"l" pp_expr
                  layout))
            args
      | Record { label_opt; fields } ->
          fprintf fmt "%a%a"
            (pp_print_option SymbolMacros.pp_latex_command)
            label_opt
            (pp_fields pp_field_name pp_expr)
            (fields, layout)
      | RecordUpdate { record_expr; updates } ->
          let layout =
            horizontal_if_unspecified layout [ record_expr; record_expr ]
          in
          let record_layout, updates_layout =
            match layout with
            | Horizontal [ record_layout; updates_layout ]
            | Vertical [ record_layout; updates_layout ] ->
                (record_layout, updates_layout)
            | _ ->
                Format.kasprintf failwith
                  "the layout for record update expression %a has an invalid \
                   layout (%a)"
                  PP.pp_expr expr PP.pp_layout layout
          in
          fprintf fmt "%a%a" pp_expr
            (record_expr, record_layout)
            (pp_fields pp_field_name pp_expr)
            (updates, updates_layout)
      | ListIndex { list_var; index } ->
          fprintf fmt "%a[%a]" pp_var list_var pp_expr (index, layout)
      | FieldAccess { base; field } ->
          fprintf fmt "%a.%a" pp_expr (base, layout) pp_field_name field
      | Indexed { index; list_var; body } ->
          let pp_indexed_lhs fmt ((index, list_var), _layout) =
            fprintf fmt "%a \\in %a(%a)" pp_var index pp_macro
              listrange_macro_name pp_var list_var
          in
          pp_connect_pair ~alignment:"ll" fmt pp_indexed_lhs (index, list_var)
            ("\\" ^ colon_macro_name) pp_expr body layout
      | Transition { lhs = Relation { name } as lhs; rhs; short_circuit } ->
          let { Relation.category } = Spec.relation_for_id S.spec name in
          let arrow_macro_name = arrow_macro_name_for_category_opt category in
          let pp_rhs_with_short_circuit fmt rhs_with_layout =
            fprintf fmt "%a%a" pp_expr rhs_with_layout (pp_short_circuit name)
              short_circuit
          in
          pp_connect_pair ~alignment:"r" fmt pp_expr lhs
            ("\\" ^ arrow_macro_name) pp_rhs_with_short_circuit rhs layout
      | Transition { lhs; rhs } ->
          pp_connect_pair ~alignment:"r" fmt pp_expr lhs
            ("\\" ^ longrightarrow_macro_name)
            pp_expr rhs layout
      | UnresolvedApplication _ -> assert false

    (** [pp_operator op_name layout fmt args] renders an operator named
        [op_name] applied to [args] with [fmt] and laid out according to
        [layout]. *)
    and pp_operator op_name layout fmt args =
      let op_macro = SymbolMacros.latex_command op_name in
      let layout =
        if Spec.is_cond_operator_name S.spec op_name then
          (* Special case for the 'cond' operator, which is always vertical. *)
          vertical_if_unspecified layout args
        else horizontal_if_unspecified layout args
      in
      let operator = Spec.relation_for_id S.spec op_name in
      match operator.Relation.input with
      | [] ->
          (* A nullary operator. *)
          pp_print_string fmt op_macro
      | [ _ ] when Spec.is_variadic_operator S.spec op_name ->
          if Relation.is_associative_operator operator then
            (* A variadic operator rendered by separating its arguments
             with the operator macro. *)
            pp_aligned_elements_and_operators
              ~pp_sep:(fun fmt () -> pp_print_string fmt op_macro)
              ~alignment:"c" pp_expr layout fmt args
          else
            (* A variadic operator rendered by separating its arguments
             with a comma. *)
            fprintf fmt "%s{%a}" op_macro
              (pp_aligned_elements ~pp_sep:pp_comma ~alignment:"l" pp_expr
                 layout)
              args
      | [ _ ] ->
          (* A simple unary operator. *)
          let arg = List.hd args in
          fprintf fmt "%s{%a}" op_macro pp_expr (arg, layout)
      | [ _; _ ] when not (Relation.is_custom_operator operator) ->
          (* A simple binary operator. *)
          let lhs_arg, rhs_arg =
            match args with
            | [ lhs; rhs ] -> (lhs, rhs)
            | _ ->
                Format.kasprintf failwith
                  "Expected exactly two arguments for binary operator %s"
                  op_name
          in
          pp_connect_pair ~alignment:"c" fmt pp_expr lhs_arg op_macro pp_expr
            rhs_arg layout
      | _ ->
          let pp_arg fmt (arg, layout) =
            fprintf fmt "{%a}" pp_expr (arg, layout)
          in
          let layout = horizontal_if_unspecified layout args in
          let args_with_layouts = apply_layout_to_list layout args in
          let vertical = LayoutUtils.contains_vertical layout in
          let layout_arg = if vertical then "V" else "H" in
          fprintf fmt "%s[%s]%a" op_macro layout_arg
            (PP.pp_sep_list ~sep:"" pp_arg)
            args_with_layouts

    (** [pp_short_circuit relation_name fmt short_circuit] renders the optional
        short-circuit override expressions [short_circuit] for the relation
        [relation_name] with the formatter [fmt]. If no short-circuit
        expressions are provided, then they are generated from the definition of
        the relation. *)
    and pp_short_circuit relation_name fmt short_circuit =
      match short_circuit with
      | None -> (
          let { Relation.output } = Spec.relation_for_id S.spec relation_name in
          let alternative_output_types = Utils.list_tail output in
          let alternative_macros =
            List.concat_map short_circuit_macros_for_type_term
              alternative_output_types
          in
          match alternative_macros with
          | [] -> ()
          | _ ->
              fprintf fmt {|\;%a\;%a|} pp_macro terminateas_macro_name
                (PP.pp_sep_list ~sep:", " pp_print_string)
                alternative_macros)
      | Some [] -> ()
      | Some alternatives ->
          let layout =
            Horizontal (List.map (fun _ -> Unspecified) alternatives)
          in
          let terms_with_layouts = apply_layout_to_list layout alternatives in
          fprintf fmt {|\;%a\;%a|} pp_macro terminateas_macro_name
            (PP.pp_sep_list ~sep:", " pp_expr)
            terms_with_layouts

    (** [pp_judgment ~rhs_only fmt judgment] renders [judgment]. [rhs_only]
        shows only the right side of a transition, for action results. *)
    let pp_judgment ?(rhs_only = false) fmt ({ Rule.expr } as judgment) =
      let layout = Rule.judgment_layout judgment in
      (* Handle [rhs_only]. *)
      let expr, layout =
        match expr with
        | Expr.Transition { lhs; rhs } when rhs_only -> (
            match apply_layout_to_list layout [ lhs; rhs ] with
            | [ _; result ] -> result
            | _ -> assert false)
        | expr -> (expr, layout)
      in
      (* The spaces are required to avoid weird LaTeX issues arising
         when several braces are adjacent. *)
      fprintf fmt " { %a } " pp_expr (expr, layout)

    (** [pp_case_name_opt fmt name_opt] renders the optional case name
        [name_opt] with the formatter [fmt]. *)
    let pp_case_name_opt fmt name_opt =
      match name_opt with
      | None -> ()
      | Some name -> fprintf fmt "[%s]" (StringOps.escape_underscores name)

    (** [pp_math_rule_from_judgments ?name ~conclusion_rhs_only fmt judgments]
        renders [judgments] as an inference rule with optional case name [name].
        [conclusion_rhs_only] shows only the right side of the conclusion's
        transition. *)
    let pp_math_rule_from_judgments ?name ~conclusion_rhs_only fmt judgments =
      let remove_hidden_judgments judgments =
        List.filter
          (fun { Rule.att } -> not (Attributes.has_flag AttributeKey.Hide att))
          judgments
      in
      let judgments = remove_hidden_judgments judgments in
      let premises, conclusion = Utils.split_last judgments in
      let pp_premise = pp_judgment ~rhs_only:false in
      let pp_conclusion = pp_judgment ~rhs_only:conclusion_rhs_only in
      fprintf fmt {|\inferrule%a{%a}{@.%a@.}|} pp_case_name_opt name
        (pp_print_list
         (* The quadruple backslash means the next premise definitely starts on a new line. *)
           ~pp_sep:(fun fmt () -> fprintf fmt {|\hva\\@.|})
           pp_premise)
        premises pp_conclusion conclusion

    (** [pp_math_expanded_rule fmt rule] renders the expanded rule [rule]. *)
    let pp_math_expanded_rule fmt { ExpandRules.name_opt; judgments } =
      pp_math_rule_from_judgments ?name:name_opt ~conclusion_rhs_only:false fmt
        judgments

    (** [pp_math_expanded_rules fmt expanded_rules] renders the list of expanded
        rules [expanded_rules] with the formatter [fmt]. *)
    let pp_math_expanded_rules fmt expanded_rules =
      pp_print_list
        ~pp_sep:(fun fmt () -> fprintf fmt "@.@.")
        (pp_mathpar pp_math_expanded_rule)
        fmt expanded_rules

    (** [pp_render_rule fmt rule_render] renders the mathematical inference
        rules referenced by [rule_render] with the formatter [fmt]. *)
    let pp_render_rule fmt { RuleRender.relation_name; path } =
      let { Relation.rule_opt } = Spec.relation_for_id S.spec relation_name in
      let rule = Option.get rule_opt in
      let rule_name_components = ExpandRules.split_absolute_rule_name path in
      let expanded_rules = ExpandRules.expand rule in
      let expanded_subset =
        List.filter
          (fun { ExpandRules.name_opt; _ } ->
            match name_opt with
            | None -> true
            (* This corresponds to relations defined by a single rule, not containing any cases. *)
            | Some expanded_path ->
                let expanded_rule_components =
                  ExpandRules.split_absolute_rule_name expanded_path
                in
                Utils.list_starts_with String.equal ~prefix:rule_name_components
                  expanded_rule_components)
          expanded_rules
      in
      pp_math_expanded_rules fmt expanded_subset

    (** [prose_list parts] renders a list of prose parts [parts] as a single
        string, with proper conjunctions and commas. For example: "the first,
        the second, and the third". *)
    let prose_list parts =
      match parts with
      | [] -> ""
      | [ part ] -> part
      | [ first; second ] -> first ^ " and " ^ second
      | _ ->
          let prefix, last = Utils.split_last parts in
          let prefix_str = String.concat ", " prefix in
          prefix_str ^ ", and " ^ last

    (** [prose_numbered_list parts] renders a list of prose parts [parts] as a
        numbered list, with proper conjunctions and commas. For example: "(1)
        the first, (2) the second, and (3) the third".*)
    let prose_numbered_list parts =
      match parts with
      | [] -> ""
      | [ part ] -> part
      | _ ->
          let num_parts = List.length parts in
          let numbered_parts =
            List.mapi
              (fun i part ->
                let and_str = if i = num_parts - 1 then "and " else "" in
                Format.asprintf "%s (%d) %s" and_str (i + 1) part)
              parts
          in
          String.concat ", " numbered_parts

    (** [prose_or_empty_message ~name prose] returns [prose] if it is not empty,
        and a placeholder message using [name] otherwise, to help the user catch
        missing prose templates. *)
    let prose_or_empty_message ~name prose =
      if Utils.string_is_empty prose then
        Format.asprintf "``empty prose for %s''"
          (Latex.spec_var_to_latex_var ~font_type:TextTT name)
      else prose

    (** [prose_or_math prose expr] returns [prose] if it is not empty, and a
        math rendering of [expr] otherwise. *)
    let prose_or_math prose expr =
      if Utils.string_is_empty prose then
        Format.asprintf "$%a$" pp_expr (expr, Unspecified)
      else prose

    (** [var_to_prose id] converts a variable [id] to its prose representation.
    *)
    let var_to_prose id = spec_var_to_latex_var ~font_type:TextTT id

    (** [strip_names_from_expr expr] removes names from the expression [expr].
    *)
    let rec strip_names_from_expr expr =
      let open Expr in
      match expr with
      | NamedExpr { expr = sub_expr } -> strip_names_from_expr sub_expr
      | Var name -> Var name
      | ListIndex node ->
          ListIndex { node with index = strip_names_from_expr node.index }
      | Tuple node ->
          Tuple { node with args = List.map strip_names_from_expr node.args }
      | Record node ->
          Record
            {
              node with
              fields =
                List.map
                  (fun (field, field_expr) ->
                    (field, strip_names_from_expr field_expr))
                  node.fields;
            }
      | RecordUpdate node ->
          RecordUpdate
            {
              node with
              record_expr = strip_names_from_expr node.record_expr;
              updates =
                List.map
                  (fun (field, update_expr) ->
                    (field, strip_names_from_expr update_expr))
                  node.updates;
            }
      | FieldAccess node ->
          FieldAccess { node with base = strip_names_from_expr node.base }
      | Map node ->
          Map
            {
              node with
              lhs = strip_names_from_expr node.lhs;
              args = List.map strip_names_from_expr node.args;
            }
      | Relation node ->
          Relation { node with args = List.map strip_names_from_expr node.args }
      | Transition node ->
          Transition
            {
              node with
              lhs = strip_names_from_expr node.lhs;
              rhs = strip_names_from_expr node.rhs;
              short_circuit = node.short_circuit;
            }
      | Indexed node ->
          Indexed { node with body = strip_names_from_expr node.body }
      | UnresolvedApplication _ -> assert false

    (** [is_compound_expr expr] returns [true] if [expr] is considered compound
        for the purpose of rendering prose. *)
    let is_compound_expr expr =
      let open Expr in
      match expr with
      | Var _ | NamedExpr _ | ListIndex _ | RecordUpdate _ | FieldAccess _
      | Map _ | Relation _ ->
          false
      | Tuple _ | Record _ -> true
      | Transition _ | Indexed _ | UnresolvedApplication _ -> assert false

    (** [expr_to_prose expr] converts an expression [expr] to its prose
        representation. *)
    let rec expr_to_prose expr =
      let open Expr in
      match expr with
      | NamedExpr { expr = sub_expr; name; same_name } ->
          (* We strip names from the sub-expression to avoid prose like
            "... (for the output variable a) (for the output variable b)". *)
          let stripped_sub_expr = strip_names_from_expr sub_expr in
          let expr_prose = expr_to_prose stripped_sub_expr in
          let pp_output_variable_prose fmt name =
            if same_name then ()
            else fprintf fmt " (for the output variable %s)" (var_to_prose name)
          in
          Format.asprintf "%s%a" expr_prose pp_output_variable_prose name
      | Var { id } when String.equal id Spec.ignore_var ->
          "some arbitrary value"
      | Var { id } -> (
          (* Constants/labels take their prose template from the prose description attribute,
              while plain variables are rendered as text. *)
          match Spec.defining_node_opt_for_id S.spec id with
          | Some (Node_Constant def) ->
              let prose = Constant.prose_description def in
              prose_or_math prose expr
          | Some (Node_TypeVariant def) ->
              let prose = TypeVariant.prose_description def in
              prose_or_math prose expr
          | Some (Node_Type _)
          (* type names cannot be used as an expression so this case
          corresponds to a variable that happens to share a name with a type. *)
          | _ ->
              var_to_prose id)
      | ListIndex { list_var; index = Var _ as index } ->
          (* An optimization of the prose for variable indices. *)
          Format.asprintf "%s[%s]" (var_to_prose list_var) (expr_to_prose index)
      | ListIndex { list_var; index } ->
          Format.asprintf "the element of %s at %s" (var_to_prose list_var)
            (expr_to_prose index)
      | Tuple { label_opt = None; args = [ arg ] } -> expr_to_prose arg
      | Tuple { label_opt = None; args } -> (
          let args_prose = List.map expr_to_prose args in
          match args with
          | [] -> assert false
          | [ _ ] -> assert false
          | [ elem1; elem2 ] ->
              (* The following is a small optimization to compound tuples,
                 aiming to avoid nested "the pair consisting of: ..."
                 as much as possible. *)
              if is_compound_expr elem1 || is_compound_expr elem2 then
                Format.asprintf "the pair consisting of: %s"
                  (prose_numbered_list args_prose)
              else
                Format.asprintf "the pair consisting of %s and %s"
                  (expr_to_prose elem1) (expr_to_prose elem2)
          | _ ->
              Format.asprintf "the tuple consisting of: %s"
                (prose_numbered_list args_prose))
      | Tuple { label_opt = Some name; args } ->
          let variant, formal_args =
            match Spec.defining_node_for_id S.spec name with
            | Node_TypeVariant ({ term = Tuple { args = formal_args } } as def)
              ->
                (def, formal_args)
            | _ -> assert false
          in
          let expr_prose =
            TypeVariant.prose_description variant
            |> prose_or_empty_message ~name
          in
          let args_prose = List.map expr_to_prose args in
          let formal_arg_opts =
            List.map (fun (arg_name_opt, _) -> arg_name_opt) formal_args
          in
          let formal_opt_prose_pairs =
            List.combine formal_arg_opts args_prose
          in
          let formal_prose_pairs =
            List.filter_map
              (fun (opt_name, prose) ->
                match opt_name with
                | None -> None
                | Some name -> Some (name, prose))
              formal_opt_prose_pairs
          in
          substitute expr_prose formal_prose_pairs
      | Record { label_opt; fields } ->
          let variant = Spec.record_variant_for_expr S.spec expr in
          let name =
            match label_opt with
            | Some name -> name
            | None ->
                Format.asprintf "unlabelled record with fields [%a]"
                  (PP.pp_sep_list ~sep:", " pp_print_string)
                  (List.map fst fields)
          in
          let expr_prose =
            TypeVariant.prose_description variant
            |> prose_or_empty_message ~name
          in
          let declared_fields =
            match variant.term with
            | Record { fields } -> fields
            | _ -> assert false
          in
          (* A record expression is allowed to specify only a subset of the declared fields.
             We figure those out, associate them with _, and append them to the explicitly
             specified fields.
          *)
          let unspecified_defaults =
            let declared_field_names =
              List.map (fun field -> field.Term.name) declared_fields
            in
            let unspecified_fields =
              Utils.string_list_difference declared_field_names
                (List.map fst fields)
            in
            List.map
              (fun field ->
                (* Source locations are irrelevant during rendering. *)
                (field, Expr.make_var missing_location Spec.ignore_var))
              unspecified_fields
          in
          let field_to_prose =
            List.map
              (fun (field, field_expr) -> (field, expr_to_prose field_expr))
              (fields @ unspecified_defaults)
          in
          substitute expr_prose field_to_prose
      | RecordUpdate { record_expr; updates } ->
          let record_prose = expr_to_prose record_expr in
          let updates_prose =
            List.map
              (fun (field, update_expr) ->
                let update_prose = expr_to_prose update_expr in
                Format.asprintf "$%a$ updated to %s" pp_field_name field
                  update_prose)
              updates
          in
          Format.asprintf "%s with %s" record_prose (prose_list updates_prose)
      | FieldAccess { base; field } ->
          let base_prose = expr_to_prose base in
          let field_def =
            match Spec.defining_node_opt_for_id S.spec field with
            | Some (Node_RecordField d) -> d
            | _ -> assert false
          in
          let prose_template = Term.record_field_prose_description field_def in
          let field_prose =
            if Utils.string_is_empty prose_template then
              (* Default prose. *)
              Format.asprintf "the field $%a$" pp_field_name field_def.name
            else prose_template
          in
          Format.asprintf "%s of %s" field_prose base_prose
      | Map { lhs; args } ->
          let lhs_prose = expr_to_prose lhs in
          let args_prose = List.map expr_to_prose args in
          Format.asprintf "the application of the function given by %s to %s"
            lhs_prose (prose_list args_prose)
      | Relation { name; args } ->
          let relation = Spec.relation_for_id S.spec name in
          let expr_prose =
            Relation.prose_application relation |> prose_or_empty_message ~name
          in
          relation_expr_to_prose relation args expr_prose
      | Transition { lhs = Relation { name; args }; rhs; short_circuit } ->
          let relation = Spec.relation_for_id S.spec name in
          let transition_prose =
            Relation.prose_transition relation |> prose_or_empty_message ~name
          in
          let lhs_prose =
            relation_expr_to_prose relation args transition_prose
          in
          let rhs_prose = expr_to_prose rhs in
          let short_circuit_prose = short_circuit_to_prose name short_circuit in
          Format.asprintf "%s %s%s" lhs_prose rhs_prose short_circuit_prose
      | Indexed { index; list_var; body } ->
          let body_prose = expr_to_prose body in
          Format.asprintf "for each index %s into %s: %s" (var_to_prose index)
            (var_to_prose list_var) body_prose
      | Transition _ | UnresolvedApplication _ -> assert false

    (** [relation_expr_to_prose relation args expr_prose] returns the prose
        description for a relation expression [R(a1,...,an)]. *)
    and relation_expr_to_prose relation args expr_prose =
      let formal_args = relation.input in
      if is_variadic_operator S.spec relation.name then
        (* A variadic operator has just one formal argument that matches
           the entire list of argument expression. *)
        let args_prose =
          List.map expr_to_prose args
          |>
          (* Compound arguments better be separated by numbered items,
             whereas the prose for simple arguments is more natural as
             one list. *)
          if List.exists is_compound_expr args then prose_numbered_list
          else prose_list
        in
        let formal_arg_opt_name = List.hd formal_args |> fst in
        let formal_arg_name =
          match formal_arg_opt_name with
          | Some name -> name
          | None ->
              Format.kasprintf failwith
                "Expected the variadic operator %s to have a formal argument \
                 with a name, but it doesn't."
                relation.name
        in
        let formal_prose_pair = [ (formal_arg_name, args_prose) ] in
        substitute expr_prose formal_prose_pair
      else
        let formal_arg_pairs = List.combine formal_args args in
        let formal_prose_pairs =
          List.concat_map
            (fun (opt_named_term, arg) ->
              named_args_for_opt_named_term opt_named_term arg)
            formal_arg_pairs
        in
        substitute expr_prose formal_prose_pairs

    (** [short_circuit_to_prose relation_name short_circuit] returns the prose
        for the short-circuit expressions added as superscripts. *)
    and short_circuit_to_prose relation_name short_circuit =
      match short_circuit with
      | None ->
          (* This case means we should automatically extract the short-circuit macros
              from the relation's output types. *)
          let { Relation.output } = Spec.relation_for_id S.spec relation_name in
          let alternative_output_types = Utils.list_tail output in
          let short_circuit_macros =
            List.concat_map short_circuit_macros_for_type_term
              alternative_output_types
          in
          if Utils.list_is_empty short_circuit_macros then ""
          else
            Format.asprintf "\\ProseTerminateAs{%s}"
              (String.concat ", " short_circuit_macros)
      | Some [] -> ""
      | Some alternatives ->
          let layout =
            Horizontal (List.map (fun _ -> Unspecified) alternatives)
          in
          let terms_with_layouts = apply_layout_to_list layout alternatives in
          Format.asprintf "\\ProseTerminateAs{%a}"
            (PP.pp_sep_list ~sep:", " pp_expr)
            terms_with_layouts

    (** [named_args_for_opt_named_term (opt_name, term) expr] returns a list of
        pairs of argument names and their corresponding prose for a given
        optionally-named term and expression.

        For example, given them term [a : (b: A, c: C)] and expression [(x, y)],
        we need to bind [a] to the prose for [(x, y)], and then continue
        recursively into [(b: A, c: C)] with [(x, y)] to bind [b] to the prose
        for [x] and bind [c] to the prose for [y]. *)
    and named_args_for_opt_named_term (opt_name, term) expr =
      let top_level_pair =
        match opt_name with
        | None -> []
        | Some name -> [ (name, expr_to_prose expr) ]
      in
      top_level_pair @ named_args_for_term term expr

    (** [named_args_for_term term expr] returns a list of pairs of argument
        names and their corresponding prose for a given term and expression. *)
    and named_args_for_term term expr =
      match (term, expr) with
      | ( Term.Tuple { args = opt_named_term_args },
          Expr.Tuple { args = expr_args } ) ->
          List.concat_map
            (fun (opt_named_term, arg) ->
              named_args_for_opt_named_term opt_named_term arg)
            (List.combine opt_named_term_args expr_args)
      | _ -> []

    (** [pp_prose_judgment fmt judgment] renders the prose for a single judgment
        with the formatter [fmt]. *)
    let pp_prose_judgment fmt { Rule.expr; is_output } =
      let transition_to_output = function
        | Expr.Transition { rhs } -> rhs
        | _ -> assert false
      in
      if is_output then
        let expr = transition_to_output expr in
        Format.fprintf fmt "\\textbf{the result is:} %s." (expr_to_prose expr)
      else Format.fprintf fmt "%s" (expr_to_prose expr)

    (** [pp_prose_rule_element fmt element] renders the prose for a single
        element of a rule with the formatter [fmt]. *)
    let rec pp_prose_rule_element fmt element =
      match element with
      | Judgment judgment -> pp_prose_judgment fmt judgment
      | Cases cases -> pp_prose_one_applies fmt cases

    (** [pp_prose_one_applies fmt cases] renders the list [cases] with the
        formatter [fmt] with the prose that implies only one of the cases should
        apply. *)
    and pp_prose_one_applies fmt cases =
      fprintf fmt "\\OneApplies@;<0 0>%a" (pp_itemized_list pp_case) cases

    (** [pp_case fmt case] renders the prose for the single case [case] with the
        formatter [fmt]. *)
    and pp_case fmt { name; elements } =
      pp_prose_rule_elements fmt ~case_name:name elements

    (** [pp_prose_rule_elements fmt ~case_name_opt elements] renders the prose
        for a list of rule elements [elements] with the formatter [fmt]. If
        [case_name] is not empty, it is used to render an appropriate macro for
        the case. *)
    and pp_prose_rule_elements fmt ~case_name elements =
      let case_name_for_latex = StringOps.escape_underscores case_name in
      let pp_apply_macro fmt () =
        if Utils.string_is_empty case_name then fprintf fmt {|\AllApply|}
        else fprintf fmt {|\AllApplyCase{%s}|} case_name_for_latex
      in
      match elements with
      | [ (Judgment _ as element) ] when Utils.string_is_empty case_name ->
          (* An optimization for axioms. *)
          pp_prose_rule_element fmt element
      | [ (Judgment _ as element) ] ->
          (* An optimization for cases with a single judgment. *)
          fprintf fmt {|\SingleCase{%s} %a|} case_name_for_latex
            pp_prose_rule_element element
      | _ ->
          fprintf fmt "%a@;<0 2>%a" pp_apply_macro ()
            (pp_itemized_list pp_prose_rule_element)
            elements

    (** [pp_render_rule_prose fmt rule_render] renders the prose description of
        the rules referenced by [rule_render] with the formatter [fmt]. *)
    let pp_render_rule_prose fmt { RuleRender.relation_name; path } =
      let relation = Spec.relation_for_id S.spec relation_name in
      let rule_elements = Spec.filter_rule_for_path relation path in
      match rule_elements with
      | [ Cases cases ] ->
          (* When the top-level is just a list of cases, we want to start with
             an "one of the following applies" without an extra level of nesting.
             (The case of a single judgment is already handled as an optimization
             in [pp_prose_rule_elements].)
          *)
          pp_prose_one_applies fmt cases
      | _ ->
          (* The case name is empty, since we are rendering at the top-level and
             don't want to start with an "all of the following apply" or
             "one of the following applies".
          *)
          pp_prose_rule_elements fmt ~case_name:"" rule_elements

    (** [pp_render_rule_math_and_prose fmt def] renders both the mathematical
        inference rules and the prose description of the rules referenced by
        [def] with the formatter [fmt]. *)
    let pp_render_rule_math_and_prose fmt def =
      fprintf fmt "@.\\paragraph{Formally}@.%a@.@.\\paragraph{Prose}@.%a@.@."
        pp_render_rule def pp_render_rule_prose def

    (** [pp_render_rule_macro fmt def] renders the LaTeX wrapper macro
        [\DefineRule{name}{...}] around the rendering of the mathematical
        inference rules referenced by [def] with the formatter [fmt]. *)
    let pp_render_rule_macro fmt def =
      fprintf fmt {|\%s{%s}{@.%a@.} %% End%s|} define_rule_macro_name
        def.RuleRender.name pp_render_rule def define_rule_macro_name

    (** [pp_render_rule_prose_macro fmt def] renders the LaTeX wrapper macro
        [\DefineProse{name}{...}] around the rendering of the prose description
        of the rules referenced by [def] with the formatter [fmt]. *)
    let pp_render_rule_prose_macro fmt def =
      fprintf fmt {|\%s{%s}{@.%a@.} %% End%s|} define_prose_macro_name
        def.RuleRender.name pp_render_rule_prose def define_prose_macro_name

    (** [pp_render_rule_math_and_prose_macros fmt def] renders both LaTeX
        wrapper macros for the rendering of the mathematical inference rules and
        the prose description of the rules referenced by [def] with the
        formatter [fmt]. *)
    let pp_render_rule_math_and_prose_macros fmt def =
      pp_render_rule_macro fmt def;
      fprintf fmt "@.@.";
      pp_render_rule_prose_macro fmt def
  end

  (** [pp_nonterminal_with_actions fmt def] renders syntax and actions when
      every production in the grammar type [def] has a generated build rule.
      Requires [Spec.has_build_rules S.spec def] to be true. *)
  let pp_nonterminal_with_actions fmt ({ Type.name } as def) =
    let pp_action fmt variant =
      let judgments = Spec.action_rule_for_variant S.spec variant in
      pp_parenthesized Braces true
        (fun fmt action_rule ->
          fprintf fmt "@.  %a@. "
            (RenderRule.pp_math_rule_from_judgments ?name:None
               ~conclusion_rhs_only:true)
            action_rule)
        fmt judgments
    in
    fprintf fmt {|@.\%s{%s}{%a} %% End%s|} define_nonterminal_build_macro_name
      (Grammar.nonterminal_name name)
      (pp_type_definition ~pp_action)
      def define_nonterminal_build_macro_name

  (** [pp_constant_definition_macro fmt def] renders the LaTeX wrapper macro
      [\DefineConstant{name}{...}] around the rendering of a constant definition
      [def] with the formatter [fmt].*)
  let pp_constant_definition fmt
      ({ Constant.name; opt_value_and_attributes } as def) =
    match opt_value_and_attributes with
    | None -> fprintf fmt "$%a$" SymbolMacros.pp_latex_command name
    | Some (value, _) ->
        let layout =
          match Constant.value_math_layout def with
          | Some layout -> layout
          | None -> Unspecified
        in
        fprintf fmt {| \[ %a %a %a \] |} SymbolMacros.pp_latex_command name
          pp_macro Macros.triangleq_macro_name RenderRule.pp_expr (value, layout)

  (** [pp_constant_definition_macro fmt def] renders the LaTeX wrapper macro
      [\DefineConstant{name}{...}] around the rendering of a constant definition
      [def] with the formatter [fmt].*)
  let pp_constant_definition_macro fmt ({ Constant.name } as def) =
    let hyperlink_target = SymbolMacros.hypertarget name in
    fprintf fmt {|\%s{%s}{%a%a} %% End%s|} define_constant_macro_name name
      pp_texthypertarget hyperlink_target pp_constant_definition def
      define_constant_macro_name

  (** [pp_elem fmt elem] renders an element of the specification. *)
  let pp_elem fmt = function
    | Elem_Constant def -> pp_constant_definition fmt def
    | Elem_Type def -> pp_type_definition fmt def
    | Elem_Relation def -> pp_relation_definition fmt def
    | Elem_RenderTypes def -> RenderTypeSubsets.pp_render_types fmt def
    | Elem_RenderRule def -> RenderRule.pp_render_rule_math_and_prose fmt def

  (** [pp_elem_definition_macro fmt elem] renders a macro definition for an
      element of the specification. *)
  let pp_elem_definition_macro fmt = function
    | Elem_Constant def -> pp_constant_definition_macro fmt def
    | Elem_Type def ->
        (* rendering generic types, ASTs, and syntax-only macros. *)
        pp_type_definition_macro fmt def;
        (* rendering macros only for grammar types with syntax+action. *)
        if Spec.has_build_rules S.spec def then
          pp_nonterminal_with_actions fmt def
    | Elem_Relation def -> pp_relation_definition_macro fmt def
    | Elem_RenderTypes def -> RenderTypeSubsets.pp_render_types_macro fmt def
    | Elem_RenderRule def ->
        RenderRule.pp_render_rule_math_and_prose_macros fmt def

  (** Renders a LaTeX document containing all of the elements in [S.spec]. A
      header and footer are added to enable compiling the generated file
      separately, for testing and debugging. *)
  let render_latex_debug_elements fmt =
    let _print_header =
      fprintf fmt
        {|\documentclass{book}
\input{ASLmacros.tex}
\usepackage{rendering_macros}
\input{generated_macros.tex}
\begin{document}@.|}
    in
    let _print_elements =
      List.iter
        (fun elem ->
          let name = elem_name elem in
          let latex_name =
            Latex.spec_var_to_latex_var ~font_type:Latex.Text name
          in
          match elem with
          | Elem_Relation _ when is_operator elem -> ()
          | Elem_Constant _ | Elem_Type _ | Elem_RenderTypes _
          | Elem_RenderRule _ | Elem_Relation _ ->
              fprintf fmt {|
\section*{%s}
%a
|} latex_name pp_elem elem)
        (Spec.elements S.spec)
    in
    let _print_footer = fprintf fmt {|@.\end{document}@.|} in
    ()

  (** [generate_latex_macros fmt] generates LaTeX macros for all of the elements
      defined in [S.spec] using the formatter [fmt]. *)
  let generate_latex_macros fmt =
    let open AST in
    let _header =
      fprintf fmt
        {|%% ==================================================
%% AUTO-GENERATED - DO NOT EDIT
%% ==================================================

%% ------------------
%% Macros for symbols
%% ------------------

|}
    in
    let () = SymbolMacros.pp_definitions fmt in
    let _elements_header =
      fprintf fmt
        {|

%% -------------------
%% Macros for elements
%% -------------------

|}
    in
    (* For now, we don't render operator definitions.
    In particular, attempting to render parameteric
    operators will fail since pp_relation does not currently
    adjust the symbol table. *)
    let elements_needing_macros =
      List.filter (fun elem -> not (is_operator elem)) (Spec.elements S.spec)
    in
    let _element_macros =
      pp_print_list
        ~pp_sep:(fun fmt () -> fprintf fmt "@.@.")
        pp_elem_definition_macro fmt elements_needing_macros
    in
    let _footer = fprintf fmt "@." in
    ()

  let render fmt =
    let () = generate_latex_macros fmt in
    ()

  let render_debug fmt =
    let () = render_latex_debug_elements fmt in
    ()
end

(** Renders the macros for [spec] by using the Make functor internally. *)
let render spec fmt =
  let module R = Make (struct
    let spec = spec
  end) in
  R.render fmt

(** Renders macro invocations for [spec] by using the Make functor internally.
*)
let render_debug spec fmt =
  let module R = Make (struct
    let spec = spec
  end) in
  R.render_debug fmt

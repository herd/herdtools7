open AST

(** [ordinary_elements source] returns the ordinary elements of [source] in
    source order. *)
let ordinary_elements source =
  List.filter_map
    (function Elem_Ordinary elem -> Some elem | Elem_Grammar _ -> None)
    source

let elem_name = function
  | Elem_Type { Type.name }
  | Elem_Relation { Relation.name }
  | Elem_Constant { Constant.name }
  | Elem_RenderTypes { TypesRender.name }
  | Elem_RenderRule { RuleRender.name } ->
      name

let rec vars_of_type_term term =
  let open Term in
  let listed_vars =
    match term with
    | Label _ | Parameter _ | ConstantsSet _ -> []
    | TypeOperator { term } -> opt_named_term_to_var_list term
    | ParamType { term } -> opt_named_term_to_var_list term
    | Tuple { args } -> vars_of_opt_named_type_terms args
    | Record { fields } ->
        List.concat_map
          (fun { name; term } -> name :: vars_of_type_term term)
          fields
    | Function { from_type; to_type } ->
        opt_named_term_to_var_list from_type
        @ opt_named_term_to_var_list to_type
  in
  List.sort_uniq String.compare listed_vars

(** [opt_named_term_to_var_list (var, t)] returns the list of term-naming
    variables that occur at any depth inside [t], plus [var] if it is [Some x].
*)
and opt_named_term_to_var_list (var, t) =
  Option.to_list var @ vars_of_type_term t

and vars_of_opt_named_type_terms opt_named_terms =
  List.concat_map opt_named_term_to_var_list opt_named_terms

let variant_to_label_opt { TypeVariant.term } =
  match term with
  | Label { label } -> Some label
  | Tuple { label_opt } | Record { label_opt } -> label_opt
  | _ -> None

let is_operator elem =
  match elem with
  | Elem_Relation { Relation.is_operator } -> is_operator
  | _ -> false

let sort_record_fields fields =
  List.sort
    (fun { Term.name = name1 } { Term.name = name2 } ->
      String.compare name1 name2)
    fields

(** A wrapper type for the different kinds of elements in a spec that are
    associated with an identifier. *)
type definition_node =
  | Node_Type of Type.t
  | Node_Relation of Relation.t
  | Node_TypeVariant of TypeVariant.t
  | Node_Constant of Constant.t
  | Node_RecordField of Term.record_field

(** [definition_node_name node] returns the name associated with the definition
    node [node]. *)
let definition_node_name = function
  | Node_Type { Type.name }
  | Node_Relation { Relation.name }
  | Node_Constant { Constant.name }
  | Node_RecordField { name } ->
      name
  | Node_TypeVariant def -> Option.get (variant_to_label_opt def)

let loc_of_definition_node = function
  | Node_Type { Type.loc }
  | Node_Relation { Relation.loc }
  | Node_Constant { Constant.loc }
  | Node_TypeVariant { TypeVariant.loc }
  | Node_RecordField { Term.loc } ->
      loc

(** [math_macro_opt_for_node node] returns the command specified by [node]'s
    [@math_macro] attribute, or [None] if the attribute is absent. *)
let math_macro_opt_for_node = function
  | Node_Type def -> Type.math_macro def
  | Node_Relation def -> Relation.math_macro def
  | Node_TypeVariant def -> TypeVariant.math_macro def
  | Node_Constant def -> Constant.math_macro def
  | Node_RecordField def -> Term.record_field_math_macro def

(** Lists nodes that define identifiers and can be referenced. *)
let list_definition_nodes ast =
  List.fold_right
    (fun elem acc_nodes ->
      match elem with
      | Elem_Relation def -> Node_Relation def :: acc_nodes
      | Elem_Type ({ Type.variants } as def) ->
          (* Labelled types directly under this type are considered defined here,
             but labelled types nested further in are considered as type references.
          *)
          let acc_nodes =
            List.fold_right
              (fun ({ TypeVariant.term } as variant) acc_nodes ->
                match term with
                | Parameter _ -> acc_nodes
                | Label _ | Tuple { label_opt = Some _ } ->
                    Node_TypeVariant variant :: acc_nodes
                | Record { label_opt; fields } ->
                    let field_nodes =
                      List.map (fun field -> Node_RecordField field) fields
                    in
                    let variant_if_labelled =
                      Option.map (fun _ -> Node_TypeVariant variant) label_opt
                      |> Option.to_list
                    in
                    variant_if_labelled @ field_nodes @ acc_nodes
                | Tuple { label_opt = None }
                | Function _ | ConstantsSet _ | TypeOperator _ | ParamType _ ->
                    acc_nodes)
              variants acc_nodes
          in
          Node_Type def :: acc_nodes
      | Elem_Constant def -> Node_Constant def :: acc_nodes
      (* Although a render defines an identifier, it does not carry semantic
         meaning, and cannot be referenced elsewhere. *)
      | Elem_RenderTypes _ | Elem_RenderRule _ -> acc_nodes)
    ast []

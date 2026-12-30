open AST

val ordinary_elements : AST.source -> AST.t
(** [ordinary_elements source] unwraps ordinary source elements in source order.
*)

val elem_name : elem -> string
(** [elem_name elem] returns the name of the top-level element [elem]. *)

val vars_of_type_term : Term.t -> string list
(** [vars_of_type_term term] returns the list of term-naming variables that
    occur at any depth inside [term]. The list is sorted and contains no
    duplicates. *)

val vars_of_opt_named_type_terms : Term.opt_named_type_term list -> string list
(** [vars_of_opt_named_type_terms terms] returns the list of term-naming
    variables that occur at any depth inside [terms]. *)

val variant_to_label_opt : TypeVariant.t -> string option
(** [variant_to_label_opt variant] returns the label of [variant] if it has one,
    or [None] otherwise. *)

val is_operator : elem -> bool
(** [is_operator elem] returns [true] if [elem] corresponds to an operator, and
    [false] otherwise. *)

val sort_record_fields : Term.record_field list -> Term.record_field list
(** [sort_record_fields fields] returns [fields] sorted by field name. *)

(** Wraps AST nodes that define identifiers that may appear in type terms and
    expression terms: types, constants, relations, type variants, and record
    fields. *)
type definition_node =
  | Node_Type of Type.t
  | Node_Relation of Relation.t
  | Node_TypeVariant of TypeVariant.t
  | Node_Constant of Constant.t
  | Node_RecordField of Term.record_field

val definition_node_name : definition_node -> string
(** The identifier defined by a node. *)

val loc_of_definition_node : definition_node -> source_location
(** The source location of a definition node. *)

val math_macro_opt_for_node : definition_node -> string option
(** [math_macro_opt_for_node node] returns the command specified by [node]'s
    [@math_macro] attribute, or [None] if the attribute is absent. *)

val list_definition_nodes : AST.t -> definition_node list
(** List the nodes defining identifiers, including labelled type variants and
    record fields. *)

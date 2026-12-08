(** A module for representing the abstract syntax trees of aslspec --- the
    domain-specific language that defines the semantics-specification for ASL.
*)

type position = Lexing.position
type source_location = { start_pos : position; end_pos : position }

exception SpecError of { loc : source_location; msg : string }

let missing_location =
  let dummy_pos = Lexing.dummy_pos in
  { start_pos = dummy_pos; end_pos = dummy_pos }

(** Extends an error message and re-raises an exception. This is a temporary
    hack until the AST supports source locations. *)
let stack_spec_error loc msg extra_msg =
  let full_msg = Printf.sprintf "%s\n%s" msg extra_msg in
  raise (SpecError { loc; msg = full_msg })

(** Specifies a visual layout for a compound term. *)
type layout =
  | Unspecified
      (** No specific layout, appropriate for atomic terms and terms with
          singleton lists. *)
  | Horizontal of layout list
      (** Specifies a horizontal layout for terms where the layout for each term
          is specified individually. *)
  | Vertical of layout list
      (** Specifies a vertical layout for terms where the layout for each term
          is specified individually. *)

(** A module for totally ordered attribute keys. *)
module AttributeKey = struct
  type t =
    | Prose_Description
        (** A description of the element in prose with template variables in the
            format [{var}]. *)
    | Prose_Application
        (** A description of the element in prose, describing the value produced
            by applying the relation to argument expressions. Can contain
            template variables in the format [{var}]. *)
    | Prose_Transition
        (** A description of the element in prose, describing its transition in
            an inference rule premise. Can contain template variables in the
            format [{var}]. *)
    | Math_Macro  (** A LaTeX macro name for the element. *)
    | Math_Layout  (** The visual layout of the element. *)
    | Associative
        (** Whether an operator over a list of arguments should be rendered as a
            list of expressions separated by the operator macro. *)
    | Custom
        (** Whether an operator over a list of arguments should be rendered by a
            custom multi-argument macro. *)
    | Typecast  (** Whether an operator serves only to perform a typecast. *)
    | Short_Circuit_Macro
        (** A LaTeX macro name to succinctly denote any value of a type [T].
            This is used to denote the short-circuit result of a relation
            application yielding a value of type [T]. *)
    | No_LHS_Hypertargets
        (** Suppresses hypertargets for the LHS of type definitions in
            [TypesRender] elements. *)

  (* A total ordering on attribute keys. *)
  let compare a b =
    let key_to_int = function
      | Prose_Description -> 0
      | Prose_Application -> 1
      | Prose_Transition -> 2
      | Math_Macro -> 3
      | Math_Layout -> 4
      | Short_Circuit_Macro -> 5
      | No_LHS_Hypertargets -> 6
      | Associative -> 7
      | Custom -> 8
      | Typecast -> 9
    in
    let a_int = key_to_int a in
    let b_int = key_to_int b in
    Int.compare a_int b_int

  (** Converts an attribute key with the same string as the corresponding token.
  *)
  let to_str = function
    | Prose_Description -> "@description"
    | Prose_Application -> "@application"
    | Prose_Transition -> "@transition"
    | Math_Macro -> "@math_macro"
    | Math_Layout -> "@math_layout"
    | Short_Circuit_Macro -> "@short_circuit_macro"
    | No_LHS_Hypertargets -> "@no_lhs_hypertargets"
    | Associative -> "@associative"
    | Custom -> "@custom"
    | Typecast -> "@typecast"
end

(** A value associated with an attribute key. *)
type attribute =
  | StringAttribute of string
  | MathMacroAttribute of string
  | MathLayoutAttribute of layout
  | FlagAttribute
      (** An enabled flag. An absent attribute means the flag is disabled. *)

type attribute_pairs = (AttributeKey.t * attribute) list

(** A module for associating attributes with attribute keys. *)
module Attributes = struct
  include Map.Make (AttributeKey)

  type 'a map = 'a t
  (** Shadows [Map.t] with a dedicated map type. *)

  type nonrec t = attribute t

  (** Shadows [of_list] by raising a [SpecError] exception on pairs containing
      the same key. *)
  let of_list pairs =
    List.fold_left
      (fun acc_map (k, v) ->
        if mem k acc_map then
          let msg =
            Format.sprintf "Duplicate attribute: '%s'" (AttributeKey.to_str k)
          in
          raise (SpecError { loc = missing_location; msg })
        else add k v acc_map)
      empty pairs

  (** Helper functions for typed attribute access *)

  (** [find_string key attrs] returns [Some s] if [key] maps to a
      [StringAttribute s] in [attrs], [None] otherwise. This assumes that [key]
      is indeed a string attribute. *)
  let find_string key attrs =
    match find_opt key attrs with
    | Some (StringAttribute s) -> Some s
    | Some _ -> assert false
    | _ -> None

  (** [get_string_or_empty key attrs] returns the string value for [key] in
      [attrs], or [""] if not found. *)
  let get_string_or_empty key attrs =
    match find_opt key attrs with
    | Some (StringAttribute s) -> s
    | Some _ -> assert false
    | _ -> ""

  (** [get_string_exn key attrs] returns the string value for [key] in [attrs],
      or asserts false if not found or wrong type. *)
  let get_string_exn key attrs =
    match find_opt key attrs with
    | Some (StringAttribute s) -> s
    | _ -> assert false

  (** [find_math_macro key attrs] returns [Some s] if [key] is bound to the math
      macro [s], and [None] otherwise. This assumes that [key] is indeed a math
      macro attribute. *)
  let find_math_macro key attrs =
    match find_opt key attrs with
    | Some (MathMacroAttribute s) -> Some s
    | Some _ -> assert false
    | _ -> None

  (** [find_layout key attrs] returns [Some layout] if [key] is bound to
      [layout] in [attrs], and [None] otherwise. This assumes that [key] is
      indeed a math layout attribute. *)
  let find_layout key attrs =
    match find_opt key attrs with
    | Some (MathLayoutAttribute layout) -> Some layout
    | Some _ -> assert false
    | _ -> None

  (** [has_flag key attrs] returns whether the flag [key] is present in [attrs].
  *)
  let has_flag key attrs =
    match find_opt key attrs with
    | Some FlagAttribute -> true
    | Some _ -> assert false
    | None -> false
end

module Term = struct
  (** The kind of a type, either generic or AST-specific. *)
  type type_kind = TypeKind_Generic | TypeKind_AST

  (** A unary operator that transforms one type into another. *)
  type type_operator =
    | Powerset  (** All subsets (finite and infinite) of the given type. *)
    | Powerset_Finite  (** All finite subsets of the given type. *)
    | List0
        (** All (empty and non-empty) sequences of the given member type. *)
    | List1  (** All non-empty sequences of the given member type. *)
    | Option  (** A set containing at most a single value of the given type. *)

  let type_operator_equal op1 op2 =
    match (op1, op2) with
    | Powerset, Powerset -> true
    | Powerset_Finite, Powerset_Finite -> true
    | List0, List0 -> true
    | List1, List1 -> true
    | Option, Option -> true
    | _ -> false

  (** Terms for constructing types out of other types, with [Label] being the
      leaf case.

      In the context of a type definition, a [Label] variant defines a new
      label. That is, a type representing just this single label. In other
      contexts, for example a type variant appearing in the signature of a
      relation, this can refer to a type defined elsewhere. *)
  type t =
    | Label of { loc : source_location; label : string }
        (** Either a set containing the single value named by the given string
            or a reference to a type with the given name. *)
    | Parameter of { loc : source_location; name : string }
        (** A named type parameter. The parser constructs an instance of
            [Label], which is later substituted by an instance of [Parameter] in
            [SubstituteTypeParameters]. *)
    | TypeOperator of {
        loc : source_location;
        op : type_operator;
        term : opt_named_type_term;
      }
        (** A set containing all types formed by applying the type operator [op]
            to the type given by [term]. *)
    | ParamType of {
        loc : source_location;
        typename : string;
        term : opt_named_type_term;
      }
        (** A set containing all types formed by instantiating the parameterized
            type [typename] with the parameter [term]. For example, if we have
            {[
              typedef Tree[[T]] =
              | Leaf(value: T)
              | Node(left: Tree[[T]], right: Tree[[T]])

              relation walk_tree(x: Tree[[Z]]) -> list0(Z) = ...
            ]}
            then [ Tree[[Z]] ] is represented by a [ParamType] with [typename] =
            "Tree" and [term] represented by the type parameter [Z]. *)
    | Tuple of {
        loc : source_location;
        label_opt : string option;
        args : opt_named_type_term list;
      }
        (** A set containing all optionally-labelled tuples formed by the given
            argument terms. An unlabelled tuple containing a single term is a
            special case - its domain is the domain of that term; this serves to
            reference types defined elsewhere. *)
    | Record of {
        loc : source_location;
        label_opt : string option;
        fields : record_field list;
      }
        (** A set containing all optionally-labelled records formed by the given
            fields. *)
    | ConstantsSet of { loc : source_location; labels : string list }
        (** A set containing all constants formed by the given labels. *)
    | Function of {
        loc : source_location;
        from_type : opt_named_type_term;
        to_type : opt_named_type_term;
        total : bool;
      }
        (** A set containing all functions formed by the given types. If [total]
            is true, the function is total, otherwise it is partial. *)

  and named_type_term = string * t
  (** A term associated with a variable name. *)

  and opt_named_type_term = string option * t
  (** A term optionally associated with a variable name. *)

  and record_field = {
    loc : source_location;
    name : string;
    term : t;
    att : Attributes.t;
  }
  (** A field of a record type. *)

  (** [loc_of term] returns the source location of [term]. *)
  let loc_of term =
    match term with
    | Label { loc }
    | Parameter { loc }
    | TypeOperator { loc }
    | ParamType { loc }
    | Tuple { loc }
    | Record { loc }
    | Function { loc }
    | ConstantsSet { loc } ->
        loc

  (** [make_label loc label] Constructs a label with the given location [loc]
      and label [label]. *)
  let make_label loc label = Label { loc; label }

  (** [make_type_operation loc op term] constructs a type term in which [op] is
      applied to [term] at source location [loc]. *)
  let make_type_operation loc op term = TypeOperator { loc; op; term }

  let make_param_type loc typename term = ParamType { loc; typename; term }

  (** [make_tuple loc args] constructs an unlabelled tuple with arguments [args]
      at source location [loc]. *)
  let make_tuple loc args = Tuple { loc; label_opt = None; args }

  (** [make_labelled_tuple loc label args] constructs a tuple labelled [label]
      with arguments [args] at source location [loc]. *)
  let make_labelled_tuple loc label args =
    Tuple { loc; label_opt = Some label; args }

  let make_record_field loc (name, term) attributes =
    let att = Attributes.of_list attributes in
    { loc; name; term; att }

  (** [make_record loc fields] constructs an unlabelled record with fields
      [fields] at source location [loc]. *)
  let make_record loc fields = Record { loc; label_opt = None; fields }

  let field_type { term } = term
  let field_name { name } = name

  let record_field_math_macro { att } =
    Attributes.find_math_macro AttributeKey.Math_Macro att

  let record_field_prose_description { att } =
    Attributes.get_string_or_empty AttributeKey.Prose_Description att

  (** [make_labelled_record loc label fields] constructs a record labelled
      [label] with fields [fields] at source location [loc]. *)
  let make_labelled_record loc label fields =
    Record { loc; label_opt = Some label; fields }
end

module Expr = struct
  (** A term that can be used to form a rule judgment. *)
  type t =
    | Var of { loc : source_location; id : string }
    | FieldAccess of { loc : source_location; base : t; field : string }
    | ListIndex of { loc : source_location; list_var : string; index : t }
        (** An expression indexing into the list variable [list_var] at position
            [index]. *)
    | Record of {
        loc : source_location;
        label_opt : string option;
        fields : (string * t) list;
      }  (** A record construction expression. *)
    | RecordUpdate of {
        loc : source_location;
        record_expr : t;
        updates : (string * t) list;
      }
        (** A record update expression that updates the fields given in
            [updates] of the record given by [record_expr]. *)
    | UnresolvedApplication of { loc : source_location; lhs : t; args : t list }
        (** An application expression whose left-hand side has not yet been
            resolved. *)
    | Tuple of {
        loc : source_location;
        label_opt : string option;
        args : t list;
      }
    | Relation of {
        loc : source_location;
        name : string;
        is_operator : bool;
        args : t list;
      }
    | Map of { loc : source_location; lhs : t; args : t list }
        (** A map expression applies a function given by [lhs] to [args]. *)
    | Transition of {
        loc : source_location;
        lhs : t;
        rhs : t;
        short_circuit : t list option;
            (** The optional [short_circuit] contains short-circuiting
                alternatives. If [short_circuit] is [None], the alternatives are
                taken from the corresponding relation definition. Otherwise,
                they are overridden. *)
      }
        (** A transition from the [lhs] configuration to the [rhs] configuration
            with optional alternatives. *)
    | Indexed of {
        loc : source_location;
        index : string;
        list_var : string;
        body : t;
      }
    | NamedExpr of {
        loc : source_location;
        expr : t;
        name : string;
        same_name : bool;
      }
        (** An (internally-)named expression. Used for giving names to
            sub-expressions appearing in the output configuration of an output
            judgment. Initially, all expressions are unnamed, names are assigned
            during rule resolution. [same_name] indicates whether the name of
            this expression is the same as the name of its sub-expression, which
            is used to determine whether to render the name in the output. *)

  (** [loc_of expr] returns the source location of [expr]. *)
  let loc_of = function
    | Var { loc }
    | FieldAccess { loc }
    | ListIndex { loc }
    | Record { loc }
    | RecordUpdate { loc }
    | UnresolvedApplication { loc }
    | Tuple { loc }
    | Relation { loc }
    | Map { loc }
    | Transition { loc }
    | Indexed { loc }
    | NamedExpr { loc } ->
        loc

  (** [make_var loc id] constructs a variable expression with identifier [id] at
      source location [loc]. *)
  let make_var loc id = Var { loc; id }

  (** [make_tuple loc args] constructs a tuple expression with arguments [args]
      at source location [loc]. *)
  let make_tuple loc args = Tuple { loc; label_opt = None; args }

  let make_labelled_tuple loc label args =
    Tuple { loc; label_opt = Some label; args }

  let make_opt_labelled_tuple loc label_opt args =
    Tuple { loc; label_opt; args }

  (** [make_application loc lhs args] constructs an application expression with
      left-hand side [lhs] and argument expressions [args] at source location
      [loc]. During rule resolution, [lhs] is expected to resolve to either a
      relation name or a tuple label. *)
  let make_application loc lhs args = UnresolvedApplication { loc; lhs; args }

  (** [make_operator_application loc name args] constructs an application
      expression representing the application of operator [name] to [args] at
      source location [loc]. *)
  let make_operator_application loc name args =
    Relation { loc; name; is_operator = true; args }

  let make_record loc label_opt fields = Record { loc; label_opt; fields }

  let make_record_update loc record_expr updates =
    RecordUpdate { loc; record_expr; updates }

  let make_list_index loc list_var index = ListIndex { loc; list_var; index }
end

(** A datatype for a constant definition. *)
module Constant : sig
  type t = {
    loc : source_location;
    name : string;
    opt_type : Term.t option;
    opt_value_and_attributes : (Expr.t * Attributes.t) option;
    att : Attributes.t;
  }

  val make :
    source_location ->
    string ->
    Term.t option ->
    (Expr.t * attribute_pairs) option ->
    attribute_pairs ->
    t

  val attributes_to_list : t -> attribute_pairs
  val prose_description : t -> string
  val math_macro : t -> string option

  val value_math_layout : t -> layout option
  (** The layout for the value, if one exists. *)
end = struct
  type t = {
    loc : source_location;
    name : string;
    opt_type : Term.t option;
    opt_value_and_attributes : (Expr.t * Attributes.t) option;
    att : Attributes.t;
  }

  let attributes_to_list self = Attributes.bindings self.att

  open Attributes

  let make loc name opt_type opt_value_and_attribute_pairs attributes =
    let opt_value_and_attributes =
      match opt_value_and_attribute_pairs with
      | Some (e, attr_pairs) -> Some (e, Attributes.of_list attr_pairs)
      | None -> None
    in
    {
      loc;
      name;
      opt_type;
      opt_value_and_attributes;
      att = Attributes.of_list attributes;
    }

  let prose_description self =
    Attributes.get_string_or_empty AttributeKey.Prose_Description self.att

  let math_macro self =
    Attributes.find_math_macro AttributeKey.Math_Macro self.att

  let value_math_layout self =
    match self.opt_value_and_attributes with
    | Some (_, attrs) -> Attributes.find_layout AttributeKey.Math_Layout attrs
    | None -> None
end

(** A datatype for top-level type terms used in the definition of a type. *)
module TypeVariant : sig
  open Term

  type t = {
    loc : source_location;
    type_kind : type_kind;
    term : Term.t;
    att : Attributes.t;
  }

  val make : type_kind -> Term.t -> attribute_pairs -> t
  val attributes_to_list : t -> attribute_pairs
  val prose_description : t -> string
  val math_macro : t -> string option

  val math_layout : t -> layout option
  (** The layout of the type term when rendered in the context of its containing
      type. *)
end = struct
  type t = {
    loc : source_location;
    type_kind : Term.type_kind;
    term : Term.t;
    att : Attributes.t;
  }

  let make type_kind term attribute_pairs =
    {
      loc = Term.loc_of term;
      type_kind;
      term;
      att = Attributes.of_list attribute_pairs;
    }

  open Attributes

  let attributes_to_list self = bindings self.att

  let prose_description self =
    Attributes.get_string_or_empty AttributeKey.Prose_Description self.att

  let math_macro self =
    Attributes.find_math_macro AttributeKey.Math_Macro self.att

  let math_layout self =
    Attributes.find_layout AttributeKey.Math_Layout self.att
end

(** A datatype for a type definition. *)
module Type : sig
  type t = {
    loc : source_location;
    name : string;
    param_opt : string option;
    type_kind : Term.type_kind;
    variants : TypeVariant.t list;
    att : Attributes.t;
  }

  val make :
    source_location ->
    type_kind:Term.type_kind ->
    name:string ->
    param_opt:string option ->
    variants:TypeVariant.t list ->
    attribute_pairs:attribute_pairs ->
    t

  val attributes_to_list : t -> attribute_pairs
  val prose_description : t -> string
  val math_macro : t -> string option
  val short_circuit_macro : t -> string option

  val math_layout : t -> layout option
  (** The layout used when rendered as a stand-alone type definition. *)
end = struct
  type t = {
    loc : source_location;
    name : string;
    param_opt : string option;
    type_kind : Term.type_kind;
    variants : TypeVariant.t list;
    att : Attributes.t;
  }

  let make loc ~type_kind ~name ~param_opt ~variants ~attribute_pairs =
    (* The [type_kind] of the variants is the [type_kind] given above. *)
    let variants_with_parent_type_kind =
      List.map
        (fun ({ TypeVariant.term } as variant) ->
          let attribute_pairs = TypeVariant.attributes_to_list variant in
          TypeVariant.make type_kind term attribute_pairs)
        variants
    in
    {
      loc;
      type_kind;
      name;
      param_opt;
      variants = variants_with_parent_type_kind;
      att = Attributes.of_list attribute_pairs;
    }

  open Attributes

  let attributes_to_list self = Attributes.bindings self.att

  let prose_description self =
    Attributes.get_string_or_empty AttributeKey.Prose_Description self.att

  let math_macro self =
    Attributes.find_math_macro AttributeKey.Math_Macro self.att

  let short_circuit_macro self =
    Attributes.find_math_macro AttributeKey.Short_Circuit_Macro self.att

  let math_layout self =
    Attributes.find_layout AttributeKey.Math_Layout self.att
end

(** A datatype for a set of inference rules for a given relation. *)
module Rule = struct
  open Expr

  type judgment = { expr : Expr.t; is_output : bool; att : Attributes.t }
  (** A judgment represents either a premise or the the output configuration of
      the conclusion. If [is_output] is [true], the judgment represents the
      output configuration of the conclusion. *)

  (** [judgment_layout] returns the layout attribute of a judgment, if one was
      specified, and [Unspecified] otherwise. *)
  let judgment_layout { att } =
    match Attributes.find_opt AttributeKey.Math_Layout att with
    | Some (MathLayoutAttribute layout) -> layout
    | _ -> Unspecified

  (** A tree of elements. *)
  type rule_element =
    | Judgment of judgment  (** A leaf judgment. *)
    | Cases of case list

  and case = { name : string; elements : rule_element list }
  (** A named sub-tree of rule elements. *)

  type t = rule_element list

  (** The absolute path of a case name. *)
  let join_case_names names = String.concat "." names

  let make_judgement expr ~is_output attributes =
    { expr; is_output; att = Attributes.of_list attributes }

  let make_case name elements = { name; elements }
  let make_cases cases = Cases cases
  let make_root elements = elements
end

(** A datatype for a relation definition. *)
module Relation : sig
  type relation_property =
    | RelationProperty_Relation
    | RelationProperty_Function

  type relation_category =
    | RelationCategory_Typing
    | RelationCategory_Semantics

  type t = {
    loc : source_location;
    name : string;
    parameters : string list;
        (** Type parameters. Currently, only available to operators. *)
    is_operator : bool;
    is_variadic : bool;
        (** Whether the operator accepts a variable number of arguments. *)
    property : relation_property;
    category : relation_category option;
    input : Term.opt_named_type_term list;
    output : Term.t list;
    att : Attributes.t;
    rule_opt : Rule.t option;
  }

  val make :
    source_location ->
    string ->
    relation_property ->
    relation_category option ->
    Term.opt_named_type_term list ->
    Term.t list ->
    attribute_pairs ->
    Rule.t option ->
    t

  val make_operator :
    source_location ->
    string ->
    string list ->
    Term.opt_named_type_term list ->
    Term.t ->
    bool ->
    attribute_pairs ->
    t

  val attributes_to_list : t -> attribute_pairs
  val prose_description : t -> string
  val math_macro : t -> string option
  val prose_application : t -> string
  val prose_transition : t -> string

  val is_associative_operator : t -> bool
  (** [is_associative_operator t] tests whether the operator represented by [t]
      has the [associative] attributes set to [true]. *)

  val is_custom_operator : t -> bool
  (** [is_custom_operator t] tests whether the operator represented by [t] has
      the [custom] attributes set to [true]. *)

  val is_typecast_operator : t -> bool
  (** [is_typecast_operator t] tests whether the operator represented by [t] has
      the [typecast] attributes set to [true]. *)

  val math_layout : t -> layout option
  (** The layout used when rendered as a stand-alone relation definition. *)
end = struct
  type relation_property =
    | RelationProperty_Relation
    | RelationProperty_Function

  type relation_category =
    | RelationCategory_Typing
    | RelationCategory_Semantics

  type t = {
    loc : source_location;
    name : string;
    parameters : string list;
    is_operator : bool;
    is_variadic : bool;
    property : relation_property;
    category : relation_category option;
    input : Term.opt_named_type_term list;
    output : Term.t list;
    att : Attributes.t;
    rule_opt : Rule.t option;
  }

  let make loc name property category input output attributes rule_opt =
    {
      loc;
      name;
      parameters = [];
      is_operator = false;
      is_variadic = false;
      property;
      category;
      input;
      output;
      att = Attributes.of_list attributes;
      rule_opt;
    }

  let make_operator loc name parameters input output_type is_variadic attributes
      =
    {
      loc;
      name;
      parameters;
      is_operator = true;
      is_variadic;
      property = RelationProperty_Function;
      category = None;
      input;
      output = [ output_type ];
      att = Attributes.of_list attributes;
      rule_opt = None;
    }

  let attributes_to_list self = Attributes.bindings self.att

  open Attributes

  let prose_description self =
    Attributes.get_string_or_empty AttributeKey.Prose_Description self.att

  let math_macro self =
    Attributes.find_math_macro AttributeKey.Math_Macro self.att

  let prose_transition self =
    let template =
      Attributes.get_string_or_empty AttributeKey.Prose_Transition self.att
    in
    (* For now, the template must only relate to the input portion
       in the style of "operating on {arg1}...{argn} yields".
       We allow relating prose to each outcome by separating them with a "|" in the template,
       but we only use the first portion of the template.
       That is, given "operating on {arg1}...{argn} yields | ...",
       we only use "operating on {arg1}...{argn} yields" as the template.
       In the future, we may use the portions after the first "|" by matching them to the
       output based on the type of the output.
    *)
    String.split_on_char '|' template |> List.hd

  let prose_application self =
    Attributes.get_string_or_empty AttributeKey.Prose_Application self.att

  let math_layout self =
    Attributes.find_layout AttributeKey.Math_Layout self.att

  let is_associative_operator self =
    Attributes.has_flag AttributeKey.Associative self.att

  let is_custom_operator self = Attributes.has_flag AttributeKey.Custom self.att

  let is_typecast_operator self =
    Attributes.has_flag AttributeKey.Typecast self.att
end

(** A datatype for grouping (subsets of) type definitions. *)
module TypesRender : sig
  type type_subset_pointer = { type_name : string; variant_names : string list }

  type t = {
    loc : source_location;
    name : string;
    pointers : type_subset_pointer list;
    att : Attributes.t;
  }

  val make :
    source_location ->
    string ->
    (string * string list) list ->
    attribute_pairs ->
    t

  val attributes_to_list : t -> attribute_pairs

  val lhs_hypertargets : t -> bool
  (** Whether hypertargets should be generated for the LHS of type definitions
      in the rendered output. *)
end = struct
  type type_subset_pointer = { type_name : string; variant_names : string list }

  type t = {
    loc : source_location;
    name : string;
    pointers : type_subset_pointer list;
    att : Attributes.t;
  }

  let make loc name pointer_pairs attributes =
    {
      loc;
      name;
      pointers =
        List.map
          (fun (type_name, variant_names) -> { type_name; variant_names })
          pointer_pairs;
      att = Attributes.of_list attributes;
    }

  let attributes_to_list self = Attributes.bindings self.att

  let lhs_hypertargets self =
    not (Attributes.has_flag AttributeKey.No_LHS_Hypertargets self.att)
end

module RuleRender : sig
  type t = {
    loc : source_location;
    name : string;
    relation_name : string;
    path : string;
  }

  val make :
    source_location -> name:string -> relation_name:string -> string list -> t
end = struct
  type t = {
    loc : source_location;
    name : string;
    relation_name : string;
    path : string;
  }

  (** [make ~name ~relation_name path] creates a rule render named [name], for
      the relation [relation_name] with [path] acting as a filter on the case
      names to render. Only cases whose names match the path are included (so an
      empty path selects all cases). *)
  let make loc ~name ~relation_name path =
    { loc; name; relation_name; path = Rule.join_case_names path }
end

(** The top-level elements of a specification. *)
type elem =
  | Elem_Type of Type.t
  | Elem_Relation of Relation.t
  | Elem_Constant of Constant.t
  | Elem_RenderTypes of TypesRender.t
  | Elem_RenderRule of RuleRender.t

type t = elem list
(** A specification is a list of top-level elements. *)

(** Parsed source elements before preprocessing. *)
type source_elem = Elem_Ordinary of elem

type source = source_elem list
(** Parsed source before preprocessing. *)

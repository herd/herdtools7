(** Generate ordinary ASLSpec definitions from grammar declarations.

    Tokens generate ordinary types. For example:
    {v
      %token <Z> INT_LIT
      %token LPAR
    v}
    generates:
    {v
      typedef Spec_Token_Type_INT_LIT = Spec_Token_Value_INT_LIT(Z);
      typedef Spec_Token_Type_LPAR = Spec_Token_Value_LPAR;
    v}
    [INT_LIT] carries an integer payload; [LPAR] carries none. Tokens need no
    build relations: their payloads are already available to production actions.

    A nonterminal generates both a parse-tree type and a build relation. For
    example, given an AST type [literal] with constructor [L_Int]:
    {v
      let value : literal := i=INT_LIT; < L_Int >
    v}
    generates the type and relation signature:
    {v
      typedef Spec_Nonterminal_value =
        Spec_Production_value_1(i: Spec_Token_Type_INT_LIT);

      relation Spec_Build_value(Spec_parsed: Spec_Nonterminal_value) -> literal;
    v}
    Each production contributes a labelled tuple to the parse-tree type and a
    case to the build relation. In this example, the generated case converts
    [Spec_Production_value_1(Spec_Token_Value_INT_LIT(42))] to [L_Int(42)]. The
    parse-tree type [Spec_Nonterminal_value] differs from the result type
    [literal] specified by the author.

    A child nonterminal must be built before its value can be used by the
    action. For example, [e=expr] stores a child of type [Spec_Nonterminal_expr]
    and generates a premise:
    {v
      Spec_Build_expr(Spec_node_e) -> e;
    v}
    The action uses [e] for the built result, while [Spec_node_e] names the
    child parse node.

    Parameterised nonterminals currently generate only parse-tree types. Empty
    nonterminals and nonterminals using parameterised symbols receive build
    signatures without rules. *)

module StringMap : module type of Map.Make (String)

type production_case = { build_relation_name : string; case_name : string }
(** Identifies a production's case in its generated build relation. *)

val nonterminal_name : string -> string
(** [nonterminal_name id] returns the source name for a generated nonterminal
    type, for example ["value"] for [Spec_Nonterminal_value]. Raises
    [Invalid_argument] if [id] does not start with [Spec_Nonterminal_]. *)

val token_name_opt : string -> string option
(** [token_name_opt id] returns the source name for a generated token type, for
    example [Some "INT_LIT"] for [Spec_Token_Type_INT_LIT], or [None] otherwise.
*)

val lower : AST.source -> AST.t * production_case StringMap.t
(** [lower ast] returns ordinary definitions and a map from generated production
    labels to build-relation cases. *)

(** Generate ordinary ASLSpec definitions from grammar declarations. *)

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

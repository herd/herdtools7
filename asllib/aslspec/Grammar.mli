(** Generate ordinary ASLSpec definitions from grammar declarations. *)

val nonterminal_name : string -> string
(** [nonterminal_name id] returns the source name for a generated nonterminal
    type, for example ["value"] for [Spec_Nonterminal_value]. Raises
    [Invalid_argument] if [id] does not start with [Spec_Nonterminal_]. *)

val token_name_opt : string -> string option
(** [token_name_opt id] returns the source name for a generated token type, for
    example [Some "INT_LIT"] for [Spec_Token_Type_INT_LIT], or [None] otherwise.
*)

val lower : AST.source -> AST.t
(** [lower ast] replaces grammar declarations with ordinary ASLSpec definitions.
*)

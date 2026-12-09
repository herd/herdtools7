{
open SpecParser (* The type token is defined in SpecParser.mli *)

exception Error of string

(** [check_reserved_identifier lexbuf id] raises [AST.SpecError] at the lexeme's
    location if [id] starts with [AST.reserved_prefix]. *)
let check_reserved_identifier lexbuf id =
  let prefix = AST.reserved_prefix in
  if String.starts_with ~prefix id then
    let loc =
      {
        AST.start_pos = Lexing.lexeme_start_p lexbuf;
        end_pos = Lexing.lexeme_end_p lexbuf;
      }
    in
    Error.reserved_identifier loc ~prefix id

let count_new_lines str =
  let count = ref 0 in
  String.iter (fun c -> if c = '\n' then incr count) str;
  !count
}

let identifier = ['a'-'z' 'A'-'Z' '_' ] ['a'-'z' 'A'-'Z' '0'-'9' '_' '\'']*
let latex_macro = ['\\'] ['a'-'z' 'A'-'Z']+

rule token = parse
    (* Whitespace and Comments *)
    | '\n'                     { Lexing.new_line lexbuf; token lexbuf}
    | "\r\n"                   { Lexing.new_line lexbuf; token lexbuf}
    | [' ''\t''\r']+           { token lexbuf }
    | "//" [^'\n']*            { token lexbuf }
    | "/*"                     { c_comments lexbuf }

    (* Strings *)
    | '"' ([^'"']* as s) '"'   {  (* Count the number of newline characters in the string.
                                     This doesn't account for escape sequences (TODO). *)
                                  let new_lines =  count_new_lines s in
                                  for _i = 0 to (new_lines - 1) do
                                    Lexing.new_line lexbuf
                                  done;
                                  STRING(s)
                               }

    (* Keywords *)
    | "ast"                 { AST }
    | "case"                { CASE }
    | "cond"                { COND }
    | "constant"            { CONSTANT }
    | "constants_set"       { CONSTANTS_SET }
    | "function"            { FUNCTION }
    | "grammar"             { GRAMMAR }
    | "if"                  { IF }
    | "in"                  { IN }
    | "INDEX"               { INDEX }
    | "let"                 { LET }
    | "else"                { ELSE }
    | "list0"               { LIST0 }
    | "list1"               { LIST1 }
    | "not_in"              { NOT_IN }
    | "option"              { OPTION }
    | "operator"            { OPERATOR }
    | "fun"                 { FUN }
    | "partial"             { PARTIAL }
    | "powerset"            { POWERSET }
    | "powerset_finite"     { POWERSET_FINITE }
    | "relation"            { RELATION }
    | "render"              { RENDER }
    | "rule"                { RULE }
    | "semantics"           { SEMANTICS }
    | "then"                { THEN }
    | "typedef"             { TYPEDEF }
    | "typing"              { TYPING }
    | "variadic"            { VARIADIC }
    (* attributes *)
    | "@associative"         { ASSOCIATIVE }
    | "@case"                { AT_CASE }
    | "@custom"              { CUSTOM }
    | "@math_macro"          { MATH_MACRO }
    | "@math_layout"         { MATH_LAYOUT }
    | "@application"         { PROSE_APPLICATION }
    | "@description"         { PROSE_DESCRIPTION }
    | "@transition"          { PROSE_TRANSITION }
    | "@short_circuit_macro" { SHORT_CIRCUIT_MACRO }
    | "@typecast"            { TYPECAST }
    | "@no_lhs_hypertargets" { NO_LHS_HYPERTARGETS }

    (* Grammar declarations and Menhir-style inline definitions/bindings. *)
    | "%token"              { PERCENT_TOKEN }
    | "=="                  { EQ_EQ }
    | '~'                   { TILDE }

    (* Punctuation and operators *)
    | '.'            { DOT }
    | ','            { COMMA }
    | ':'            { COLON }
    | ';'            { SEMI }
    | '|'            { VDASH }
    | '('            { LPAR }
    | ')'            { RPAR }
    | '['            { LBRACKET }
    | "[["           { LLBRACKET }
    | ']'            { RBRACKET }
    | "]]"           { RRBRACKET }
    | '{'            { LBRACE }
    | '}'            { RBRACE }
    | '-'            { MINUS }
    | "->"           { ARROW }
    | "--"           { MINUS_MINUS }
    (* Operator tokens *)
    | ":="           { COLON_EQ }
    | "=:"           { EQ_COLON }
    | '='            { EQ }
    | '+'            { PLUS }
    | '*'            { TIMES }
    | '/'            { DIVIDE }
    | '^'            { EXPONENT }
    | "&&"           { AND }
    | "||"           { OR }
    | "<=>"          { IFF }
    | "<="           { LE }
    | "<"            { LT }
    | ">="           { GE }
    | ">"            { GT }
    | "!="           { NEQ }

    | identifier as lxm {
        check_reserved_identifier lexbuf lxm;
        IDENTIFIER(lxm)
      }
    | latex_macro as lxm { LATEX_MACRO(lxm) }

    | eof            { EOF }
    | _ {
      let lxm = Lexing.lexeme lexbuf in
      let msg = Format.sprintf "unrecognized token %s" lxm in raise (Error msg) }

(* C-style comments *)
and c_comments = parse
  | "*/"          { token      lexbuf }
  | '*'           { c_comments lexbuf }
  | '\n'          { Lexing.new_line lexbuf; c_comments lexbuf}
  | "\r\n"        { Lexing.new_line lexbuf; c_comments lexbuf}
  | [^ '*' '\n']+ { c_comments lexbuf }
  | ""            { raise (Error "unterminated string") }

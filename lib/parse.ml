(* Glues the lexer and the parser together: text in, AST out. *)

exception Syntax_error of string

(* where the token that caused the error starts, like "line 3, column 7" *)
let position (lexbuf : Lexing.lexbuf) : string =
  let start = Lexing.lexeme_start_p lexbuf in
  let line = start.pos_lnum in
  let column = start.pos_cnum - start.pos_bol + 1 in
  "line " ^ string_of_int line ^ ", column " ^ string_of_int column

(* the text of the token the parser got stuck on *)
let unexpected (lexbuf : Lexing.lexbuf) : string =
  let token = Lexing.lexeme lexbuf in
  if token = "" then "unexpected end of input" else "unexpected '" ^ token ^ "'"

let parse (source : string) : Ast.ast =
  let lexbuf = Lexing.from_string source in
  try Parser.program Lexer.token lexbuf with
  | Lexer.Lexing_error message ->
      raise (Syntax_error (position lexbuf ^ ": " ^ message))
  | Parser.Error ->
      raise (Syntax_error (position lexbuf ^ ": " ^ unexpected lexbuf))

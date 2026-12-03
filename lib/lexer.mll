(* Turns the source text into the tokens declared in parser.mly. *)

{
  open Parser

  exception Lexing_error of string
}

let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z']
let ident = (letter | '_') (letter | digit | '_')*

rule token = parse
  (* skip spaces; on \n we also count the line, to show it in errors *)
  | [' ' '\t' '\r']  { token lexbuf }
  | '\n'             { Lexing.new_line lexbuf; token lexbuf }

  (* keywords have to come before ident, otherwise "let" becomes ID "let" *)
  | "true"           { TRUE }
  | "false"          { FALSE }
  | "let"            { LET }
  | "in"             { IN }
  | "if"             { IF }
  | "then"           { THEN }
  | "else"           { ELSE }
  | "while"          { WHILE }
  | "do"             { DO }
  | "new"            { NEW }
  | "not"            { NOT }
  | "int"            { INT_TYPE }
  | "bool"           { BOOL_TYPE }
  | "unit"           { UNIT_TYPE }
  | "ref"            { REF_TYPE }

  (* ":=" is not read as ":" because ocamllex takes the longest match *)
  | ":="             { ASSIGN }
  | ":"              { COLON }
  | "!"              { BANG }
  | ";"              { SEMI }
  | "("              { LPAREN }
  | ")"              { RPAREN }
  | "{"              { LBRACE }
  | "}"              { RBRACE }

  | "||"             { OR }
  | "&&"             { AND }
  | "="              { EQ }
  | "<"              { LT }
  | ">"              { GT }
  | "+"              { PLUS }
  | "-"              { MINUS }
  | "*"              { TIMES }
  | "/"              { DIV }

  | digit+ as n      { match int_of_string_opt n with
                       | Some i -> INT i
                       | None -> raise (Lexing_error ("integer too large: " ^ n)) }
  | ident as x       { ID x }

  | eof              { EOF }
  | _ as c           { raise (Lexing_error (Printf.sprintf "unexpected character '%c'" c)) }

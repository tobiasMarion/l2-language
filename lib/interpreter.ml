(* Runs an L2 program from its text, phase by phase: parse it, infer its type
   and, only if it is well typed, evaluate it. *)

let interpret (source : string) : string =
  try
    let e = Parse.parse source in
    let t = Type_inference.infer [] e in
    let v, _ = Big_step.evaluate [] [] e in
    Big_step.string_of_value v ^ " : " ^ Type_inference.string_of_type t
  with
  | Parse.Syntax_error message -> "Syntax error: " ^ message
  | Type_inference.Type_error message -> "Type error: " ^ message
  | Big_step.Runtime_error message -> "Runtime error: " ^ message

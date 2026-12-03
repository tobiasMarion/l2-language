(* Runs a program, phase by phase: infers its type and, only if it is well
   typed, evaluates it. *)

let interpret (e : Ast.ast) : string =
  try
    let t = Type_inference.infer [] e in
    let v, _ = Big_step.evaluate [] [] e in
    Big_step.string_of_value v ^ " : " ^ Type_inference.string_of_type t
  with
  | Type_inference.Type_error message -> "Type error: " ^ message
  | Big_step.Runtime_error message -> "Runtime error: " ^ message

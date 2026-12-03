open L2
open Ast
open Interpreter

(* Type inference followed by evaluation, up to the printed result. *)
let test_interpreter () =
  assert (interpret (Binop (Sum, Num 5, Num 3)) = "8 : int");
  assert (interpret (New (Num 10)) = "<location 0> : ref int");
  let assignment =
    Let ("x", TRef TInt, New (Num 5), Seq (Asg ("x", Num 10), Deref (Id "x")))
  in
  assert (interpret assignment = "10 : int");
  assert (
    interpret (Binop (Sum, Num 1, Bool true))
    = "Type error: the right operand of + must have type int, but has type bool");
  assert (
    interpret (Binop (Div, Num 6, Num 0)) = "Runtime error: division by zero")

let () =
  Test_type_inference.run ();
  Test_big_step.run ();
  test_interpreter ()

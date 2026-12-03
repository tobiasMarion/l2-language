open L2
open Ast
open Type_inference

(* The type of a closed program: the context starts empty. *)
let type_of (e : ast) : tp = infer [] e

(* The message of the type error [e] raises, or "no type error". *)
let message (e : ast) : string =
  match infer [] e with
  | _ -> "no type error"
  | exception Type_error message -> message

let fails (e : ast) : bool = message e <> "no type error"

let test_constants () =
  assert (type_of (Num 1) = TInt);
  assert (type_of (Bool true) = TBool);
  assert (type_of Unit = TUnit)

let test_variables () =
  assert (infer [ ("x", TInt) ] (Id "x") = TInt);
  assert (message (Id "x") = "undeclared variable x")

let test_locations () =
  assert (message (Loc 0) = "a memory location cannot appear in a program")

let test_not () =
  assert (type_of (Not (Bool true)) = TBool);
  assert (
    message (Not (Num 1))
    = "the operand of not must have type bool, but has type int")

let test_binop () =
  assert (type_of (Binop (Sum, Num 1, Num 2)) = TInt);
  assert (type_of (Binop (Lt, Num 1, Num 2)) = TBool);
  assert (type_of (Binop (And, Bool true, Bool false)) = TBool);
  assert (
    message (Binop (Sum, Bool true, Num 1))
    = "the left operand of + must have type int, but has type bool");
  assert (
    message (Binop (Sum, Num 1, Bool true))
    = "the right operand of + must have type int, but has type bool");
  assert (fails (Binop (Or, Num 1, Bool true)));
  (* = only compares integers. *)
  assert (fails (Binop (Eq, Bool true, Bool true)))

let test_let () =
  assert (type_of (Let ("x", TInt, Num 1, Binop (Sum, Id "x", Num 1))) = TInt);
  assert (
    message (Let ("x", TInt, Bool true, Id "x"))
    = "the value bound to x must have type int, but has type bool");
  (* The inner x shadows the outer one. *)
  assert (
    type_of (Let ("x", TInt, Num 1, Let ("x", TBool, Bool true, Id "x")))
    = TBool);
  (* x only exists inside the body of its let. *)
  assert (fails (Binop (Sum, Let ("x", TInt, Num 1, Id "x"), Id "x")))

let test_if () =
  assert (type_of (If (Bool true, Num 1, Num 2)) = TInt);
  assert (
    message (If (Num 1, Num 1, Num 2))
    = "the condition of if must have type bool, but has type int");
  assert (
    message (If (Bool true, Num 1, Bool false))
    = "the else branch of if must have type int, but has type bool")

let test_references () =
  assert (type_of (New (Num 1)) = TRef TInt);
  assert (type_of (New (New (Bool true))) = TRef (TRef TBool));
  assert (type_of (Deref (New (Num 1))) = TInt);
  assert (
    message (Deref (Num 1))
    = "the operand of ! must be a reference, but has type int")

let test_assignment () =
  assert (type_of (Let ("x", TRef TInt, New (Num 1), Asg ("x", Num 2))) = TUnit);
  assert (
    message (Let ("x", TRef TInt, New (Num 1), Asg ("x", Bool true)))
    = "the value assigned to x must have type int, but has type bool");
  assert (
    message (Let ("n", TInt, Num 1, Asg ("n", Num 2)))
    = "the variable n must be a reference, but has type int");
  assert (message (Asg ("y", Num 2)) = "undeclared variable y")

let test_sequence () =
  assert (type_of (Seq (Unit, Num 1)) = TInt);
  assert (
    message (Seq (Num 1, Num 2))
    = "the first expression of a sequence must have type unit, but has type int")

let test_while () =
  assert (type_of (Whi (Bool false, Unit)) = TUnit);
  assert (
    message (Whi (Num 1, Unit))
    = "the condition of while must have type bool, but has type int");
  assert (
    message (Whi (Bool false, Num 1))
    = "the body of while must have type unit, but has type int")

let test_string_of_type () =
  assert (string_of_type (TRef (TRef TInt)) = "ref ref int")

let run () =
  test_constants ();
  test_variables ();
  test_locations ();
  test_not ();
  test_binop ();
  test_let ();
  test_if ();
  test_references ();
  test_assignment ();
  test_sequence ();
  test_while ();
  test_string_of_type ()

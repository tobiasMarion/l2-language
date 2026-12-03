open L2
open Ast
open Big_step

(* Value and final store of a closed program: empty environment and store. *)
let run_program (e : ast) : value * store = evaluate [] [] e
let value_of (e : ast) : value = fst (run_program e)

(* The message of the runtime error [e] raises, or "no runtime error". *)
let message (e : ast) : string =
  match run_program e with
  | _ -> "no runtime error"
  | exception Runtime_error message -> message

let test_constants () =
  assert (run_program (Num 1) = (VNum 1, []));
  assert (run_program (Bool true) = (VBool true, []));
  assert (run_program Unit = (VUnit, []))

let test_operators () =
  assert (value_of (Binop (Sum, Num 2, Num 3)) = VNum 5);
  assert (value_of (Binop (Sub, Num 2, Num 3)) = VNum (-1));
  assert (value_of (Binop (Mul, Num 2, Num 3)) = VNum 6);
  assert (value_of (Binop (Div, Num 7, Num 2)) = VNum 3);
  assert (value_of (Binop (Eq, Num 2, Num 2)) = VBool true);
  assert (value_of (Binop (Lt, Num 2, Num 3)) = VBool true);
  assert (value_of (Binop (Gt, Num 2, Num 3)) = VBool false);
  assert (value_of (Binop (And, Bool true, Bool false)) = VBool false);
  assert (value_of (Binop (Or, Bool true, Bool false)) = VBool true);
  assert (value_of (Not (Bool true)) = VBool false);
  (* The left operand runs first: its store reaches the right operand. *)
  assert (
    run_program (Binop (Eq, Deref (New (Num 1)), Deref (New (Num 2))))
    = (VBool false, [ (1, VNum 2); (0, VNum 1) ]))

let test_if () =
  assert (value_of (If (Bool true, Num 1, Num 2)) = VNum 1);
  assert (value_of (If (Bool false, Num 1, Num 2)) = VNum 2);
  (* Only the chosen branch runs. *)
  assert (value_of (If (Bool true, Num 1, Binop (Div, Num 1, Num 0))) = VNum 1)

let test_let () =
  assert (value_of (Let ("x", TInt, Num 1, Binop (Sum, Id "x", Num 1))) = VNum 2);
  (* The inner x shadows the outer one. *)
  assert (
    value_of (Let ("x", TInt, Num 1, Let ("x", TBool, Bool true, Id "x")))
    = VBool true)

let test_references () =
  assert (run_program (New (Num 10)) = (VLoc 0, [ (0, VNum 10) ]));
  (* Nested new: the inner location is created first. *)
  assert (
    run_program (New (New (Bool true)))
    = (VLoc 1, [ (1, VLoc 0); (0, VBool true) ]));
  assert (value_of (Deref (New (Num 5))) = VNum 5)

let test_assignment () =
  (* let x : ref int = new 5 in x := 10; !x *)
  let program =
    Let ("x", TRef TInt, New (Num 5), Seq (Asg ("x", Num 10), Deref (Id "x")))
  in
  assert (run_program program = (VNum 10, [ (0, VNum 10) ]))

let test_sequence () = assert (value_of (Seq (Unit, Num 1)) = VNum 1)

let test_while () =
  (* let x : ref int = new 0 in while !x < 3 do x := !x + 1 *)
  let loop =
    Let
      ( "x",
        TRef TInt,
        New (Num 0),
        Whi
          ( Binop (Lt, Deref (Id "x"), Num 3),
            Asg ("x", Binop (Sum, Deref (Id "x"), Num 1)) ) )
  in
  assert (run_program loop = (VUnit, [ (0, VNum 3) ]));
  (* A loop whose condition starts false leaves the store untouched. *)
  assert (
    run_program
      (Let ("x", TRef TInt, New (Num 5), Whi (Bool false, Asg ("x", Num 0))))
    = (VUnit, [ (0, VNum 5) ]))

let test_division_by_zero () =
  let zero = Binop (Div, Num 1, Num 0) in
  assert (message zero = "division by zero");
  assert (message (Let ("x", TInt, zero, Id "x")) = "division by zero");
  assert (message (If (Bool true, zero, Num 1)) = "division by zero");
  (* let x : ref int = new 0 in while true do x := 1 / !x *)
  assert (
    message
      (Let
         ( "x",
           TRef TInt,
           New (Num 0),
           Whi (Bool true, Asg ("x", Binop (Div, Num 1, Deref (Id "x")))) ))
    = "division by zero")

let test_string_of_value () =
  assert (string_of_value (VNum (-3)) = "-3");
  assert (string_of_value (VBool true) = "true");
  assert (string_of_value VUnit = "()");
  assert (string_of_value (VLoc 2) = "<location 2>")

let run () =
  test_constants ();
  test_operators ();
  test_if ();
  test_let ();
  test_references ();
  test_assignment ();
  test_sequence ();
  test_while ();
  test_division_by_zero ();
  test_string_of_value ()

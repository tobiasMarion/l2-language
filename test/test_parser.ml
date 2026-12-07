open L2
open Ast
open Parse

(* The message of the syntax error [source] raises, or "no syntax error". *)
let syntax_error_message (source : string) : string =
  match parse source with
  | _ -> "no syntax error"
  | exception Syntax_error message -> message

let test_atoms () =
  assert (parse "42" = Num 42);
  assert (parse "true" = Bool true);
  assert (parse "false" = Bool false);
  assert (parse "x" = Id "x");
  assert (parse "()" = Unit);
  assert (parse "( )" = Unit);
  assert (parse "(7)" = Num 7)

let test_precedence () =
  assert (parse "1 + 2 * 3" = Binop (Sum, Num 1, Binop (Mul, Num 2, Num 3)));
  assert (parse "(1 + 2) * 3" = Binop (Mul, Binop (Sum, Num 1, Num 2), Num 3));
  assert (parse "1 + 2 < 4" = Binop (Lt, Binop (Sum, Num 1, Num 2), Num 4));
  assert (
    parse "true || false && true"
    = Binop (Or, Bool true, Binop (And, Bool false, Bool true)));
  assert (parse "not true && false" = Binop (And, Not (Bool true), Bool false));
  assert (parse "not 1 < 2" = Not (Binop (Lt, Num 1, Num 2)));
  assert (
    parse "true && not x = y"
    = Binop (And, Bool true, Not (Binop (Eq, Id "x", Id "y"))));
  assert (parse "not not true" = Not (Not (Bool true)));
  assert (parse "!x + 1" = Binop (Sum, Deref (Id "x"), Num 1));
  assert (parse "new 1 + 2" = New (Binop (Sum, Num 1, Num 2)));
  assert (parse "x := new 1 < 2" = Asg ("x", New (Binop (Lt, Num 1, Num 2))));
  assert (
    parse "new !x + 1; y"
    = Seq (New (Binop (Sum, Deref (Id "x"), Num 1)), Id "y"));
  assert (parse "!(new 1)" = Deref (New (Num 1)));
  assert (parse "-1" = Num (-1));
  assert (parse "1 - -1" = Binop (Sub, Num 1, Num (-1)));
  assert (parse "2 * -3" = Binop (Mul, Num 2, Num (-3)));
  assert (parse "x := !x + 1" = Asg ("x", Binop (Sum, Deref (Id "x"), Num 1)))

let test_associativity () =
  assert (parse "8 - 4 - 2" = Binop (Sub, Binop (Sub, Num 8, Num 4), Num 2));
  assert (parse "8 / 4 / 2" = Binop (Div, Binop (Div, Num 8, Num 4), Num 2));
  assert (parse "x; y; z" = Seq (Id "x", Seq (Id "y", Id "z")));
  assert (parse "x := y := 1" = Asg ("x", Asg ("y", Num 1)));
  assert (parse "x := y := 1; z" = Seq (Asg ("x", Asg ("y", Num 1)), Id "z"));
  assert (parse "!!r" = Deref (Deref (Id "r")))

let test_constructs () =
  assert (parse "let x : int = 1 in { x }" = Let ("x", TInt, Num 1, Id "x"));
  assert (
    parse "let r : ref ref bool = new new true in { !!r }"
    = Let ("r", TRef (TRef TBool), New (New (Bool true)), Deref (Deref (Id "r"))));
  assert (parse "if true then { 1 } else { 2 }" = If (Bool true, Num 1, Num 2));
  assert (parse "while x < 3 do { () }" = Whi (Binop (Lt, Id "x", Num 3), Unit));
  assert (parse "while false do { () }; 5" = Seq (Whi (Bool false, Unit), Num 5))

let test_syntax_errors () =
  assert (syntax_error_message "" = "line 1, column 1: unexpected end of input");
  assert (
    syntax_error_message "1 +" = "line 1, column 4: unexpected end of input");
  assert (syntax_error_message "1 < 2 < 3" = "line 1, column 7: unexpected '<'");
  assert (
    syntax_error_message "let x = 1 in { x }"
    = "line 1, column 7: unexpected '='");
  assert (
    syntax_error_message "if true then 1 else 2"
    = "line 1, column 14: unexpected '1'");
  assert (syntax_error_message "1 := 2" = "line 1, column 3: unexpected ':='");
  assert (
    syntax_error_message "x @ y" = "line 1, column 3: unexpected character '@'");
  assert (
    syntax_error_message "let x : int = 1 in {\n  x +\n}"
    = "line 3, column 1: unexpected '}'")

let run () =
  test_atoms ();
  test_precedence ();
  test_associativity ();
  test_constructs ();
  test_syntax_errors ()

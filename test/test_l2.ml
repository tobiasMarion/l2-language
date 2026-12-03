open L2
open Interpreter

let read_file (path : string) : string =
  In_channel.with_open_text path In_channel.input_all

(* The whole pipeline, from the program's text to the printed result. *)
let test_interpreter () =
  assert (interpret "5 + 3" = "8 : int");
  assert (interpret "new 10" = "<location 0> : ref int");
  assert (interpret "let x : ref int = new 5 in { x := 10; !x }" = "10 : int");
  assert (
    interpret "1 +" = "Syntax error: line 1, column 4: unexpected end of input");
  assert (
    interpret "1 + true"
    = "Type error: the right operand of + must have type int, but has type bool");
  assert (interpret "6 / 0" = "Runtime error: division by zero")

(* Each example gives the result listed in examples/README.md. *)
let test_examples () =
  let example name = interpret (read_file ("../examples/" ^ name ^ ".l2")) in
  assert (example "max" = "7 : int");
  assert (example "aliasing" = "42 : int");
  assert (example "factorial" = "120 : int")

let () =
  Test_parser.run ();
  Test_type_inference.run ();
  Test_big_step.run ();
  test_interpreter ();
  test_examples ()

(* Command line entry point: reads an L2 program and prints its result.

   dune exec l2 -- program.l2   reads the program from the file
   dune exec l2 < program.l2    reads it from standard input *)

let read_source () : string =
  match Sys.argv with
  | [| _ |] -> In_channel.input_all stdin
  | [| _; path |] -> In_channel.with_open_text path In_channel.input_all
  | _ ->
      prerr_endline "usage: l2 [file.l2]";
      exit 2

let () =
  match read_source () with
  | source -> print_endline (L2.Interpreter.interpret source)
  | exception Sys_error message ->
      prerr_endline message;
      exit 2

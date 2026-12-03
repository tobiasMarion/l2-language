(* Type inference for L2, following the typing rules of the assignment:
   Γ ⊢ e : T. *)

open Ast

exception Type_error of string

(* Typing context Γ: the type of each variable in scope. *)
type context = (string * tp) list

let rec string_of_type (t : tp) : string =
  match t with
  | TInt -> "int"
  | TBool -> "bool"
  | TUnit -> "unit"
  | TRef t -> "ref " ^ string_of_type t

let string_of_bop (op : bop) : string =
  match op with
  | Sum -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Eq -> "="
  | Lt -> "<"
  | Gt -> ">"
  | And -> "&&"
  | Or -> "||"

(* Fails unless [actual] is [expected]. [what] names the checked expression,
   e.g. "the condition of if". *)
let expect (expected : tp) (actual : tp) (what : string) : unit =
  if actual <> expected then
    raise
      (Type_error
         (what ^ " must have type " ^ string_of_type expected
        ^ ", but has type " ^ string_of_type actual))

(* The type both operands must have, and the type of the result. *)
let operator_type (op : bop) : tp * tp =
  match op with
  | Sum | Sub | Mul | Div -> (TInt, TInt)
  | Eq | Lt | Gt -> (TInt, TBool)
  | And | Or -> (TBool, TBool)

let rec infer (context : context) (e : ast) : tp =
  match e with
  (* T-int, T-bool, T-unit *)
  | Num _ -> TInt
  | Bool _ -> TBool
  | Unit -> TUnit
  (* T-var *)
  | Id x -> (
      match List.assoc_opt x context with
      | Some t -> t
      | None -> raise (Type_error ("undeclared variable " ^ x)))
  (* T-op+, T-op< and the other operators *)
  | Binop (op, e1, e2) ->
      let operand_type, result_type = operator_type op in
      let symbol = string_of_bop op in
      expect operand_type (infer context e1) ("the left operand of " ^ symbol);
      expect operand_type (infer context e2) ("the right operand of " ^ symbol);
      result_type
  | Not e1 ->
      expect TBool (infer context e1) "the operand of not";
      TBool
  (* T-if *)
  | If (e1, e2, e3) ->
      expect TBool (infer context e1) "the condition of if";
      let t = infer context e2 in
      expect t (infer context e3) "the else branch of if";
      t
  (* T-let: e2 is typed with x added to the context *)
  | Let (x, t, e1, e2) ->
      expect t (infer context e1) ("the value bound to " ^ x);
      infer ((x, t) :: context) e2
  (* T-new *)
  | New e1 -> TRef (infer context e1)
  (* T-deref *)
  | Deref e1 -> (
      match infer context e1 with
      | TRef t -> t
      | t ->
          raise
            (Type_error
               ("the operand of ! must be a reference, but has type "
              ^ string_of_type t)))
  (* T-atr *)
  | Asg (x, e1) -> (
      match infer context (Id x) with
      | TRef t ->
          expect t (infer context e1) ("the value assigned to " ^ x);
          TUnit
      | t ->
          raise
            (Type_error
               ("the variable " ^ x ^ " must be a reference, but has type "
              ^ string_of_type t)))
  (* T-seq *)
  | Seq (e1, e2) ->
      expect TUnit (infer context e1) "the first expression of a sequence";
      infer context e2
  (* T-while *)
  | Whi (e1, e2) ->
      expect TBool (infer context e1) "the condition of while";
      expect TUnit (infer context e2) "the body of while";
      TUnit
  (* Locations only appear while a program runs, never in its source text, so
     the assignment has no typing rule for them. *)
  | Loc _ -> raise (Type_error "a memory location cannot appear in a program")

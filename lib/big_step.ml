(* Big-step evaluator for L2: e, σ ⇓ v, σ′.

   The rules of the assignment substitute the value of x into the body of a
   let ({v/x} e2). Here, instead, we keep the value of each variable in an
   environment and look it up when we find x. The result is the same. *)

open Ast

type value = VNum of int | VBool of bool | VUnit | VLoc of int

(* Environment: the value of each variable in scope. *)
type environment = (string * value) list

(* Store σ: the value held by each memory location. *)
type store = (int * value) list

exception Runtime_error of string

let string_of_value (v : value) : string =
  match v with
  | VNum n -> string_of_int n
  | VBool b -> string_of_bool b
  | VUnit -> "()"
  | VLoc l -> "<location " ^ string_of_int l ^ ">"

(* The evaluator only runs programs the type inference accepted, so a value of
   the wrong kind (e.g. a number as the condition of an if) never shows up. *)
let ill_typed () = failwith "ill-typed program reached the evaluator"

let apply_operator (op : bop) (v1 : value) (v2 : value) : value =
  match (op, v1, v2) with
  | Sum, VNum n1, VNum n2 -> VNum (n1 + n2)
  | Sub, VNum n1, VNum n2 -> VNum (n1 - n2)
  | Mul, VNum n1, VNum n2 -> VNum (n1 * n2)
  | Div, VNum _, VNum 0 -> raise (Runtime_error "division by zero")
  | Div, VNum n1, VNum n2 -> VNum (n1 / n2)
  | Eq, VNum n1, VNum n2 -> VBool (n1 = n2)
  | Lt, VNum n1, VNum n2 -> VBool (n1 < n2)
  | Gt, VNum n1, VNum n2 -> VBool (n1 > n2)
  | And, VBool b1, VBool b2 -> VBool (b1 && b2)
  | Or, VBool b1, VBool b2 -> VBool (b1 || b2)
  | _ -> ill_typed ()

(* Each case evaluates its subexpressions in order, passing the store returned
   by one to the next. *)
let rec evaluate (env : environment) (store : store) (e : ast) : value * store =
  match e with
  | Num n -> (VNum n, store)
  | Bool b -> (VBool b, store)
  | Unit -> (VUnit, store)
  | Loc l -> (VLoc l, store)
  | Id x -> (List.assoc x env, store)
  | Binop (op, e1, e2) ->
      let v1, store1 = evaluate env store e1 in
      let v2, store2 = evaluate env store1 e2 in
      (apply_operator op v1 v2, store2)
  | Not e1 -> (
      match evaluate env store e1 with
      | VBool b, store1 -> (VBool (not b), store1)
      | _ -> ill_typed ())
  | If (e1, e2, e3) -> (
      match evaluate env store e1 with
      | VBool true, store1 -> evaluate env store1 e2
      | VBool false, store1 -> evaluate env store1 e3
      | _ -> ill_typed ())
  | Let (x, _, e1, e2) ->
      let v1, store1 = evaluate env store e1 in
      evaluate ((x, v1) :: env) store1 e2
  | New e1 ->
      let v1, store1 = evaluate env store e1 in
      (* locations are 0, 1, 2, ... and are never removed, so the next free
         one is the size of the store *)
      let l = List.length store1 in
      (VLoc l, (l, v1) :: store1)
  | Deref e1 -> (
      match evaluate env store e1 with
      | VLoc l, store1 -> (List.assoc l store1, store1)
      | _ -> ill_typed ())
  | Asg (x, e1) -> (
      match List.assoc x env with
      | VLoc l ->
          let v1, store1 = evaluate env store e1 in
          (* σ[l ↦ v]: drop the old value of l and add the new one *)
          (VUnit, (l, v1) :: List.remove_assoc l store1)
      | _ -> ill_typed ())
  | Seq (e1, e2) ->
      (* e1 has type unit, so only its store matters *)
      let _, store1 = evaluate env store e1 in
      evaluate env store1 e2
  | Whi (e1, e2) -> (
      match evaluate env store e1 with
      | VBool true, store1 ->
          (* run the body once, then the whole while again *)
          let _, store2 = evaluate env store1 e2 in
          evaluate env store2 e
      | VBool false, store1 -> (VUnit, store1)
      | _ -> ill_typed ())

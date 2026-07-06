(** Two operational semantics for SimPL, both from the CS3110 interpreters
    chapter:

    - {!eval_small} — the small-step {e substitution} model: repeatedly apply
      one reduction step until a value is reached.
    - {!eval_big} — the big-step {e environment} model.

    Both agree on well-typed closed programs; the test suite checks this. *)

open Ast

exception Runtime_error of string

(* ------------------------------------------------------------------ *)
(* Values                                                              *)
(* ------------------------------------------------------------------ *)

(** A value is an [Int] or [Bool] expression. *)
let is_value = function Int _ | Bool _ -> true | _ -> false

(* ------------------------------------------------------------------ *)
(* Small-step, substitution model                                     *)
(* ------------------------------------------------------------------ *)

(** [subst e v x] is [e] with value [v] substituted for free variable [x]. *)
let rec subst e v x =
  match e with
  | Int _ | Bool _ -> e
  | Var y -> if y = x then v else e
  | Binop (op, e1, e2) -> Binop (op, subst e1 v x, subst e2 v x)
  | If (e1, e2, e3) -> If (subst e1 v x, subst e2 v x, subst e3 v x)
  | Let (y, e1, e2) ->
      (* Shadowing: do not substitute in [e2] if [y] rebinds [x]. *)
      let e1' = subst e1 v x in
      if y = x then Let (y, e1', e2) else Let (y, e1', subst e2 v x)

let step_binop op v1 v2 =
  match (op, v1, v2) with
  | Add, Int a, Int b -> Int (a + b)
  | Mult, Int a, Int b -> Int (a * b)
  | Leq, Int a, Int b -> Bool (a <= b)
  | _ -> raise (Runtime_error "operator applied to non-integers")

(** One reduction step.  Raises {!Runtime_error} on a value or a stuck term. *)
let rec step = function
  | Int _ | Bool _ -> raise (Runtime_error "does not step: is a value")
  | Var _ -> raise (Runtime_error "unbound variable")
  | Binop (op, e1, e2) when is_value e1 && is_value e2 -> step_binop op e1 e2
  | Binop (op, e1, e2) when is_value e1 -> Binop (op, e1, step e2)
  | Binop (op, e1, e2) -> Binop (op, step e1, e2)
  | Let (x, e1, e2) when is_value e1 -> subst e2 e1 x
  | Let (x, e1, e2) -> Let (x, step e1, e2)
  | If (Bool true, e2, _) -> e2
  | If (Bool false, _, e3) -> e3
  | If (e1, e2, e3) -> If (step e1, e2, e3)

(** Evaluate to a value by iterating {!step}. *)
let rec eval_small e = if is_value e then e else eval_small (step e)

(* ------------------------------------------------------------------ *)
(* Big-step, environment model                                        *)
(* ------------------------------------------------------------------ *)

module Env = Map.Make (String)

type value = VInt of int | VBool of bool

let string_of_value = function
  | VInt n -> string_of_int n
  | VBool b -> string_of_bool b

let eval_big_binop op v1 v2 =
  match (op, v1, v2) with
  | Add, VInt a, VInt b -> VInt (a + b)
  | Mult, VInt a, VInt b -> VInt (a * b)
  | Leq, VInt a, VInt b -> VBool (a <= b)
  | _ -> raise (Runtime_error "operator applied to non-integers")

(** [eval_big_env env e] evaluates [e] under environment [env]. *)
let rec eval_big_env env = function
  | Int n -> VInt n
  | Bool b -> VBool b
  | Var x -> (
      match Env.find_opt x env with
      | Some v -> v
      | None -> raise (Runtime_error ("unbound variable " ^ x)))
  | Binop (op, e1, e2) ->
      eval_big_binop op (eval_big_env env e1) (eval_big_env env e2)
  | Let (x, e1, e2) ->
      let v1 = eval_big_env env e1 in
      eval_big_env (Env.add x v1 env) e2
  | If (e1, e2, e3) -> (
      match eval_big_env env e1 with
      | VBool true -> eval_big_env env e2
      | VBool false -> eval_big_env env e3
      | VInt _ -> raise (Runtime_error "if guard is not a bool"))

let eval_big e = eval_big_env Env.empty e

(* ------------------------------------------------------------------ *)
(* Full pipeline: parse -> typecheck -> evaluate                       *)
(* ------------------------------------------------------------------ *)

(** Convert a small-step result value to the big-step [value] type. *)
let value_of_expr = function
  | Int n -> VInt n
  | Bool b -> VBool b
  | e -> raise (Runtime_error ("not a value: " ^ string_of_expr e))

(** Lex, parse, type check, then evaluate a source string with the big-step
    semantics.  Returns the resulting value as a string. *)
let interpret (s : string) : string =
  let e = Parser.parse_string s in
  let _ = Typecheck.typecheck e in
  string_of_value (eval_big e)

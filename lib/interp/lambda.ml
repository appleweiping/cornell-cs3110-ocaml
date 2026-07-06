(** A "Core OCaml" evaluator: the lambda calculus extended with integers,
    arithmetic, [let], [if] and {e recursive} functions, evaluated in the
    big-step environment model with closures.  This mirrors the Core-OCaml
    material of the CS3110 interpreters chapter (closures, lexical scope,
    [let rec]).

    Because functions capture their defining environment, evaluation uses
    {e lexical} (static) scope; the test suite pins down a shadowing example
    that distinguishes lexical from dynamic scope. *)

type expr =
  | Int of int
  | Var of string
  | Add of expr * expr
  | Mul of expr * expr
  | Leq of expr * expr
  | If of expr * expr * expr
  | Let of string * expr * expr
  | Fun of string * expr                 (* fun x -> e *)
  | App of expr * expr                   (* e1 e2 *)
  | LetRec of string * string * expr * expr  (* let rec f x = e1 in e2 *)

exception Runtime_error of string

module Env = Map.Make (String)

(* A value is an integer or a closure capturing its defining environment. *)
type value =
  | VInt of int
  | VClosure of string * expr * env
  | VRecClosure of string * string * expr * env

and env = value Env.t

let string_of_value = function
  | VInt n -> string_of_int n
  | VClosure _ | VRecClosure _ -> "<fun>"

let as_int = function
  | VInt n -> n
  | _ -> raise (Runtime_error "expected an integer")

let rec eval (env : env) (e : expr) : value =
  match e with
  | Int n -> VInt n
  | Var x -> (
      match Env.find_opt x env with
      | Some v -> v
      | None -> raise (Runtime_error ("unbound variable " ^ x)))
  | Add (a, b) -> VInt (as_int (eval env a) + as_int (eval env b))
  | Mul (a, b) -> VInt (as_int (eval env a) * as_int (eval env b))
  | Leq (a, b) -> VInt (if as_int (eval env a) <= as_int (eval env b) then 1 else 0)
  | If (c, t, e') -> if as_int (eval env c) <> 0 then eval env t else eval env e'
  | Let (x, e1, e2) -> eval (Env.add x (eval env e1) env) e2
  | Fun (x, body) -> VClosure (x, body, env)  (* captures [env]: lexical scope *)
  | App (f, arg) -> (
      let fv = eval env f in
      let av = eval env arg in
      match fv with
      | VClosure (x, body, defenv) -> eval (Env.add x av defenv) body
      | VRecClosure (fname, x, body, defenv) as self ->
          (* Bind both the parameter and the function's own name so the body
             can recurse. *)
          let env' = Env.add fname self (Env.add x av defenv) in
          eval env' body
      | VInt _ -> raise (Runtime_error "cannot apply a non-function"))
  | LetRec (f, x, e1, e2) ->
      let closure = VRecClosure (f, x, e1, env) in
      eval (Env.add f closure env) e2

let run e = eval Env.empty e

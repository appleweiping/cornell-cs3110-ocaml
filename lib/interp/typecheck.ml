(** A static type checker for SimPL, implementing the typing judgement
    [ctx |- e : t] from the CS3110 interpreters chapter (exercise "infer").
    Types are either [int] or [bool]. *)

open Ast

type typ = TInt | TBool

exception Type_error of string

let string_of_typ = function TInt -> "int" | TBool -> "bool"

(* A typing context maps variable names to types. *)
module Ctx = Map.Make (String)

type ctx = typ Ctx.t

let empty_ctx = Ctx.empty

(** [typeof ctx e] is the type of [e] in context [ctx].  Raises {!Type_error}
    if [e] is ill-typed. *)
let rec typeof (ctx : ctx) (e : expr) : typ =
  match e with
  | Int _ -> TInt
  | Bool _ -> TBool
  | Var x -> (
      match Ctx.find_opt x ctx with
      | Some t -> t
      | None -> raise (Type_error ("unbound variable " ^ x)))
  | Binop (op, e1, e2) -> typeof_binop ctx op e1 e2
  | Let (x, e1, e2) ->
      let t1 = typeof ctx e1 in
      typeof (Ctx.add x t1 ctx) e2
  | If (e1, e2, e3) ->
      if typeof ctx e1 <> TBool then
        raise (Type_error "if guard must be bool");
      let t2 = typeof ctx e2 and t3 = typeof ctx e3 in
      if t2 <> t3 then raise (Type_error "if branches must match");
      t2

and typeof_binop ctx op e1 e2 =
  let t1 = typeof ctx e1 and t2 = typeof ctx e2 in
  match (op, t1, t2) with
  | Add, TInt, TInt -> TInt
  | Mult, TInt, TInt -> TInt
  | Leq, TInt, TInt -> TBool
  | _ ->
      raise
        (Type_error
           (Printf.sprintf "operator %s expects int operands"
              (string_of_bop op)))

(** [typecheck e] returns the type of a closed [e], raising on any error. *)
let typecheck e = typeof empty_ctx e

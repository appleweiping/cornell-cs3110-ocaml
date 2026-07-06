(** Abstract syntax for SimPL, the small imperative-ish language built in the
    CS3110 interpreters chapter, extended with Booleans, comparison, [if] and
    [let].  The concrete syntax handled by {!Lexer} and {!Parser} is:

    {v
      e ::= n | true | false
          | e + e | e * e | e <= e
          | if e then e else e
          | let x = e in e
          | x
    v} *)

type bop = Add | Mult | Leq

type expr =
  | Int of int
  | Bool of bool
  | Var of string
  | Binop of bop * expr * expr
  | Let of string * expr * expr
  | If of expr * expr * expr

let string_of_bop = function Add -> "+" | Mult -> "*" | Leq -> "<="

(** A fully-parenthesised rendering of an expression, handy for debugging and
    for testing the parser round-trip. *)
let rec string_of_expr = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | Var x -> x
  | Binop (op, e1, e2) ->
      Printf.sprintf "(%s %s %s)" (string_of_expr e1) (string_of_bop op)
        (string_of_expr e2)
  | Let (x, e1, e2) ->
      Printf.sprintf "(let %s = %s in %s)" x (string_of_expr e1)
        (string_of_expr e2)
  | If (e1, e2, e3) ->
      Printf.sprintf "(if %s then %s else %s)" (string_of_expr e1)
        (string_of_expr e2) (string_of_expr e3)

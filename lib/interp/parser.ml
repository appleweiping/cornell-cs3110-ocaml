(** A recursive-descent parser for SimPL, encoding the precedence and
    associativity the CS3110 chapter specifies with menhir:

    - [<=] is lowest precedence, non-associative;
    - [+] binds tighter than [<=];
    - [*] binds tightest;
    - [let ... in ...] and [if ... then ... else ...] span as far to the right
      as possible.

    Grammar (roughly), from lowest to highest precedence:
    {v
      expr    := LET ID = expr IN expr
               | IF expr THEN expr ELSE expr
               | cmp
      cmp     := add ('<=' add)?
      add     := mul ('+' mul)star
      mul     := atom ('*' atom)star
      atom    := INT | TRUE | FALSE | ID | '(' expr ')'
    v} *)

open Ast
open Lexer

exception Parse_error of string

type state = { toks : token array; mutable pos : int }

let peek st = st.toks.(st.pos)
let advance st = st.pos <- st.pos + 1

let expect st t =
  if peek st = t then advance st
  else
    raise
      (Parse_error
         (Printf.sprintf "expected %s but found %s" (string_of_token t)
            (string_of_token (peek st))))

let rec parse_expr st =
  match peek st with
  | LET ->
      advance st;
      let x =
        match peek st with
        | ID x -> advance st; x
        | t -> raise (Parse_error ("expected identifier after 'let', got " ^ string_of_token t))
      in
      expect st EQUALS;
      let e1 = parse_expr st in
      expect st IN;
      let e2 = parse_expr st in
      Let (x, e1, e2)
  | IF ->
      advance st;
      let e1 = parse_expr st in
      expect st THEN;
      let e2 = parse_expr st in
      expect st ELSE;
      let e3 = parse_expr st in
      If (e1, e2, e3)
  | _ -> parse_cmp st

and parse_cmp st =
  let left = parse_add st in
  match peek st with
  | LEQ ->
      advance st;
      let right = parse_add st in
      Binop (Leq, left, right)
  | _ -> left

and parse_add st =
  let rec loop left =
    match peek st with
    | PLUS ->
        advance st;
        loop (Binop (Add, left, parse_mul st))
    | _ -> left
  in
  loop (parse_mul st)

and parse_mul st =
  let rec loop left =
    match peek st with
    | TIMES ->
        advance st;
        loop (Binop (Mult, left, parse_atom st))
    | _ -> left
  in
  loop (parse_atom st)

and parse_atom st =
  match peek st with
  | INT n -> advance st; Int n
  | TRUE -> advance st; Bool true
  | FALSE -> advance st; Bool false
  | ID x -> advance st; Var x
  | LPAREN ->
      advance st;
      let e = parse_expr st in
      expect st RPAREN;
      e
  | t -> raise (Parse_error ("unexpected token " ^ string_of_token t))

(** Parse a full program (a single expression) from a token list. *)
let parse (toks : token list) : expr =
  let st = { toks = Array.of_list toks; pos = 0 } in
  let e = parse_expr st in
  expect st EOF;
  e

(** Lex and parse a source string. *)
let parse_string (s : string) : expr = parse (Lexer.tokenize s)

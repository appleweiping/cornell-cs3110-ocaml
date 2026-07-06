(** A hand-written lexer for SimPL.  Turns a source string into a list of
    {!token}s.  Written by hand (rather than with ocamllex) so the whole
    interpreter builds with only the OCaml stdlib. *)

type token =
  | INT of int
  | TRUE
  | FALSE
  | PLUS
  | TIMES
  | LEQ
  | LPAREN
  | RPAREN
  | LET
  | EQUALS
  | IN
  | IF
  | THEN
  | ELSE
  | ID of string
  | EOF

exception Lex_error of string

let string_of_token = function
  | INT n -> "INT " ^ string_of_int n
  | TRUE -> "TRUE"
  | FALSE -> "FALSE"
  | PLUS -> "PLUS"
  | TIMES -> "TIMES"
  | LEQ -> "LEQ"
  | LPAREN -> "LPAREN"
  | RPAREN -> "RPAREN"
  | LET -> "LET"
  | EQUALS -> "EQUALS"
  | IN -> "IN"
  | IF -> "IF"
  | THEN -> "THEN"
  | ELSE -> "ELSE"
  | ID s -> "ID " ^ s
  | EOF -> "EOF"

let is_digit c = c >= '0' && c <= '9'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
let is_alnum c = is_alpha c || is_digit c || c = '_'

let keyword = function
  | "let" -> LET
  | "in" -> IN
  | "if" -> IF
  | "then" -> THEN
  | "else" -> ELSE
  | "true" -> TRUE
  | "false" -> FALSE
  | s -> ID s

(** Tokenise [s].  Raises {!Lex_error} on an unrecognised character. *)
let tokenize (s : string) : token list =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev (EOF :: acc)
    else
      let c = s.[i] in
      if c = ' ' || c = '\t' || c = '\n' || c = '\r' then go (i + 1) acc
      else if c = '(' then go (i + 1) (LPAREN :: acc)
      else if c = ')' then go (i + 1) (RPAREN :: acc)
      else if c = '+' then go (i + 1) (PLUS :: acc)
      else if c = '*' then go (i + 1) (TIMES :: acc)
      else if c = '=' then go (i + 1) (EQUALS :: acc)
      else if c = '<' then
        if i + 1 < n && s.[i + 1] = '=' then go (i + 2) (LEQ :: acc)
        else raise (Lex_error "expected '=' after '<'")
      else if is_digit c then
        let j = ref i in
        while !j < n && is_digit s.[!j] do
          incr j
        done;
        let num = int_of_string (String.sub s i (!j - i)) in
        go !j (INT num :: acc)
      else if is_alpha c then begin
        let j = ref i in
        while !j < n && is_alnum s.[!j] do
          incr j
        done;
        let word = String.sub s i (!j - i) in
        go !j (keyword word :: acc)
      end
      else raise (Lex_error (Printf.sprintf "unexpected character %C" c))
  in
  go 0 []

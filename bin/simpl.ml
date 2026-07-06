(** A tiny driver for the SimPL interpreter.

    With no arguments it evaluates a handful of demo programs and prints the
    parse tree, static type and result of each — this is what [results/] is
    captured from.  With one argument it evaluates that single program string. *)

open Interp

let show src =
  try
    let e = Parser.parse_string src in
    let t = Typecheck.typecheck e in
    let v = Eval.eval_big e in
    Printf.printf "  %-45s : %-4s = %s\n" src (Typecheck.string_of_typ t)
      (Eval.string_of_value v)
  with
  | Lexer.Lex_error m -> Printf.printf "  %-45s : lex error: %s\n" src m
  | Parser.Parse_error m -> Printf.printf "  %-45s : parse error: %s\n" src m
  | Typecheck.Type_error m -> Printf.printf "  %-45s : type error: %s\n" src m
  | Eval.Runtime_error m -> Printf.printf "  %-45s : runtime error: %s\n" src m

let demos =
  [
    "1 + 2 * 3";
    "(1 + 2) * 3";
    "let x = 21 in x + x";
    "let x = 2 in let y = 3 in x * y + 1";
    "if 3 <= 4 then 100 else 200";
    "3 <= 3";
    "let x = 2 in let x = x + 1 in x * 10";
    "if 1 then 2 else 3";
    (* ill-typed: guard is int *)
  ]

let () =
  match Sys.argv with
  | [| _; prog |] -> show prog
  | _ ->
      print_endline "SimPL interpreter — demo programs:";
      print_endline "  (source)                                       : type = value";
      List.iter show demos

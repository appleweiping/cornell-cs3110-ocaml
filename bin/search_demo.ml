(** A small demonstration driver for the {!Search.Engine} inverted index.

    It builds an index over a handful of in-memory "documents" and runs several
    boolean queries, printing the matching document ids.  This is what
    [results/search.txt] is captured from. *)

open Search.Engine

let documents =
  [
    ("intro.txt", "OCaml is a functional programming language with a strong static type system");
    ("data.txt", "Lists trees and variants are the core data types in functional programming");
    ("modules.txt", "Modules functors and signatures give OCaml powerful abstraction");
    ("interp.txt", "An interpreter lexes parses type checks and evaluates a program");
    ("mutable.txt", "Refs arrays and mutable record fields add imperative features to OCaml");
  ]

let index =
  List.fold_left (fun idx (id, text) -> TreeEngine.add_doc id text idx)
    TreeEngine.empty documents

let show label docs =
  Printf.printf "%-40s -> %s\n" label
    (match docs with [] -> "(no matches)" | l -> String.concat ", " l)

let () =
  print_endline "Search engine demo — inverted index over 5 documents\n";
  show "AND [functional]" (TreeEngine.and_not [ "functional" ] [] index);
  show "AND [functional; programming]" (TreeEngine.and_not [ "functional"; "programming" ] [] index);
  show "AND [ocaml] NOT [mutable]" (TreeEngine.and_not [ "ocaml" ] [ "mutable" ] index);
  show "OR [interpreter; functors]" (TreeEngine.or_not [ "interpreter"; "functors" ] [] index);
  show "AND [nonexistent]" (TreeEngine.and_not [ "nonexistent" ] [] index)

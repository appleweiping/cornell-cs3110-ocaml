(** OUnit2 test suite for the CS3110 solutions.

    Run with [dune test].  Every substantial function across the chapter
    libraries is exercised here. *)

open OUnit2

(* ===================================================================== *)
(* Chapter 2 — basics                                                    *)
(* ===================================================================== *)

let basics_tests =
  "basics"
  >::: [
         ("double" >:: fun _ -> assert_equal 14 (Basics.double 7));
         ("cube" >:: fun _ -> assert_equal 27 (Basics.cube 3));
         ("sign neg" >:: fun _ -> assert_equal (-1) (Basics.sign (-5)));
         ("sign zero" >:: fun _ -> assert_equal 0 (Basics.sign 0));
         ("sign pos" >:: fun _ -> assert_equal 1 (Basics.sign 42));
         ( "rms" >:: fun _ ->
           assert_equal ~printer:string_of_float 5.0 (Basics.rms 3.0 (sqrt 41.0))
           |> ignore;
           assert_bool "rms 3 4"
             (Float.abs (Basics.rms 3.0 4.0 -. 3.5355339) < 1e-6) );
         ("valid date ok" >:: fun _ -> assert_bool "" (Basics.valid_date 31 "Jan"));
         ( "valid date bad day" >:: fun _ ->
           assert_bool "" (not (Basics.valid_date 30 "Feb")) );
         ( "valid date bad month" >:: fun _ ->
           assert_bool "" (not (Basics.valid_date 1 "Foo")) );
         ("fib 10" >:: fun _ -> assert_equal 55 (Basics.fib 10));
         ("fib_fast 10" >:: fun _ -> assert_equal 55 (Basics.fib_fast 10));
         ( "fib matches fib_fast" >:: fun _ ->
           for n = 0 to 20 do
             assert_equal ~printer:string_of_int (Basics.fib n) (Basics.fib_fast n)
           done );
         ( "fib_fast 50 (fast)" >:: fun _ ->
           assert_equal 12586269025 (Basics.fib_fast 50) );
         ( "divide" >:: fun _ ->
           assert_equal 2.5 (Basics.divide ~numerator:5.0 ~denominator:2.0) );
         ("average" >:: fun _ -> assert_equal 3.0 Basics.(2.0 +/. 4.0));
       ]

(* ===================================================================== *)
(* Chapter 3 — data and types                                            *)
(* ===================================================================== *)

let data_tests =
  let open Data in
  "data"
  >::: [
         ( "list expressions equal" >:: fun _ ->
           assert_equal list_bracket list_cons;
           assert_equal list_bracket list_append );
         ("product" >:: fun _ -> assert_equal 120 (product [ 1; 2; 3; 4; 5 ]));
         ("product empty" >:: fun _ -> assert_equal 1 (product []));
         ("concat" >:: fun _ -> assert_equal "abc" (concat [ "a"; "b"; "c" ]));
         ("concat empty" >:: fun _ -> assert_equal "" (concat []));
         ("is_bigred true" >:: fun _ -> assert_bool "" (is_bigred [ "bigred"; "x" ]));
         ("is_bigred false" >:: fun _ -> assert_bool "" (not (is_bigred [ "x" ])));
         ("two_or_four 2" >:: fun _ -> assert_bool "" (two_or_four [ 1; 2 ]));
         ("two_or_four 4" >:: fun _ -> assert_bool "" (two_or_four [ 1; 2; 3; 4 ]));
         ("two_or_four 3" >:: fun _ -> assert_bool "" (not (two_or_four [ 1; 2; 3 ])));
         ("first_two_equal" >:: fun _ -> assert_bool "" (first_two_equal [ 5; 5; 9 ]));
         ("fifth present" >:: fun _ -> assert_equal 5 (fifth [ 1; 2; 3; 4; 5; 6 ]));
         ("fifth absent" >:: fun _ -> assert_equal 0 (fifth [ 1; 2 ]));
         ( "sort_desc" >:: fun _ ->
           assert_equal [ 5; 4; 3; 2; 1 ] (sort_desc [ 3; 1; 5; 2; 4 ]) );
         ("last" >:: fun _ -> assert_equal 9 (last [ 1; 4; 9 ]));
         ("any_zeros true" >:: fun _ -> assert_bool "" (any_zeros [ 1; 0; 2 ]));
         ("any_zeros false" >:: fun _ -> assert_bool "" (not (any_zeros [ 1; 2 ])));
         ("take" >:: fun _ -> assert_equal [ 1; 2; 3 ] (take 3 [ 1; 2; 3; 4; 5 ]));
         ("take over" >:: fun _ -> assert_equal [ 1; 2 ] (take 9 [ 1; 2 ]));
         ("drop" >:: fun _ -> assert_equal [ 4; 5 ] (drop 3 [ 1; 2; 3; 4; 5 ]));
         ( "take_tr matches take on long list" >:: fun _ ->
           let long = List.init 100000 (fun i -> i) in
           assert_equal (take 500 (List.filteri (fun i _ -> i < 1000) long))
             (take_tr 500 (List.filteri (fun i _ -> i < 1000) long));
           (* the real point: no stack overflow on a huge list *)
           assert_equal 50000 (List.length (take_tr 50000 long)) );
         ( "drop_tr on long list" >:: fun _ ->
           let long = List.init 100000 (fun i -> i) in
           assert_equal 50000 (List.length (drop_tr 50000 long)) );
         ("unimodal up-down" >:: fun _ -> assert_bool "" (is_unimodal [ 1; 3; 5; 4; 2 ]));
         ("unimodal up only" >:: fun _ -> assert_bool "" (is_unimodal [ 1; 2; 3 ]));
         ("unimodal empty" >:: fun _ -> assert_bool "" (is_unimodal []));
         ("not unimodal" >:: fun _ -> assert_bool "" (not (is_unimodal [ 1; 3; 2; 4 ])));
         ( "powerset size" >:: fun _ ->
           assert_equal 8 (List.length (powerset [ 1; 2; 3 ])) );
         ( "powerset contents" >:: fun _ ->
           let ps = powerset [ 1; 2 ] in
           List.iter
             (fun s -> assert_bool "member" (List.mem s ps))
             [ []; [ 1 ]; [ 2 ]; [ 1; 2 ] ] );
         ("full_name" >:: fun _ -> assert_equal "Ada Lovelace" (full_name example_student));
         ("charizard hp" >:: fun _ -> assert_equal 78 charizard.hp);
         ("safe_hd some" >:: fun _ -> assert_equal (Some 1) (safe_hd [ 1; 2 ]));
         ("safe_hd none" >:: fun _ -> assert_equal None (safe_hd []));
         ("safe_tl some" >:: fun _ -> assert_equal (Some [ 2 ]) (safe_tl [ 1; 2 ]));
         ( "max_hp" >:: fun _ ->
           match max_hp [ charizard; squirtle ] with
           | Some p -> assert_equal "Charizard" p.name
           | None -> assert_failure "expected Some" );
         ("max_hp empty" >:: fun _ -> assert_equal None (max_hp []));
         ( "is_before" >:: fun _ ->
           assert_bool "" (is_before (2020, 1, 1) (2020, 1, 2));
           assert_bool "" (not (is_before (2020, 2, 1) (2020, 1, 9))) );
         ( "earliest" >:: fun _ ->
           assert_equal
             (Some (2019, 3, 3))
             (earliest [ (2020, 1, 1); (2019, 3, 3); (2019, 12, 31) ]) );
         ("quadrant I" >:: fun _ -> assert_equal (Some I) (quadrant (3, 4)));
         ("quadrant III" >:: fun _ -> assert_equal (Some III) (quadrant (-3, -4)));
         ("quadrant axis" >:: fun _ -> assert_equal None (quadrant (0, 4)));
         ( "quadrant_when agrees" >:: fun _ ->
           List.iter
             (fun p -> assert_equal (quadrant p) (quadrant_when p))
             [ (3, 4); (-3, 4); (-3, -4); (3, -4); (0, 1); (1, 0) ] );
         ( "depth" >:: fun _ ->
           let t = Node (1, Node (2, Leaf, Leaf), Node (3, Node (4, Leaf, Leaf), Leaf)) in
           assert_equal 3 (depth t) );
         ( "same_shape" >:: fun _ ->
           let a = Node (1, Node (2, Leaf, Leaf), Leaf) in
           let b = Node ('x', Node ('y', Leaf, Leaf), Leaf) in
           assert_bool "" (same_shape a b) );
         ("list_max" >:: fun _ -> assert_equal 9 (list_max [ 3; 9; 2 ]));
         ("list_max_string empty" >:: fun _ -> assert_equal "empty" (list_max_string []));
         ( "is_bst true" >:: fun _ ->
           let t = Node (5, Node (3, Leaf, Leaf), Node (8, Leaf, Leaf)) in
           assert_bool "" (is_bst t) );
         ( "is_bst false" >:: fun _ ->
           let t = Node (5, Node (7, Leaf, Leaf), Node (8, Leaf, Leaf)) in
           assert_bool "" (not (is_bst t)) );
       ]

(* ===================================================================== *)
(* Chapter 4 — higher-order programming                                  *)
(* ===================================================================== *)

let hop_tests =
  let open Hop in
  "hop"
  >::: [
         ("quad" >:: fun _ -> assert_equal 20 (quad 5));
         ("fourth" >:: fun _ -> assert_equal 16 (fourth 2));
         ("repeat" >:: fun _ -> assert_equal 32 (repeat double 5 1));
         ("$" >:: fun _ -> assert_equal 25 (square $ (2 + 3)));
         ("product_left" >:: fun _ -> assert_equal 24.0 (product_left [ 2.0; 3.0; 4.0 ]));
         ("product_right" >:: fun _ -> assert_equal 24.0 (product_right [ 2.0; 3.0; 4.0 ]));
         ("sum_cube_odd" >:: fun _ -> assert_equal 153 (sum_cube_odd 5));
         ( "sum_cube_odd pipeline agrees" >:: fun _ ->
           for n = 0 to 12 do
             assert_equal (sum_cube_odd n) (sum_cube_odd_pipeline n)
           done );
         ("exists variants agree" >:: fun _ ->
           let p x = x > 3 in
           let l = [ 1; 2; 4 ] in
           assert_equal (exists_rec p l) (exists_fold p l);
           assert_equal (exists_rec p l) (exists_lib p l));
         ("balance variants" >:: fun _ ->
           let b = 100.0 and ds = [ 10.0; 20.0; 5.0 ] in
           assert_equal (balance_left b ds) (balance_rec b ds);
           assert_equal ~printer:string_of_float 65.0 (balance_left b ds));
         ("uncurried_max" >:: fun _ -> assert_equal 9 (uncurried_max (4, 9)));
         ( "map_compose" >:: fun _ ->
           assert_equal [ 4; 9; 16 ] (map_compose square (fun x -> x + 1) [ 1; 2; 3 ]) );
         ( "long_strings" >:: fun _ ->
           assert_equal [ "hello"; "world" ]
             (long_strings [ "hi"; "hello"; "yo"; "world" ]) );
         ("join_strings" >:: fun _ -> assert_equal "a, b, c" (join_strings ", " [ "a"; "b"; "c" ]));
         ("join_strings empty" >:: fun _ -> assert_equal "" (join_strings ", " []));
         ("keys" >:: fun _ -> assert_equal [ 1; 2; 3 ] (keys [ (2, "b"); (1, "a"); (3, "c"); (1, "z") ]));
         ("is_valid_matrix" >:: fun _ -> assert_bool "" (is_valid_matrix [ [ 1; 2 ]; [ 3; 4 ] ]));
         ("is_valid_matrix ragged" >:: fun _ -> assert_bool "" (not (is_valid_matrix [ [ 1; 2 ]; [ 3 ] ])));
         ("add_row_vectors" >:: fun _ -> assert_equal [ 5; 7; 9 ] (add_row_vectors [ 1; 2; 3 ] [ 4; 5; 6 ]));
         ( "add_matrices" >:: fun _ ->
           assert_equal [ [ 6; 8 ]; [ 10; 12 ] ]
             (add_matrices [ [ 1; 2 ]; [ 3; 4 ] ] [ [ 5; 6 ]; [ 7; 8 ] ]) );
         ( "transpose" >:: fun _ ->
           assert_equal [ [ 1; 3 ]; [ 2; 4 ] ] (transpose [ [ 1; 2 ]; [ 3; 4 ] ]) );
         ("dot" >:: fun _ -> assert_equal 32 (dot [ 1; 2; 3 ] [ 4; 5; 6 ]));
         ( "multiply_matrices" >:: fun _ ->
           (* [1 2; 3 4] * [5 6; 7 8] = [19 22; 43 50] *)
           assert_equal [ [ 19; 22 ]; [ 43; 50 ] ]
             (multiply_matrices [ [ 1; 2 ]; [ 3; 4 ] ] [ [ 5; 6 ]; [ 7; 8 ] ]) );
       ]

(* ===================================================================== *)
(* Chapter 5 — modules                                                   *)
(* ===================================================================== *)

let modules_tests =
  let open Modules in
  "modules"
  >::: [
         ( "fraction reduce" >:: fun _ ->
           let f = ReducedFraction.make 6 4 in
           assert_equal 3 (ReducedFraction.numerator f);
           assert_equal 2 (ReducedFraction.denominator f);
           assert_equal "3/2" (ReducedFraction.to_string f) );
         ( "fraction negative denominator" >:: fun _ ->
           let f = ReducedFraction.make 1 (-2) in
           assert_equal (-1) (ReducedFraction.numerator f);
           assert_equal 2 (ReducedFraction.denominator f) );
         ( "fraction add" >:: fun _ ->
           let f = ReducedFraction.add (ReducedFraction.make 1 2) (ReducedFraction.make 1 3) in
           assert_equal "5/6" (ReducedFraction.to_string f) );
         ( "fraction mul" >:: fun _ ->
           let f = ReducedFraction.mul (ReducedFraction.make 2 3) (ReducedFraction.make 3 4) in
           assert_equal "1/2" (ReducedFraction.to_string f) );
         ( "bstmap insert/lookup" >:: fun _ ->
           let m = BstMap.(empty |> insert 3 "c" |> insert 1 "a" |> insert 2 "b") in
           assert_equal (Some "b") (BstMap.lookup 2 m);
           assert_equal None (BstMap.lookup 9 m);
           assert_equal 3 (BstMap.size m) );
         ( "bstmap bindings sorted" >:: fun _ ->
           let m = BstMap.(empty |> insert 3 "c" |> insert 1 "a" |> insert 2 "b") in
           assert_equal [ (1, "a"); (2, "b"); (3, "c") ] (BstMap.bindings m) );
         ( "bstmap overwrite" >:: fun _ ->
           let m = BstMap.(empty |> insert 1 "a" |> insert 1 "z") in
           assert_equal (Some "z") (BstMap.lookup 1 m);
           assert_equal 1 (BstMap.size m) );
         ( "print functors compose" >:: fun _ ->
           assert_equal "42" (PrintInt.to_string 42);
           assert_equal "hi" (PrintString.to_string "hi") );
         ( "first_after" >:: fun _ ->
           let cal =
             DateMap.(
               empty
               |> add (Date.make 2020 1 1) "new year"
               |> add (Date.make 2020 7 4) "july 4"
               |> add (Date.make 2020 12 25) "xmas")
           in
           match first_after (Date.make 2020 3 1) cal with
           | Some (d, e) ->
               assert_equal "2020-07-04" (Date.to_string d);
               assert_equal "july 4" e
           | None -> assert_failure "expected an event" );
         ( "caseless set dedups" >:: fun _ ->
           let s = CaselessSet.(empty |> add "Hello" |> add "HELLO" |> add "world") in
           assert_equal 2 (CaselessSet.cardinal s) );
       ]

(* ===================================================================== *)
(* Chapter 6 — mutability                                                *)
(* ===================================================================== *)

let mut_tests =
  let open Mut in
  "mut"
  >::: [
         ( "bump_gpa" >:: fun _ ->
           let s = { name = "Bob"; gpa = 2.0 } in
           bump_gpa s 3.9;
           assert_equal 3.9 s.gpa );
         ("inc" >:: fun _ -> assert_equal 3110 (use_inc ()));
         ( "+=" >:: fun _ ->
           let r = ref 10 in
           r += 5;
           assert_equal 15 !r );
         ( "norm" >:: fun _ ->
           assert_equal ~printer:string_of_float 5.0 (norm [| 3.0; 4.0 |]) );
         ( "norm_loop agrees" >:: fun _ ->
           let v = [| 1.0; 2.0; 2.0 |] in
           assert_bool "" (Float.abs (norm v -. norm_loop v) < 1e-9) );
         ( "normalize" >:: fun _ ->
           let v = [| 3.0; 4.0 |] in
           normalize v;
           assert_bool "unit norm" (Float.abs (norm v -. 1.0) < 1e-9) );
         ( "normalize_loop" >:: fun _ ->
           let v = [| 6.0; 8.0 |] in
           normalize_loop v;
           assert_bool "unit norm" (Float.abs (norm v -. 1.0) < 1e-9) );
         ( "init_matrix" >:: fun _ ->
           let m = init_matrix 2 3 (fun i j -> (i * 3) + j) in
           assert_equal 0 m.(0).(0);
           assert_equal 5 m.(1).(2) );
       ]

(* ===================================================================== *)
(* Chapter 9 — data structures                                           *)
(* ===================================================================== *)

module H = Ds.Hashtbl_chain.CaselessTable
module RB = Ds.Rbtree.Make (Int)

let ds_tests =
  "ds"
  >::: [
         (* ---- chaining hash table ---- *)
         ( "chain insert/find" >:: fun _ ->
           let h = H.create 4 in
           H.insert h "Hello" 1;
           H.insert h "world" 2;
           assert_equal (Some 1) (H.find_opt h "HELLO");
           (* case-insensitive *)
           assert_equal (Some 2) (H.find_opt h "WORLD");
           assert_equal None (H.find_opt h "nope") );
         ( "chain overwrite" >:: fun _ ->
           let h = H.create 4 in
           H.insert h "k" 1;
           H.insert h "k" 2;
           assert_equal (Some 2) (H.find_opt h "k");
           assert_equal 1 (H.length h) );
         ( "chain remove" >:: fun _ ->
           let h = H.create 4 in
           H.insert h "a" 1;
           H.remove h "a";
           assert_equal None (H.find_opt h "a");
           assert_equal 0 (H.length h) );
         ( "chain resizes and keeps everything" >:: fun _ ->
           let h = H.create 2 in
           for i = 0 to 99 do
             H.insert h (string_of_int i) i
           done;
           assert_equal 100 (H.length h);
           for i = 0 to 99 do
             assert_equal (Some i) (H.find_opt h (string_of_int i))
           done;
           assert_bool "load factor sane" (H.load_factor h <= 0.75) );
         (* ---- linear-probing hash table ---- *)
         ( "probe insert/find/remove" >:: fun _ ->
           let h = Ds.Hashtbl_probe.create 4 in
           Ds.Hashtbl_probe.insert h 10 100;
           Ds.Hashtbl_probe.insert h 20 200;
           assert_equal (Some 100) (Ds.Hashtbl_probe.find_opt h 10);
           Ds.Hashtbl_probe.remove h 10;
           assert_equal None (Ds.Hashtbl_probe.find_opt h 10);
           (* removing must not break the probe chain to 20 *)
           assert_equal (Some 200) (Ds.Hashtbl_probe.find_opt h 20) );
         ( "probe stress + tombstones" >:: fun _ ->
           let h = Ds.Hashtbl_probe.create 4 in
           for i = 0 to 199 do
             Ds.Hashtbl_probe.insert h i (i * i)
           done;
           for i = 0 to 199 do
             if i mod 2 = 0 then Ds.Hashtbl_probe.remove h i
           done;
           assert_equal 100 (Ds.Hashtbl_probe.length h);
           for i = 0 to 199 do
             let expect = if i mod 2 = 0 then None else Some (i * i) in
             assert_equal expect (Ds.Hashtbl_probe.find_opt h i)
           done );
         (* ---- red-black tree ---- *)
         ( "rb of_list is sorted & unique" >:: fun _ ->
           let t = RB.of_list [ 5; 3; 8; 1; 4; 7; 9; 2; 6; 3; 8 ] in
           assert_equal [ 1; 2; 3; 4; 5; 6; 7; 8; 9 ] (RB.to_list t);
           assert_equal 9 (RB.size t) );
         ( "rb membership" >:: fun _ ->
           let t = RB.of_list [ 10; 20; 30 ] in
           assert_bool "" (RB.mem 20 t);
           assert_bool "" (not (RB.mem 25 t)) );
         ( "rb invariants hold under many inserts" >:: fun _ ->
           (* insert 1..1000 in a pathological ascending order; a plain BST
              would degrade to a list, but the RB tree must stay balanced. *)
           let t = RB.of_list (List.init 1000 (fun i -> i)) in
           (match RB.is_valid t with
           | Some _ -> ()
           | None -> assert_failure "red-black invariants violated");
           assert_equal 1000 (RB.size t) );
         (* ---- lazy streams ---- *)
         ( "pow2" >:: fun _ ->
           assert_equal [ 1; 2; 4; 8; 16 ] (Ds.Stream.take 5 Ds.Stream.pow2) );
         ( "nats/evens" >:: fun _ ->
           assert_equal [ 0; 1; 2; 3 ] (Ds.Stream.take 4 Ds.Stream.nats);
           assert_equal [ 0; 2; 4; 6 ] (Ds.Stream.take 4 Ds.Stream.evens) );
         ( "primes via sieve" >:: fun _ ->
           assert_equal
             [ 2; 3; 5; 7; 11; 13; 17; 19; 23; 29 ]
             (Ds.Stream.take 10 Ds.Stream.primes) );
         ( "nth prime" >:: fun _ ->
           (* the 25th prime (0-indexed 24) is 97 *)
           assert_equal 97 (Ds.Stream.nth 24 Ds.Stream.primes) );
         ( "interleave" >:: fun _ ->
           let a = Ds.Stream.from 0 and b = Ds.Stream.from 100 in
           assert_equal [ 0; 100; 1; 101; 2 ] (Ds.Stream.take 5 (Ds.Stream.interleave a b)) );
         ( "approx e" >:: fun _ ->
           let e = Ds.Stream.approx_e 1e-9 in
           assert_bool "close to e"
             (Float.abs (e -. 2.718281828459045) < 1e-6) );
       ]

(* ===================================================================== *)
(* Chapter 10 — interpreter (SimPL) and Core-OCaml lambda calculus       *)
(* ===================================================================== *)

let interp_tests =
  let open Interp in
  "interp"
  >::: [
         (* ---- lexer ---- *)
         ( "lex arithmetic" >:: fun _ ->
           assert_equal
             Lexer.[ INT 1; PLUS; INT 2; TIMES; INT 3; EOF ]
             (Lexer.tokenize "1 + 2 * 3") );
         ( "lex let/if" >:: fun _ ->
           assert_equal
             Lexer.[ LET; ID "x"; EQUALS; INT 3110; IN; ID "x"; EOF ]
             (Lexer.tokenize "let x = 3110 in x") );
         (* ---- parser precedence ---- *)
         ( "parse precedence * over +" >:: fun _ ->
           (* 1 + 2 * 3  parses as  1 + (2 * 3) *)
           assert_equal "(1 + (2 * 3))"
             (Ast.string_of_expr (Parser.parse_string "1 + 2 * 3")) );
         ( "parse leq lowest" >:: fun _ ->
           assert_equal "((1 + 2) <= (3 * 4))"
             (Ast.string_of_expr (Parser.parse_string "1 + 2 <= 3 * 4")) );
         ( "parse let spans right" >:: fun _ ->
           assert_equal "(let x = 2 in (x + 1))"
             (Ast.string_of_expr (Parser.parse_string "let x = 2 in x + 1")) );
         ( "parse parens" >:: fun _ ->
           assert_equal "((1 + 2) * 3)"
             (Ast.string_of_expr (Parser.parse_string "(1 + 2) * 3")) );
         (* ---- type checker ---- *)
         ( "typecheck int" >:: fun _ ->
           assert_equal Typecheck.TInt (Typecheck.typecheck (Parser.parse_string "1 + 2")) );
         ( "typecheck bool" >:: fun _ ->
           assert_equal Typecheck.TBool (Typecheck.typecheck (Parser.parse_string "1 <= 2")) );
         ( "typecheck if" >:: fun _ ->
           assert_equal Typecheck.TInt
             (Typecheck.typecheck (Parser.parse_string "if 1 <= 2 then 3 else 4")) );
         ( "typecheck rejects bad guard" >:: fun _ ->
           assert_raises (Typecheck.Type_error "if guard must be bool") (fun () ->
               Typecheck.typecheck (Parser.parse_string "if 1 then 2 else 3")) );
         ( "typecheck rejects branch mismatch" >:: fun _ ->
           assert_raises (Typecheck.Type_error "if branches must match") (fun () ->
               Typecheck.typecheck (Parser.parse_string "if 1 <= 2 then 3 else 4 <= 5")) );
         (* ---- evaluation: small-step and big-step agree ---- *)
         ( "eval arithmetic" >:: fun _ ->
           assert_equal "7" (Eval.interpret "1 + 2 * 3") );
         ( "eval let" >:: fun _ ->
           assert_equal "6" (Eval.interpret "let x = 2 in x * 3") );
         ( "eval nested let & shadowing" >:: fun _ ->
           assert_equal "12"
             (Eval.interpret "let x = 3 in let y = 4 in x * y") );
         ( "eval if true" >:: fun _ ->
           assert_equal "3" (Eval.interpret "if 1 <= 2 then 3 else 4") );
         ( "eval if false" >:: fun _ ->
           assert_equal "4" (Eval.interpret "if 2 <= 1 then 3 else 4") );
         ( "eval leq -> bool" >:: fun _ ->
           assert_equal "true" (Eval.interpret "3 <= 3") );
         ( "small-step and big-step agree" >:: fun _ ->
           let progs =
             [ "1 + 2 * 3"; "let x = 5 in x + x"; "if 3 <= 4 then 10 * 2 else 0";
               "let x = 2 in let x = x + 1 in x * 10" ]
           in
           List.iter
             (fun src ->
               let e = Parser.parse_string src in
               let small = Eval.eval_small e in
               let big = Eval.eval_big e in
               assert_equal ~msg:src (Eval.value_of_expr small) big)
             progs );
         ( "shadowing value" >:: fun _ ->
           (* let x = 2 in let x = x + 1 in x * 10  ==>  30 *)
           assert_equal "30" (Eval.interpret "let x = 2 in let x = x + 1 in x * 10") );
         (* ---- Core OCaml lambda calculus ---- *)
         ( "lambda application" >:: fun _ ->
           (* (fun x -> x + 1) 41 = 42 *)
           let open Lambda in
           let e = App (Fun ("x", Add (Var "x", Int 1)), Int 41) in
           assert_equal (VInt 42) (run e) );
         ( "lambda lexical scope" >:: fun _ ->
           (* let x = 1 in let f = fun y -> x + y in let x = 100 in f 10
              Under LEXICAL scope f captured x=1, so result is 11 (not 110). *)
           let open Lambda in
           let e =
             Let ( "x", Int 1,
               Let ( "f", Fun ("y", Add (Var "x", Var "y")),
                 Let ("x", Int 100, App (Var "f", Int 10)) ) )
           in
           assert_equal (VInt 11) (run e) );
         ( "lambda recursion (factorial)" >:: fun _ ->
           (* let rec fact = fun n -> if n <= 0 then 1 else n * fact (n-1) in fact 5 *)
           let open Lambda in
           let body =
             If ( Leq (Var "n", Int 0), Int 1,
               Mul (Var "n", App (Var "fact", Add (Var "n", Int (-1)))) )
           in
           let e = LetRec ("fact", "n", body, App (Var "fact", Int 5)) in
           assert_equal (VInt 120) (run e) );
       ]

(* ===================================================================== *)
(* Chapter 7 — concurrency: promises and monads                          *)
(* ===================================================================== *)

let concurrency_tests =
  "concurrency"
  >::: [
         (* ---- promises ---- *)
         ( "return is fulfilled" >:: fun _ ->
           match Concurrency.Promise.(state (return 42)) with
           | Fulfilled 42 -> ()
           | _ -> assert_failure "expected Fulfilled 42" );
         ( "pending then resolve" >:: fun _ ->
           let open Concurrency.Promise in
           let p, r = make () in
           (match state p with Pending -> () | _ -> assert_failure "should be pending");
           resolve r 7;
           match state p with Fulfilled 7 -> () | _ -> assert_failure "should be fulfilled 7" );
         ( "callback fires on late resolve" >:: fun _ ->
           let open Concurrency.Promise in
           let p, r = make () in
           let result = ref 0 in
           let _ = map (fun v -> result := v; v) p in
           assert_equal 0 !result;
           resolve r 99;
           assert_equal 99 !result );
         ( "bind chains" >:: fun _ ->
           let open Concurrency.Promise in
           let p = return 10 >>= fun x -> return (x + 1) >>= fun y -> return (y * 2) in
           match state p with Fulfilled 22 -> () | _ -> assert_failure "expected 22" );
         ( "bind propagates rejection" >:: fun _ ->
           let open Concurrency.Promise in
           let boom = Failure "boom" in
           let p = fail boom >>= fun x -> return (x + 1) in
           match state p with
           | Rejected (Failure msg) when msg = "boom" -> ()
           | _ -> assert_failure "expected rejection" );
         ( "double resolve raises" >:: fun _ ->
           let open Concurrency.Promise in
           let _, r = make () in
           resolve r 1;
           assert_raises Promise_already_resolved (fun () -> resolve r 2) );
         ( "join collects in order" >:: fun _ ->
           let open Concurrency.Promise in
           let p = join [ return 1; return 2; return 3 ] in
           match state p with Fulfilled [ 1; 2; 3 ] -> () | _ -> assert_failure "expected [1;2;3]" );
         ( "both pairs results" >:: fun _ ->
           let open Concurrency.Promise in
           match state (both (return "a") (return 1)) with
           | Fulfilled ("a", 1) -> ()
           | _ -> assert_failure "expected (a,1)" );
         (* ---- monads ---- *)
         ( "maybe monad left identity" >:: fun _ ->
           let open Concurrency.Monad.Maybe in
           let f x = Some (x + 1) in
           assert_equal (f 5) (return 5 >>= f) );
         ( "maybe monad right identity" >:: fun _ ->
           let open Concurrency.Monad.Maybe in
           let m = Some 5 in
           assert_equal m (m >>= return) );
         ( "maybe division short-circuits" >:: fun _ ->
           assert_equal (Some 5) (Concurrency.Monad.MaybeOps.chain_div 4 5 1);
           assert_equal None (Concurrency.Monad.MaybeOps.chain_div 4 0 1) );
         ( "writer accumulates log" >:: fun _ ->
           let open Concurrency.Monad.Writer in
           let m =
             return 1 >>= fun x ->
             tell "started" >>= fun () ->
             return (x + 1) >>= fun y ->
             tell "done" >>= fun () -> return y
           in
           assert_equal (2, [ "started"; "done" ]) (run m) );
       ]

(* ===================================================================== *)
(* Chapter 8 — correctness: specs, invariants, equivalent implementations *)
(* ===================================================================== *)

let correctness_tests =
  let open Correctness in
  "correctness"
  >::: [
         (* ---- two queues agree (differential testing) ---- *)
         ( "batched queue preserves invariant & order" >:: fun _ ->
           let open Queue in
           (* run the same op sequence through both queues, compare to_list *)
           let ops =
             [ `Enq 1; `Enq 2; `Deq; `Enq 3; `Enq 4; `Deq; `Deq; `Enq 5 ]
           in
           let run_simple () =
             List.fold_left
               (fun q op ->
                 match op with
                 | `Enq x -> SimpleQueue.enqueue x q
                 | `Deq -> ( match SimpleQueue.dequeue q with Some q' -> q' | None -> q))
               SimpleQueue.empty ops
           in
           let run_batched () =
             List.fold_left
               (fun q op ->
                 match op with
                 | `Enq x -> BatchedQueue.enqueue x q
                 | `Deq -> ( match BatchedQueue.dequeue q with Some q' -> q' | None -> q))
               BatchedQueue.empty ops
           in
           let sq = run_simple () and bq = run_batched () in
           assert_bool "rep invariant" (BatchedQueue.check_invariant bq);
           assert_equal
             ~printer:(fun l -> String.concat ";" (List.map string_of_int l))
             (SimpleQueue.to_list sq) (BatchedQueue.to_list bq) );
         ( "batched queue fifo front" >:: fun _ ->
           let open Queue in
           let q = BatchedQueue.(empty |> enqueue 'a' |> enqueue 'b' |> enqueue 'c') in
           assert_equal (Some 'a') (BatchedQueue.front q);
           assert_equal 3 (BatchedQueue.size q) );
         ( "empty queue behaviour" >:: fun _ ->
           let open Queue in
           assert_bool "" (SimpleQueue.is_empty SimpleQueue.empty);
           assert_equal None (BatchedQueue.front BatchedQueue.empty);
           assert_equal None (BatchedQueue.dequeue BatchedQueue.empty) );
         (* ---- specification / induction properties ---- *)
         ( "rev involutive" >:: fun _ ->
           let l = [ 1; 2; 3; 4; 5 ] in
           assert_equal l (Spec.rev (Spec.rev l)) );
         ( "rev distributes over append" >:: fun _ ->
           let a = [ 1; 2 ] and b = [ 3; 4; 5 ] in
           assert_equal (Spec.rev (a @ b)) (Spec.rev b @ Spec.rev a) );
         ( "length additive" >:: fun _ ->
           let a = [ 1; 2 ] and b = [ 3; 4; 5 ] in
           assert_equal (Spec.length (a @ b)) (Spec.length a + Spec.length b) );
         ( "map fusion" >:: fun _ ->
           let f x = x + 1 and g x = x * 2 in
           let l = [ 1; 2; 3; 4 ] in
           assert_equal (Spec.map f (Spec.map g l)) (Spec.map (fun x -> f (g x)) l) );
         ( "sum additive" >:: fun _ ->
           let a = [ 1; 2; 3 ] and b = [ 4; 5 ] in
           assert_equal (Spec.sum (a @ b)) (Spec.sum a + Spec.sum b) );
         ( "peano add right identity" >:: fun _ ->
           for n = 0 to 20 do
             assert_equal n (Spec.add n 0)
           done );
         ( "msort sorts and permutes" >:: fun _ ->
           let l = [ 5; 3; 8; 1; 9; 2; 7; 4; 6; 0; 3; 8 ] in
           let sorted = Spec.msort compare l in
           assert_bool "sorted" (Spec.is_sorted compare sorted);
           (* it is a permutation: same multiset, checked via sorted-equality *)
           assert_equal (List.sort compare l) sorted );
       ]

(* ===================================================================== *)
(* A2 — Adventure game engine (JSON world, command, purely-functional state) *)
(* ===================================================================== *)

let ho_plaza_json =
  {|{
    "rooms": [
      { "id": "ho plaza", "description": "You are on Ho Plaza.",
        "exits": [ { "name": "southwest", "room_id": "health" },
                   { "name": "south", "room_id": "tower" } ] },
      { "id": "health", "description": "Cornell Health.",
        "exits": [ { "name": "northeast", "room_id": "ho plaza" } ] },
      { "id": "tower", "description": "Base of the tower.",
        "exits": [ { "name": "north", "room_id": "ho plaza" },
                   { "name": "climb", "room_id": "top" } ] },
      { "id": "top", "description": "Top of the tower.",
        "exits": [ { "name": "down", "room_id": "tower" } ] }
    ],
    "start_room": "ho plaza"
  }|}

let adventure_tests =
  "adventure"
  >::: [
         (* ---- JSON parser ---- *)
         ( "json parses object/array/string" >:: fun _ ->
           let open Adventure_game.Json in
           let j = from_string {|{ "a": [1, "two", true, null], "b": 3 }|} in
           assert_equal (Int 3) (member "b" j);
           match member "a" j with
           | List [ Int 1; String "two"; Bool true; Null ] -> ()
           | _ -> assert_failure "unexpected array parse" );
         ( "json rejects trailing junk" >:: fun _ ->
           assert_raises (Adventure_game.Json.Json_error "trailing characters after JSON")
             (fun () -> ignore (Adventure_game.Json.from_string "1 2")) );
         (* ---- adventure queries ---- *)
         ( "start_room / room_ids" >:: fun _ ->
           let adv = Adventure_game.Adventure.from_string ho_plaza_json in
           assert_equal "ho plaza" (Adventure_game.Adventure.start_room adv);
           assert_equal [ "health"; "ho plaza"; "top"; "tower" ] (Adventure_game.Adventure.room_ids adv) );
         ( "description / exits / next_room" >:: fun _ ->
           let adv = Adventure_game.Adventure.from_string ho_plaza_json in
           assert_equal "Cornell Health." (Adventure_game.Adventure.description adv "health");
           assert_equal [ "climb"; "north" ] (Adventure_game.Adventure.exits adv "tower");
           assert_equal "top" (Adventure_game.Adventure.next_room adv "tower" "climb");
           assert_equal [ "ho plaza"; "top" ] (Adventure_game.Adventure.next_rooms adv "tower") );
         ( "unknown room / exit raise" >:: fun _ ->
           let adv = Adventure_game.Adventure.from_string ho_plaza_json in
           assert_raises (Adventure_game.Adventure.UnknownRoom "nope") (fun () ->
               ignore (Adventure_game.Adventure.description adv "nope"));
           assert_raises (Adventure_game.Adventure.UnknownExit "up") (fun () ->
               ignore (Adventure_game.Adventure.next_room adv "tower" "up")) );
         (* ---- command parsing ---- *)
         ( "command parse go/quit" >:: fun _ ->
           let open Adventure_game.Command in
           assert_equal (Go [ "clock"; "tower" ]) (parse "  go   clock   tower ");
           assert_equal Quit (parse "quit") );
         ( "command empty/malformed" >:: fun _ ->
           let open Adventure_game.Command in
           assert_raises Empty (fun () -> parse "    ");
           assert_raises Malformed (fun () -> parse "go");
           assert_raises Malformed (fun () -> parse "quit now");
           assert_raises Malformed (fun () -> parse "fly north") );
         (* ---- state: purely functional movement ---- *)
         ( "state init & legal move" >:: fun _ ->
           let open Adventure_game in
           let adv = Adventure.from_string ho_plaza_json in
           let st = State.init_state adv in
           assert_equal "ho plaza" (State.current_room_id st);
           match State.go "south" adv st with
           | State.Legal st' ->
               assert_equal "tower" (State.current_room_id st');
               assert_equal [ "ho plaza"; "tower" ] (State.visited st');
               (* original state is unchanged: purely functional *)
               assert_equal "ho plaza" (State.current_room_id st)
           | State.Illegal -> assert_failure "expected a legal move" );
         ( "state illegal move" >:: fun _ ->
           let open Adventure_game in
           let adv = Adventure.from_string ho_plaza_json in
           let st = State.init_state adv in
           match State.go "climb" adv st with
           | State.Illegal -> ()
           | State.Legal _ -> assert_failure "climb is not an exit of ho plaza" );
         ( "visited dedups on revisit" >:: fun _ ->
           let open Adventure_game in
           let adv = Adventure.from_string ho_plaza_json in
           let walk st exit =
             match State.go exit adv st with State.Legal s -> s | State.Illegal -> st
           in
           let st = State.init_state adv in
           let st = walk st "south" in   (* tower *)
           let st = walk st "north" in   (* back to ho plaza *)
           let st = walk st "south" in   (* tower again *)
           assert_equal [ "ho plaza"; "tower" ] (State.visited st) );
       ]

(* ===================================================================== *)
(* A3/A6 — search engine (inverted index, boolean queries)              *)
(* ===================================================================== *)

let search_tests =
  let open Search.Engine in
  "search"
  >::: [
         ( "tokenizer lowercases & splits" >:: fun _ ->
           assert_equal [ "the"; "quick"; "brown"; "fox" ] (words "The, Quick! BROWN  fox.") );
         ( "AND query" >:: fun _ ->
           let idx =
             ListEngine.(empty
               |> add_doc "d1" "the quick brown fox"
               |> add_doc "d2" "the lazy brown dog"
               |> add_doc "d3" "quick foxes")
           in
           assert_equal [ "d1" ] (ListEngine.and_not [ "brown"; "quick" ] [] idx);
           assert_equal [ "d1"; "d2" ] (ListEngine.and_not [ "the" ] [] idx) );
         ( "AND ... NOT query" >:: fun _ ->
           let idx =
             ListEngine.(empty
               |> add_doc "d1" "the quick brown fox"
               |> add_doc "d2" "the lazy brown dog")
           in
           assert_equal [ "d1" ] (ListEngine.and_not [ "brown" ] [ "lazy" ] idx) );
         ( "OR query" >:: fun _ ->
           let idx =
             ListEngine.(empty
               |> add_doc "d1" "cats"
               |> add_doc "d2" "dogs"
               |> add_doc "d3" "birds")
           in
           assert_equal [ "d1"; "d2" ] (ListEngine.or_not [ "cats"; "dogs" ] [] idx) );
         ( "case-insensitive lookup" >:: fun _ ->
           let idx = ListEngine.(empty |> add_doc "d1" "Hello World") in
           assert_equal [ "d1" ] (ListEngine.and_not [ "HELLO" ] [] idx) );
         ( "list & tree engines agree" >:: fun _ ->
           let docs =
             [ ("d1", "the quick brown fox jumps");
               ("d2", "the lazy brown dog sleeps");
               ("d3", "quick brown foxes are quick");
               ("d4", "sleepy dogs and lazy cats") ]
           in
           let li = List.fold_left (fun i (id, t) -> ListEngine.add_doc id t i) ListEngine.empty docs in
           let ti = List.fold_left (fun i (id, t) -> TreeEngine.add_doc id t i) TreeEngine.empty docs in
           let queries =
             [ ([ "brown" ], []); ([ "quick"; "brown" ], []); ([ "the" ], [ "lazy" ]);
               ([ "brown"; "quick" ], [ "fox" ]) ]
           in
           List.iter
             (fun (ands, nots) ->
               assert_equal
                 ~msg:(String.concat "," ands)
                 (ListEngine.and_not ands nots li)
                 (TreeEngine.and_not ands nots ti))
             queries;
           assert_equal
             (ListEngine.or_not [ "cats"; "fox" ] [] li)
             (TreeEngine.or_not [ "cats"; "fox" ] [] ti) );
       ]

let suite =
  "cs3110"
  >::: [
         basics_tests; data_tests; hop_tests; modules_tests; mut_tests; ds_tests;
         interp_tests; concurrency_tests; correctness_tests; adventure_tests;
         search_tests;
       ]

let () = run_test_tt_main suite

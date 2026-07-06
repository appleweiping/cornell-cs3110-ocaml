(** Chapter 4 — Higher-Order Programming.

    Solutions to the exercises from
    {{:https://cs3110.github.io/textbook/chapters/hop/exercises.html} the CS3110
    textbook}: map / filter / fold, currying, function composition, pipelines,
    and matrices. *)

(* --------------------------------------------------------------------- *)
(* twice / repeat [*/**]                                                   *)
(* --------------------------------------------------------------------- *)

let double x = 2 * x
let square x = x * x
let twice f x = f (f x)
let quad = twice double
let fourth = twice square

(** [repeat f n x] applies [f] to [x] exactly [n] times. *)
let rec repeat f n x = if n = 0 then x else repeat f (n - 1) (f x)

(* --------------------------------------------------------------------- *)
(* mystery operators [**]                                                  *)
(* --------------------------------------------------------------------- *)

(** Right-associative, low-precedence application (like [Stdlib.(@@)]). *)
let ( $ ) f x = f x

(* --------------------------------------------------------------------- *)
(* product left / right [*]                                                *)
(* --------------------------------------------------------------------- *)

let product_left = List.fold_left ( *. ) 1.0
let product_right lst = List.fold_right ( *. ) lst 1.0

(* --------------------------------------------------------------------- *)
(* sum_cube_odd / pipeline [**]                                            *)
(* --------------------------------------------------------------------- *)

(** [0; 1; ...; n]. *)
let rec ( -- ) i j = if i > j then [] else i :: (i + 1 -- j)

(** The sum of the cubes of the odd numbers in [0..n]. *)
let sum_cube_odd n =
  List.fold_left ( + ) 0
    (List.map (fun x -> x * x * x)
       (List.filter (fun x -> x mod 2 = 1) (0 -- n)))

(** Same, written with the pipeline operator. *)
let sum_cube_odd_pipeline n =
  0 -- n
  |> List.filter (fun x -> x mod 2 = 1)
  |> List.map (fun x -> x * x * x)
  |> List.fold_left ( + ) 0

(* --------------------------------------------------------------------- *)
(* exists [**]                                                             *)
(* --------------------------------------------------------------------- *)

let rec exists_rec p = function [] -> false | h :: t -> p h || exists_rec p t
let exists_fold p lst = List.fold_left (fun acc x -> acc || p x) false lst
let exists_lib = List.exists

(* --------------------------------------------------------------------- *)
(* account balance [***]                                                   *)
(* --------------------------------------------------------------------- *)

(** Starting from [balance], apply a list of debits. *)
let balance_left balance debits = List.fold_left ( -. ) balance debits

let balance_right balance debits =
  balance -. List.fold_right ( +. ) debits 0.0

let rec balance_rec balance = function
  | [] -> balance
  | h :: t -> balance_rec (balance -. h) t

(* --------------------------------------------------------------------- *)
(* library uncurried [**]                                                  *)
(* --------------------------------------------------------------------- *)

let uncurried_append (lst, e) = List.append lst e
let uncurried_compare (c1, c2) = Char.compare c1 c2
let uncurried_max (x, y) = Stdlib.max x y

(* --------------------------------------------------------------------- *)
(* map composition [***]                                                   *)
(* --------------------------------------------------------------------- *)

(** [List.map f (List.map g lst)] rewritten to traverse [lst] once. *)
let map_compose f g lst = List.map (fun x -> f (g x)) lst

(* --------------------------------------------------------------------- *)
(* more list fun [***]                                                     *)
(* --------------------------------------------------------------------- *)

(** Strings strictly longer than three characters. *)
let long_strings lst = List.filter (fun s -> String.length s > 3) lst

(** Add [1.0] to every element. *)
let add_one_all lst = List.map (fun x -> x +. 1.0) lst

(** Concatenate strings with [sep] between adjacent elements. *)
let join_strings sep = function
  | [] -> ""
  | h :: t -> List.fold_left (fun acc s -> acc ^ sep ^ s) h t

(* --------------------------------------------------------------------- *)
(* association list keys [***]                                             *)
(* --------------------------------------------------------------------- *)

(** The unique keys of an association list, order unspecified. *)
let keys lst =
  List.sort_uniq compare (List.map fst lst)

(* --------------------------------------------------------------------- *)
(* matrices [***/****]                                                     *)
(* --------------------------------------------------------------------- *)

(** A matrix in row-major order. *)
type matrix = int list list

(** Whether every row of a non-empty matrix has the same, non-zero length. *)
let is_valid_matrix = function
  | [] -> false
  | r :: rows ->
      let n = List.length r in
      n > 0 && List.for_all (fun row -> List.length row = n) rows

(** Element-wise addition of two equal-length vectors. *)
let add_row_vectors = List.map2 ( + )

(** Element-wise matrix addition (matrices must have the same dimensions). *)
let add_matrices = List.map2 add_row_vectors

(** Transpose of a matrix. *)
let rec transpose = function
  | [] | [] :: _ -> []
  | rows -> List.map List.hd rows :: transpose (List.map List.tl rows)

(** [dot u v] is the dot product of two vectors. *)
let dot u v = List.fold_left ( + ) 0 (List.map2 ( * ) u v)

(** Matrix multiplication.  [m1] is p×q, [m2] is q×r, result is p×r. *)
let multiply_matrices m1 m2 =
  let m2t = transpose m2 in
  List.map (fun row -> List.map (fun col -> dot row col) m2t) m1

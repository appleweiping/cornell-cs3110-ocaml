(** Chapter 3 — Data and Types.

    Real, tested solutions to the exercises from
    {{:https://cs3110.github.io/textbook/chapters/data/exercises.html} the CS3110
    textbook}: lists, records, variants, options, pattern matching and trees. *)

(* --------------------------------------------------------------------- *)
(* list expressions [*]                                                    *)
(* --------------------------------------------------------------------- *)

(** [[1; 2; 3; 4; 5]] written three different ways.  All are equal. *)
let list_bracket = [ 1; 2; 3; 4; 5 ]

let list_cons = 1 :: 2 :: 3 :: 4 :: 5 :: []
let list_append = [ 1 ] @ [ 2; 3; 4 ] @ [ 5 ]

(* --------------------------------------------------------------------- *)
(* product [**]                                                            *)
(* --------------------------------------------------------------------- *)

(** [product lst] is the product of every element of [lst].
    The product of the empty list is [1]. *)
let rec product = function [] -> 1 | h :: t -> h * product t

(* --------------------------------------------------------------------- *)
(* concat [**]                                                             *)
(* --------------------------------------------------------------------- *)

(** [concat lst] is the concatenation of all the strings in [lst].
    The concatenation of the empty list is [""]. *)
let rec concat = function [] -> "" | h :: t -> h ^ concat t

(* --------------------------------------------------------------------- *)
(* patterns [***]                                                          *)
(* --------------------------------------------------------------------- *)

(** Whether the first element of a string list is ["bigred"]. *)
let is_bigred = function "bigred" :: _ -> true | _ -> false

(** Whether a list has exactly two or exactly four elements, without using
    [List.length]. *)
let two_or_four = function
  | [ _; _ ] | [ _; _; _; _ ] -> true
  | _ -> false

(** Whether the first two elements of a list are structurally equal. *)
let first_two_equal = function a :: b :: _ -> a = b | _ -> false

(* --------------------------------------------------------------------- *)
(* library [***]                                                           *)
(* --------------------------------------------------------------------- *)

(** The fifth element of an int list, or [0] if the list has fewer than five
    elements.  Uses only [List] library functions. *)
let fifth lst = if List.length lst >= 5 then List.nth lst 4 else 0

(** [lst] sorted into descending order. *)
let sort_desc lst = List.rev (List.sort compare lst)

(* --------------------------------------------------------------------- *)
(* library puzzle [***]                                                    *)
(* --------------------------------------------------------------------- *)

(** The last element of [lst].  Requires [lst] to be non-empty. *)
let last lst = List.nth lst (List.length lst - 1)

(** Whether [lst] contains a zero.  Uses only library functions. *)
let any_zeros lst = List.exists (fun x -> x = 0) lst

(* --------------------------------------------------------------------- *)
(* take drop / take drop tail [***/****]                                   *)
(* --------------------------------------------------------------------- *)

(** [take n lst] is the first [n] elements of [lst], or all of [lst] if it has
    fewer than [n] elements. *)
let rec take n = function
  | [] -> []
  | h :: t -> if n = 0 then [] else h :: take (n - 1) t

(** [drop n lst] is all but the first [n] elements of [lst]. *)
let rec drop n = function
  | [] -> []
  | _ :: t as l -> if n = 0 then l else drop (n - 1) t

(** Tail-recursive [take]; safe on very long lists. *)
let take_tr n lst =
  let rec aux n acc = function
    | [] -> List.rev acc
    | h :: t -> if n = 0 then List.rev acc else aux (n - 1) (h :: acc) t
  in
  aux n [] lst

(** Tail-recursive [drop]; [drop_tr] is naturally tail recursive already. *)
let rec drop_tr n = function
  | [] -> []
  | _ :: t as l -> if n = 0 then l else drop_tr (n - 1) t

(* --------------------------------------------------------------------- *)
(* unimodal [***]                                                          *)
(* --------------------------------------------------------------------- *)

(** Whether an int list is unimodal: monotonically non-decreasing and then
    monotonically non-increasing.  The empty list is unimodal. *)
let is_unimodal lst =
  (* [inc l] consumes the non-decreasing prefix. *)
  let rec inc = function
    | a :: (b :: _ as t) -> if a <= b then inc t else dec (b :: t)
    | _ -> true
  (* [dec l] verifies the remaining suffix is non-increasing. *)
  and dec = function
    | a :: (b :: _ as t) -> if a >= b then dec t else false
    | _ -> true
  in
  inc lst

(* --------------------------------------------------------------------- *)
(* powerset [***]                                                          *)
(* --------------------------------------------------------------------- *)

(** All subsets of [lst] (assuming [lst] has no duplicates). *)
let rec powerset = function
  | [] -> [ [] ]
  | h :: t ->
      let p = powerset t in
      p @ List.map (fun subset -> h :: subset) p

(* --------------------------------------------------------------------- *)
(* print int list rec / iter [**]                                          *)
(* --------------------------------------------------------------------- *)

(** Print each element of an int list on its own line, recursively. *)
let rec print_int_list = function
  | [] -> ()
  | h :: t ->
      print_endline (string_of_int h);
      print_int_list t

(** Same, but using [List.iter] and no explicit recursion. *)
let print_int_list' lst = List.iter (fun x -> print_endline (string_of_int x)) lst

(* --------------------------------------------------------------------- *)
(* student / pokerecord [**]                                               *)
(* --------------------------------------------------------------------- *)

type student = { first_name : string; last_name : string; gpa : float }

let example_student = { first_name = "Ada"; last_name = "Lovelace"; gpa = 4.0 }

(** [full_name s] is ["First Last"]. *)
let full_name s = s.first_name ^ " " ^ s.last_name

(** [make_student f l g] builds a student record. *)
let make_student first_name last_name gpa = { first_name; last_name; gpa }

type poketype = Normal | Fire | Water

type pokemon = { name : string; hp : int; ptype : poketype }

let charizard = { name = "Charizard"; hp = 78; ptype = Fire }
let squirtle = { name = "Squirtle"; hp = 44; ptype = Water }

(* --------------------------------------------------------------------- *)
(* safe hd and tl [**]                                                     *)
(* --------------------------------------------------------------------- *)

(** The head of a list, or [None] if empty. *)
let safe_hd = function [] -> None | h :: _ -> Some h

(** The tail of a list, or [None] if empty. *)
let safe_tl = function [] -> None | _ :: t -> Some t

(* --------------------------------------------------------------------- *)
(* pokefun [***]                                                           *)
(* --------------------------------------------------------------------- *)

(** The pokemon with the greatest [hp], or [None] for the empty list. *)
let max_hp = function
  | [] -> None
  | first :: rest ->
      let rec aux best = function
        | [] -> Some best
        | p :: t -> aux (if p.hp > best.hp then p else best) t
      in
      aux first rest

(* --------------------------------------------------------------------- *)
(* date before / earliest date [**/***]                                    *)
(* --------------------------------------------------------------------- *)

(** A date as (year, month, day). *)
type date = int * int * int

(** Whether [d1] is strictly before [d2]. *)
let is_before (d1 : date) (d2 : date) =
  let y1, m1, day1 = d1 and y2, m2, day2 = d2 in
  y1 < y2
  || (y1 = y2 && m1 < m2)
  || (y1 = y2 && m1 = m2 && day1 < day2)

(** The earliest date in a list, or [None] if empty. *)
let earliest = function
  | [] -> None
  | first :: rest ->
      let rec aux best = function
        | [] -> Some best
        | d :: t -> aux (if is_before d best then d else best) t
      in
      aux first rest

(* --------------------------------------------------------------------- *)
(* assoc list [*]                                                          *)
(* --------------------------------------------------------------------- *)

(** [1 -> "one"], [2 -> "two"], [3 -> "three"]. *)
let example_assoc = [ (1, "one"); (2, "two"); (3, "three") ]

let insert k v lst = (k, v) :: lst
let lookup k lst = List.assoc_opt k lst

(* --------------------------------------------------------------------- *)
(* cards [**]                                                              *)
(* --------------------------------------------------------------------- *)

type suit = Clubs | Diamonds | Hearts | Spades
type rank = Number of int | Jack | Queen | King | Ace
type card = { suit : suit; rank : rank }

let ace_of_spades = { suit = Spades; rank = Ace }
let queen_of_hearts = { suit = Hearts; rank = Queen }
let two_of_diamonds = { suit = Diamonds; rank = Number 2 }
let seven_of_clubs = { suit = Clubs; rank = Number 7 }

(* --------------------------------------------------------------------- *)
(* quadrant / quadrant when [**]                                           *)
(* --------------------------------------------------------------------- *)

type quad = I | II | III | IV
type sign = Neg | Zero | Pos

let sign x = if x < 0 then Neg else if x = 0 then Zero else Pos

(** The quadrant of point [(x, y)], or [None] if on an axis. *)
let quadrant (x, y) =
  match (sign x, sign y) with
  | Pos, Pos -> Some I
  | Neg, Pos -> Some II
  | Neg, Neg -> Some III
  | Pos, Neg -> Some IV
  | _ -> None

(** Same, expressed with [when] guards. *)
let quadrant_when (x, y) =
  match (x, y) with
  | x, y when x > 0 && y > 0 -> Some I
  | x, y when x < 0 && y > 0 -> Some II
  | x, y when x < 0 && y < 0 -> Some III
  | x, y when x > 0 && y < 0 -> Some IV
  | _ -> None

(* --------------------------------------------------------------------- *)
(* trees: depth / shape [**/***]                                           *)
(* --------------------------------------------------------------------- *)

type 'a tree = Leaf | Node of 'a * 'a tree * 'a tree

(** The number of nodes on the longest path from the root to a leaf. *)
let rec depth = function
  | Leaf -> 0
  | Node (_, l, r) -> 1 + max (depth l) (depth r)

(** Whether two trees have the same structure, ignoring values. *)
let rec same_shape t1 t2 =
  match (t1, t2) with
  | Leaf, Leaf -> true
  | Node (_, l1, r1), Node (_, l2, r2) ->
      same_shape l1 l2 && same_shape r1 r2
  | _ -> false

(* --------------------------------------------------------------------- *)
(* list max exn / string / is_bst [**/****]                                *)
(* --------------------------------------------------------------------- *)

(** The maximum of a non-empty int list.  Raises [Failure "empty"] on []. *)
let list_max = function
  | [] -> failwith "list_max"
  | h :: t -> List.fold_left max h t

(** The maximum as a string, or ["empty"] for the empty list. *)
let list_max_string lst =
  match lst with [] -> "empty" | _ -> string_of_int (list_max lst)

(** Whether [t] satisfies the binary-search-tree invariant.  Runs in linear
    time by threading a valid open interval [(lo, hi)] down the tree. *)
let is_bst t =
  let rec check lo hi = function
    | Leaf -> true
    | Node (v, l, r) ->
        (match lo with None -> true | Some x -> x < v)
        && (match hi with None -> true | Some x -> v < x)
        && check lo (Some v) l
        && check (Some v) hi r
  in
  check None None t

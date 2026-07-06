(** Chapter 8 — Correctness: specifications and proof-by-induction properties.

    Small, precisely-specified functions whose algebraic properties (the ones
    one proves by induction in the chapter) are turned into executable
    property-based checks in the test suite. *)

(** [rev] reverses a list (tail-recursively).  Property: [rev (rev l) = l], and
    [rev (a @ b) = rev b @ rev a]. *)
let rev (l : 'a list) : 'a list =
  let rec aux acc = function [] -> acc | h :: t -> aux (h :: acc) t in
  aux [] l

(** [length] of a list.  Property: [length (a @ b) = length a + length b]. *)
let rec length = function [] -> 0 | _ :: t -> 1 + length t

(** [map f] applied twice fuses: [map f (map g l) = map (f % g) l].  Property
    exploited to justify the "loop fusion" optimisation. *)
let rec map f = function [] -> [] | h :: t -> f h :: map f t

(** [sum] of an int list.  Property: [sum (a @ b) = sum a + sum b]. *)
let rec sum = function [] -> 0 | h :: t -> h + sum t

(** Peano-style addition, used to prove [add n 0 = n] and associativity. *)
let rec add n m = if n = 0 then m else 1 + add (n - 1) m

(** [is_sorted cmp l] is [true] iff [l] is sorted according to [cmp].  Used as
    the {e postcondition} of a sort in the tests. *)
let rec is_sorted cmp = function
  | [] | [ _ ] -> true
  | a :: (b :: _ as t) -> cmp a b <= 0 && is_sorted cmp t

(** A merge sort whose specification is: the result is a sorted permutation of
    the input.  The tests check both halves of that spec. *)
let rec merge cmp a b =
  match (a, b) with
  | [], l | l, [] -> l
  | x :: xs, y :: ys ->
      if cmp x y <= 0 then x :: merge cmp xs (y :: ys)
      else y :: merge cmp (x :: xs) ys

let rec split = function
  | [] -> ([], [])
  | [ x ] -> ([ x ], [])
  | x :: y :: rest ->
      let a, b = split rest in
      (x :: a, y :: b)

let rec msort cmp = function
  | ([] | [ _ ]) as l -> l
  | l ->
      let a, b = split l in
      merge cmp (msort cmp a) (msort cmp b)

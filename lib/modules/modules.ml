(** Chapter 5 — Modular Programming.

    Solutions to the exercises from
    {{:https://cs3110.github.io/textbook/chapters/modules/exercises.html} the
    CS3110 textbook}: signatures, abstract types, functors and the [Map]/[Set]
    functorial interfaces. *)

(* --------------------------------------------------------------------- *)
(* Fraction / Fraction reduced [***]                                       *)
(* --------------------------------------------------------------------- *)

module type Fraction = sig
  (** A fraction, i.e. a rational number. *)
  type t

  (** [make n d] is the fraction [n/d].  Requires [d <> 0]. *)
  val make : int -> int -> t

  val numerator : t -> int
  val denominator : t -> int
  val to_string : t -> string
  val to_float : t -> float
  val add : t -> t -> t
  val mul : t -> t -> t
end

(** A fraction always kept in reduced form with a positive denominator. *)
module ReducedFraction : Fraction = struct
  type t = { num : int; den : int }

  let rec gcd a b = if b = 0 then a else gcd b (a mod b)

  (* Reduce to lowest terms and force the denominator positive. *)
  let reduce { num; den } =
    if den = 0 then invalid_arg "denominator is 0";
    let sign = if den < 0 then -1 else 1 in
    let num = sign * num and den = sign * den in
    let g = gcd (abs num) (abs den) in
    let g = if g = 0 then 1 else g in
    { num = num / g; den = den / g }

  let make num den = reduce { num; den }
  let numerator f = f.num
  let denominator f = f.den
  let to_string f = string_of_int f.num ^ "/" ^ string_of_int f.den
  let to_float f = float_of_int f.num /. float_of_int f.den
  let add a b = reduce { num = (a.num * b.den) + (b.num * a.den); den = a.den * b.den }
  let mul a b = reduce { num = a.num * b.num; den = a.den * b.den }
end

(* --------------------------------------------------------------------- *)
(* Binary search tree map [****]                                           *)
(* --------------------------------------------------------------------- *)

(** A minimal map interface. *)
module type Map = sig
  type ('k, 'v) t

  val empty : ('k, 'v) t
  val insert : 'k -> 'v -> ('k, 'v) t -> ('k, 'v) t
  val lookup : 'k -> ('k, 'v) t -> 'v option
  val bindings : ('k, 'v) t -> ('k * 'v) list
  val size : ('k, 'v) t -> int
end

(** A polymorphic map backed by an unbalanced binary search tree, using the
    polymorphic [compare]. *)
module BstMap : Map = struct
  type ('k, 'v) t =
    | Leaf
    | Node of ('k, 'v) t * 'k * 'v * ('k, 'v) t

  let empty = Leaf

  let rec insert k v = function
    | Leaf -> Node (Leaf, k, v, Leaf)
    | Node (l, k', v', r) ->
        let c = compare k k' in
        if c = 0 then Node (l, k, v, r) (* overwrite *)
        else if c < 0 then Node (insert k v l, k', v', r)
        else Node (l, k', v', insert k v r)

  let rec lookup k = function
    | Leaf -> None
    | Node (l, k', v', r) ->
        let c = compare k k' in
        if c = 0 then Some v' else if c < 0 then lookup k l else lookup k r

  (* In-order traversal yields bindings sorted by key. *)
  let bindings t =
    let rec aux acc = function
      | Leaf -> acc
      | Node (l, k, v, r) -> aux ((k, v) :: aux acc r) l
    in
    aux [] t

  let rec size = function
    | Leaf -> 0
    | Node (l, _, _, r) -> 1 + size l + size r
end

(* --------------------------------------------------------------------- *)
(* ToString / Print functor [**]                                           *)
(* --------------------------------------------------------------------- *)

module type ToString = sig
  type t

  val to_string : t -> string
end

(** Adds a [print] function to any module offering [to_string]. *)
module Print (M : ToString) = struct
  let print (x : M.t) = print_string (M.to_string x)
  let to_string = M.to_string
end

module Int = struct
  type t = int

  let to_string = string_of_int
end

module MyString = struct
  type t = string

  let to_string s = s
end

module PrintInt = Print (Int)
module PrintString = Print (MyString)

(* --------------------------------------------------------------------- *)
(* Date order / Calendar via Map.Make [**]                                 *)
(* --------------------------------------------------------------------- *)

module Date = struct
  type t = { year : int; month : int; day : int }

  let make year month day = { year; month; day }

  let compare d1 d2 =
    if d1.year <> d2.year then Stdlib.compare d1.year d2.year
    else if d1.month <> d2.month then Stdlib.compare d1.month d2.month
    else Stdlib.compare d1.day d2.day

  let to_string d = Printf.sprintf "%04d-%02d-%02d" d.year d.month d.day
end

module DateMap = Map.Make (Date)

(** A calendar mapping dates to event descriptions. *)
type calendar = string DateMap.t

(** The earliest event strictly after [d], if any. *)
let first_after (d : Date.t) (cal : calendar) : (Date.t * string) option =
  DateMap.fold
    (fun date event acc ->
      match acc with
      | Some _ -> acc
      | None -> if Date.compare date d > 0 then Some (date, event) else None)
    cal None

(* --------------------------------------------------------------------- *)
(* Sets: case-insensitive string set [***]                                 *)
(* --------------------------------------------------------------------- *)

module CaselessString = struct
  type t = string

  let compare a b =
    String.compare (String.lowercase_ascii a) (String.lowercase_ascii b)
end

module CaselessSet = Set.Make (CaselessString)

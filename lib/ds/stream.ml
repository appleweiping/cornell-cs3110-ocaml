(** Infinite lazy sequences ("streams"), built with the classic
    [unit -> node] thunk representation from the CS3110 data-structures
    chapter, plus the Sieve of Eratosthenes and an [e] approximation. *)

type 'a stream = Cons of 'a * (unit -> 'a stream)

let hd (Cons (x, _)) = x
let tl (Cons (_, t)) = t ()

(** The first [n] elements as a list. *)
let rec take n s = if n <= 0 then [] else hd s :: take (n - 1) (tl s)

(** The [n]th element (0-indexed). *)
let rec nth n s = if n = 0 then hd s else nth (n - 1) (tl s)

let rec map f (Cons (x, t)) = Cons (f x, fun () -> map f (t ()))

let rec filter p (Cons (x, t)) =
  if p x then Cons (x, fun () -> filter p (t ())) else filter p (t ())

(** Alternate elements of two streams. *)
let rec interleave (Cons (x, xt)) s2 =
  Cons (x, fun () -> interleave s2 (xt ()))

(* --------------------------------------------------------------------- *)
(* Concrete streams from the exercises                                     *)
(* --------------------------------------------------------------------- *)

(** [n; n+1; n+2; ...]. *)
let rec from n = Cons (n, fun () -> from (n + 1))

(** The natural numbers [0; 1; 2; ...]. *)
let nats = from 0

(** The powers of two [1; 2; 4; 8; ...]. *)
let rec pow2_from n = Cons (n, fun () -> pow2_from (2 * n))

let pow2 = pow2_from 1

(** The even naturals [0; 2; 4; ...]. *)
let evens = map (fun n -> 2 * n) nats

(* --------------------------------------------------------------------- *)
(* Sieve of Eratosthenes [***]                                             *)
(* --------------------------------------------------------------------- *)

(** Remove every multiple of [n] from a stream. *)
let sift n = filter (fun x -> x mod n <> 0)

(** The infinite stream of primes, produced by lazily sieving [2; 3; 4; ...]. *)
let rec sieve (Cons (p, t)) = Cons (p, fun () -> sieve (sift p (t ())))

let primes = sieve (from 2)

(* --------------------------------------------------------------------- *)
(* Approximating e [****]                                                   *)
(* --------------------------------------------------------------------- *)

(** [factorial n]. *)
let rec factorial n = if n <= 1 then 1.0 else float_of_int n *. factorial (n - 1)

(** The stream of partial sums of the Taylor series for [e]:
    [sum_{k=0}^{n} 1/k!].  Its limit is [e = 2.71828...]. *)
let e_partial_sums =
  let rec terms k acc =
    let acc = acc +. (1.0 /. factorial k) in
    Cons (acc, fun () -> terms (k + 1) acc)
  in
  terms 0 0.0

(** The first partial sum within [epsilon] of the previous one — a simple
    convergence test that returns an approximation of [e]. *)
let approx_e epsilon =
  let rec go prev (Cons (x, t)) =
    if Float.abs (x -. prev) < epsilon then x else go x (t ())
  in
  match e_partial_sums with Cons (x, t) -> go x (t ())

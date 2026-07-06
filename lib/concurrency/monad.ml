(** Chapter 7 — Monads.

    The [Maybe] and [Writer] monads from the CS3110 concurrency chapter's
    "monads" section, each satisfying the three monad laws (checked by the test
    suite). *)

module type Monad = sig
  type 'a t

  val return : 'a -> 'a t
  val ( >>= ) : 'a t -> ('a -> 'b t) -> 'b t
end

(** The option / "maybe" monad: threads failure ([None]) through a pipeline of
    partial computations. *)
module Maybe : Monad with type 'a t = 'a option = struct
  type 'a t = 'a option

  let return x = Some x
  let ( >>= ) m f = match m with Some x -> f x | None -> None
end

(** A guarded division and its use in the Maybe monad. *)
module MaybeOps = struct
  open Maybe

  let ( / ) x y = if y = 0 then None else Some (Stdlib.( / ) x y)

  (* ((100 / a) / b) / c, short-circuiting on any division by zero. *)
  let chain_div a b c =
    100 / a >>= fun r1 -> r1 / b >>= fun r2 -> r2 / c
end

(** The writer monad: a computation that also accumulates a log (here a list of
    strings), used in the chapter to trace evaluation. *)
module Writer : sig
  type 'a t = 'a * string list

  val return : 'a -> 'a t
  val ( >>= ) : 'a t -> ('a -> 'b t) -> 'b t
  val tell : string -> unit t
  val run : 'a t -> 'a * string list
end = struct
  type 'a t = 'a * string list

  let return x = (x, [])
  let ( >>= ) (x, log1) f =
    let y, log2 = f x in
    (y, log1 @ log2)

  let tell msg = ((), [ msg ])
  let run m = m
end

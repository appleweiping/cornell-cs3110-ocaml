(** Chapter 8 — Correctness (specifications, invariants, and equivalent
    implementations).

    Two implementations of a first-in-first-out queue that satisfy the {e same}
    specification.  The CS3110 correctness chapter argues, and here the test
    suite checks by differential testing, that they are observationally
    equivalent.

    - {!SimpleQueue} — a single list; [enqueue] is O(n).
    - {!BatchedQueue} — Okasaki's two-list ("batched") queue with the rep
      invariant "front is empty only if back is empty"; all operations are
      amortised O(1).  {!BatchedQueue.check_invariant} exposes the rep
      invariant so tests can confirm it is preserved. *)

module type QUEUE = sig
  type 'a t

  val empty : 'a t
  val is_empty : 'a t -> bool
  val enqueue : 'a -> 'a t -> 'a t
  val front : 'a t -> 'a option
  val dequeue : 'a t -> 'a t option
  val size : 'a t -> int
  val to_list : 'a t -> 'a list  (* front-to-back *)
end

(** Straightforward but slow: the queue {e is} the list, front first. *)
module SimpleQueue : QUEUE = struct
  type 'a t = 'a list

  let empty = []
  let is_empty = function [] -> true | _ -> false
  let enqueue x q = q @ [ x ]
  let front = function [] -> None | h :: _ -> Some h
  let dequeue = function [] -> None | _ :: t -> Some t
  let size = List.length
  let to_list q = q
end

(** Okasaki's batched queue: [{ front; back }] represents [front @ List.rev
    back].  Rep invariant: if [front] is empty then [back] is empty too, so the
    element to dequeue is always at the head of [front] (except for the empty
    queue). *)
module BatchedQueue : sig
  include QUEUE

  (** [check_invariant q] is [true] iff [q] satisfies its representation
      invariant.  Exposed for testing. *)
  val check_invariant : 'a t -> bool
end = struct
  type 'a t = { front : 'a list; back : 'a list }

  let empty = { front = []; back = [] }
  let is_empty q = q.front = []

  (* Restore the invariant: if [front] became empty, move [back] to [front]. *)
  let norm = function
    | { front = []; back } -> { front = List.rev back; back = [] }
    | q -> q

  let enqueue x q = norm { q with back = x :: q.back }
  let front q = match q.front with [] -> None | h :: _ -> Some h

  let dequeue q =
    match q.front with
    | [] -> None
    | _ :: t -> Some (norm { q with front = t })

  let size q = List.length q.front + List.length q.back
  let to_list q = q.front @ List.rev q.back

  let check_invariant q = (q.front <> []) || q.back = []
end

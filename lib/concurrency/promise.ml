(** Chapter 7 — Concurrency.

    A from-scratch {e promise} (a.k.a. "ivar" / deferred) library, mirroring the
    CS3110 concurrency chapter, where the mechanics of Lwt's [Lwt.t] are rebuilt
    to understand how callback-based asynchrony works.

    A promise is a write-once box that is initially [Pending] and later becomes
    either [Fulfilled v] or [Rejected e].  A separate {e resolver} is the only
    thing that may write to the box.  [bind] registers a callback to run when
    the promise is resolved; if it is already resolved the callback runs
    immediately.  This is a single-threaded, cooperative model (no OS threads),
    exactly as the chapter presents it. *)

type 'a state =
  | Pending
  | Fulfilled of 'a
  | Rejected of exn

type 'a promise = {
  mutable state : 'a state;
  (* callbacks to run when this promise leaves [Pending]. *)
  mutable callbacks : ('a state -> unit) list;
}

(** A resolver is the "write" capability for a promise; the [promise] itself is
    the "read" capability.  Separating them is the key design idea of the
    chapter. *)
type 'a resolver = 'a promise

exception Promise_already_resolved

let state (p : 'a promise) : 'a state = p.state

(** [make ()] is a fresh pending promise together with its resolver. *)
let make () : 'a promise * 'a resolver =
  let p = { state = Pending; callbacks = [] } in
  (p, p)

let return (x : 'a) : 'a promise = { state = Fulfilled x; callbacks = [] }
let fail (e : exn) : 'a promise = { state = Rejected e; callbacks = [] }

(* Move [r] out of [Pending] and run its callbacks. *)
let write_once (r : 'a resolver) (st : 'a state) : unit =
  match r.state with
  | Pending ->
      r.state <- st;
      let cbs = List.rev r.callbacks in
      r.callbacks <- [];
      List.iter (fun cb -> cb st) cbs
  | _ -> raise Promise_already_resolved

(** [resolve r v] fulfils the promise associated with resolver [r] with value
    [v].  Raises [Promise_already_resolved] if already resolved. *)
let resolve (r : 'a resolver) (v : 'a) : unit = write_once r (Fulfilled v)

(** [reject r e] rejects the promise associated with [r] with exception [e]. *)
let reject (r : 'a resolver) (e : exn) : unit = write_once r (Rejected e)

(* Register [cb] to run (now or later) when [p] is resolved. *)
let register p cb =
  match p.state with
  | Pending -> p.callbacks <- cb :: p.callbacks
  | st -> cb st

(** Monadic bind: [bind p f] is a promise that resolves to the result of [f v]
    once [p] is fulfilled with [v].  Rejection short-circuits. *)
let bind (p : 'a promise) (f : 'a -> 'b promise) : 'b promise =
  let result, resolver = make () in
  register p (fun st ->
      match st with
      | Fulfilled v -> (
          match f v with
          | { state = Fulfilled v'; _ } -> resolve resolver v'
          | { state = Rejected e; _ } -> reject resolver e
          | pending -> register pending (function
              | Fulfilled v' -> resolve resolver v'
              | Rejected e -> reject resolver e
              | Pending -> ()))
      | Rejected e -> reject resolver e
      | Pending -> ());
  result

let ( >>= ) = bind

(** Functorial map: apply a pure function to the eventual value. *)
let map (f : 'a -> 'b) (p : 'a promise) : 'b promise =
  bind p (fun v -> return (f v))

(** [both p q] resolves to the pair of the two results once both resolve. *)
let both (p : 'a promise) (q : 'b promise) : ('a * 'b) promise =
  p >>= fun a -> q >>= fun b -> return (a, b)

(** [join ps] resolves to the list of all results, in order, once all resolve. *)
let rec join (ps : 'a promise list) : 'a list promise =
  match ps with
  | [] -> return []
  | p :: rest -> p >>= fun x -> join rest >>= fun xs -> return (x :: xs)

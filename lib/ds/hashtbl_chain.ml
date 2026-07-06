(** A mutable hash table with separate chaining and automatic resizing.

    Exercise "functorial interface" from
    {{:https://cs3110.github.io/textbook/chapters/ds/exercises.html} the CS3110
    data-structures chapter}, generalised to a functor over any hashable,
    equatable key type. *)

module type HashableType = sig
  type t

  val equal : t -> t -> bool
  val hash : t -> int
end

module type S = sig
  type key
  type 'v t

  val create : int -> 'v t
  val length : 'v t -> int
  val insert : 'v t -> key -> 'v -> unit
  val find_opt : 'v t -> key -> 'v option
  val mem : 'v t -> key -> bool
  val remove : 'v t -> key -> unit
  val bindings : 'v t -> (key * 'v) list
  val load_factor : 'v t -> float
end

module Make (K : HashableType) : S with type key = K.t = struct
  type key = K.t

  type 'v t = {
    mutable buckets : (key * 'v) list array;
    mutable size : int;
  }

  let create n =
    let n = max 1 n in
    { buckets = Array.make n []; size = 0 }

  let length h = h.size
  let capacity h = Array.length h.buckets
  let index h k = (K.hash k land max_int) mod capacity h

  (* Rehash into a table of [new_cap] buckets. *)
  let resize h new_cap =
    let fresh = Array.make new_cap [] in
    Array.iter
      (List.iter (fun (k, v) ->
           let i = (K.hash k land max_int) mod new_cap in
           fresh.(i) <- (k, v) :: fresh.(i)))
      h.buckets;
    h.buckets <- fresh

  let load_factor h = float_of_int h.size /. float_of_int (capacity h)

  let insert h k v =
    if load_factor h > 0.75 then resize h (2 * capacity h);
    let i = index h k in
    let bucket = h.buckets.(i) in
    if List.exists (fun (k', _) -> K.equal k k') bucket then
      h.buckets.(i) <-
        List.map (fun (k', v') -> if K.equal k k' then (k, v) else (k', v')) bucket
    else begin
      h.buckets.(i) <- (k, v) :: bucket;
      h.size <- h.size + 1
    end

  let find_opt h k =
    List.find_map
      (fun (k', v) -> if K.equal k k' then Some v else None)
      h.buckets.(index h k)

  let mem h k = Option.is_some (find_opt h k)

  let remove h k =
    let i = index h k in
    let bucket = h.buckets.(i) in
    if List.exists (fun (k', _) -> K.equal k k') bucket then begin
      h.buckets.(i) <- List.filter (fun (k', _) -> not (K.equal k k')) bucket;
      h.size <- h.size - 1
    end

  let bindings h =
    Array.fold_left (fun acc bucket -> bucket @ acc) [] h.buckets
end

(** A case-insensitive string-keyed hash table, per the exercise. *)
module CaselessString = struct
  type t = string

  let equal a b =
    String.equal (String.lowercase_ascii a) (String.lowercase_ascii b)

  let hash s = Hashtbl.hash (String.lowercase_ascii s)
end

module CaselessTable = Make (CaselessString)

(** A mutable hash table using open addressing with linear probing.

    Exercise "linear probing [****]" from the CS3110 data-structures chapter.
    Deleted slots use a tombstone so that probe sequences are not broken; the
    table resizes (and drops tombstones) when it becomes too full. *)

type 'a slot = Empty | Deleted | Full of int * 'a

type 'a t = {
  mutable slots : (int * 'a) slot array;  (* keys are ints for simplicity *)
  mutable size : int;         (* number of Full slots *)
  mutable used : int;         (* Full + Deleted, drives resizing *)
}

(* We store [(key, value)] pairs; key is an int. *)
let create n =
  let n = max 2 n in
  { slots = Array.make n Empty; size = 0; used = 0 }

let capacity h = Array.length h.slots
let length h = h.size
let load_factor h = float_of_int h.used /. float_of_int (capacity h)

let hash_index cap k = (k land max_int) mod cap

(* Insert into a raw array without triggering a resize.  Returns whether a
   brand-new key was added (as opposed to overwriting an existing one). *)
let raw_insert slots k v =
  let cap = Array.length slots in
  let start = hash_index cap k in
  let rec probe i =
    let idx = (start + i) mod cap in
    match slots.(idx) with
    | Empty | Deleted ->
        slots.(idx) <- Full (k, v);
        true
    | Full (k', _) when k' = k ->
        slots.(idx) <- Full (k, v);
        false
    | Full _ -> probe (i + 1)
  in
  probe 0

let resize h new_cap =
  let fresh = Array.make new_cap Empty in
  Array.iter
    (function Full (k, v) -> ignore (raw_insert fresh k v) | _ -> ())
    h.slots;
  h.slots <- fresh;
  h.used <- h.size

let insert h k v =
  if load_factor h > 0.5 then resize h (2 * capacity h);
  if raw_insert h.slots k v then begin
    h.size <- h.size + 1;
    h.used <- h.used + 1
  end

let find_opt h k =
  let cap = capacity h in
  let start = hash_index cap k in
  let rec probe i =
    if i >= cap then None
    else
      let idx = (start + i) mod cap in
      match h.slots.(idx) with
      | Empty -> None
      | Deleted -> probe (i + 1)
      | Full (k', v) -> if k' = k then Some v else probe (i + 1)
  in
  probe 0

let mem h k = Option.is_some (find_opt h k)

let remove h k =
  let cap = capacity h in
  let start = hash_index cap k in
  let rec probe i =
    if i >= cap then ()
    else
      let idx = (start + i) mod cap in
      match h.slots.(idx) with
      | Empty -> ()
      | Deleted -> probe (i + 1)
      | Full (k', _) ->
          if k' = k then begin
            h.slots.(idx) <- Deleted;
            h.size <- h.size - 1
            (* [used] stays the same: tombstone still occupies a slot. *)
          end
          else probe (i + 1)
  in
  probe 0

let bindings h =
  Array.fold_left
    (fun acc -> function Full (k, v) -> (k, v) :: acc | _ -> acc)
    [] h.slots

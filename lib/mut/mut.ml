(** Chapter 6 — Mutability.

    Solutions to the exercises from
    {{:https://cs3110.github.io/textbook/chapters/mut/exercises.html} the CS3110
    textbook}: refs, mutable records, arrays and in-place algorithms. *)

(* --------------------------------------------------------------------- *)
(* mutable fields [*]                                                       *)
(* --------------------------------------------------------------------- *)

type student = { name : string; mutable gpa : float }

let alice = { name = "Alice"; gpa = 3.7 }
let bump_gpa s g = s.gpa <- g

(* --------------------------------------------------------------------- *)
(* refs / inc fun [*]                                                       *)
(* --------------------------------------------------------------------- *)

let bool_ref : bool ref = ref true
let int_list_ref : int list ref = ref [ 1; 2; 3 ]
let list_of_int_refs : int ref list = [ ref 1; ref 2; ref 3 ]

(** A ref holding the increment function; [!inc 3109] is [3110]. *)
let inc = ref (fun x -> x + 1)

let use_inc () = !inc 3109

(* --------------------------------------------------------------------- *)
(* addition assignment [**]                                                 *)
(* --------------------------------------------------------------------- *)

(** C-style [+=] on an [int ref]. *)
let ( += ) r n = r := !r + n

(* --------------------------------------------------------------------- *)
(* norm / normalize [**]                                                    *)
(* --------------------------------------------------------------------- *)

(** The Euclidean norm of a float-array vector.  Does not mutate its input. *)
let norm (v : float array) : float =
  sqrt (Array.fold_left (fun acc x -> acc +. (x *. x)) 0.0 v)

(** In place, divide every component of [v] by its norm. *)
let normalize (v : float array) : unit =
  let n = norm v in
  Array.iteri (fun i x -> v.(i) <- x /. n) v

(** [norm] rewritten with an explicit loop. *)
let norm_loop (v : float array) : float =
  let sum = ref 0.0 in
  for i = 0 to Array.length v - 1 do
    sum := !sum +. (v.(i) *. v.(i))
  done;
  sqrt !sum

(** [normalize] rewritten with an explicit loop. *)
let normalize_loop (v : float array) : unit =
  let n = norm_loop v in
  for i = 0 to Array.length v - 1 do
    v.(i) <- v.(i) /. n
  done

(* --------------------------------------------------------------------- *)
(* init matrix [***]                                                        *)
(* --------------------------------------------------------------------- *)

(** [init_matrix rows cols f] is a [rows]×[cols] matrix whose [(i, j)] entry is
    [f i j]. *)
let init_matrix rows cols f =
  Array.init rows (fun i -> Array.init cols (fun j -> f i j))

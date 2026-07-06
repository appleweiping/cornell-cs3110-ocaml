(** A text-document search engine, in the spirit of CS3110's "Search" (A3/A6)
    assignment.

    The engine builds an {e inverted index} mapping each word to the set of
    documents that contain it, then answers boolean queries of the form

    {v
      AND [w1; ...; wm] NOT [n1; ...; nk]   — docs with all of the "and" words
                                              and none of the "not" words
      OR  [w1; ...; wm] NOT [n1; ...; nk]   — docs with any of the "and" words
                                              and none of the "not" words
    v}

    Words are compared case-insensitively; a "word" is any maximal run of
    alphanumeric characters.  Documents are identified by an arbitrary string
    id (e.g. a filename).

    The index is parameterised over the {e dictionary} representation via a
    functor, so the same engine runs on either a list- or tree-backed
    dictionary — exactly the "engine over a data structure" idea of the
    assignment.  {!ListEngine} and {!TreeEngine} are two concrete instances
    that the test suite checks agree. *)

(* ------------------------------------------------------------------ *)
(* Tokenisation                                                        *)
(* ------------------------------------------------------------------ *)

let is_word_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

(** [words s] is the list of lower-cased alphanumeric words in [s], in order,
    with duplicates preserved. *)
let words (s : string) : string list =
  let n = String.length s in
  let buf = Buffer.create 16 in
  let acc = ref [] in
  let flush () =
    if Buffer.length buf > 0 then begin
      acc := Buffer.contents buf :: !acc;
      Buffer.clear buf
    end
  in
  for i = 0 to n - 1 do
    let c = s.[i] in
    if is_word_char c then Buffer.add_char buf (Char.lowercase_ascii c)
    else flush ()
  done;
  flush ();
  List.rev !acc

(* ------------------------------------------------------------------ *)
(* The engine as a functor over a string-keyed dictionary              *)
(* ------------------------------------------------------------------ *)

(** A minimal string-keyed map interface, enough to back the inverted index. *)
module type Dictionary = sig
  type 'v t

  val empty : 'v t
  val insert : string -> 'v -> 'v t -> 'v t
  val find : string -> 'v t -> 'v option
end

module Make (D : Dictionary) = struct
  (* Each word maps to the sorted, de-duplicated list of doc ids containing it. *)
  type t = string list D.t

  let empty : t = D.empty

  (** [add_doc id contents index] indexes document [id] with text [contents]. *)
  let add_doc (id : string) (contents : string) (index : t) : t =
    let ws = List.sort_uniq compare (words contents) in
    List.fold_left
      (fun idx w ->
        let docs = match D.find w idx with Some l -> l | None -> [] in
        let docs =
          if List.mem id docs then docs else List.sort compare (id :: docs)
        in
        D.insert w docs idx)
      index ws

  let docs_with (w : string) (index : t) : string list =
    match D.find (String.lowercase_ascii w) index with Some l -> l | None -> []

  (* set helpers over sorted string lists *)
  let union a b = List.sort_uniq compare (a @ b)
  let inter a b = List.filter (fun x -> List.mem x b) a
  let diff a b = List.filter (fun x -> not (List.mem x b)) a

  (** [and_not ands nots index] is the sorted list of documents that contain
      {e every} word in [ands] and {e none} of the words in [nots].
      With an empty [ands] the result is empty. *)
  let and_not (ands : string list) (nots : string list) (index : t) : string list =
    let result =
      match ands with
      | [] -> []
      | first :: rest ->
          List.fold_left
            (fun acc w -> inter acc (docs_with w index))
            (docs_with first index) rest
    in
    let excluded =
      List.fold_left (fun acc w -> union acc (docs_with w index)) [] nots
    in
    diff result excluded

  (** [or_not ors nots index] is the sorted list of documents that contain
      {e some} word in [ors] and {e none} of the words in [nots]. *)
  let or_not (ors : string list) (nots : string list) (index : t) : string list =
    let result =
      List.fold_left (fun acc w -> union acc (docs_with w index)) [] ors
    in
    let excluded =
      List.fold_left (fun acc w -> union acc (docs_with w index)) [] nots
    in
    diff result excluded
end

(* ------------------------------------------------------------------ *)
(* Two concrete dictionary backings                                    *)
(* ------------------------------------------------------------------ *)

(** Association-list dictionary (simple, O(n) lookup). *)
module ListDict : Dictionary = struct
  type 'v t = (string * 'v) list

  let empty = []
  let insert k v d = (k, v) :: List.remove_assoc k d
  let find k d = List.assoc_opt k d
end

(** Balanced-tree dictionary via the stdlib [Map] (O(log n) lookup). *)
module TreeDict : Dictionary = struct
  module M = Map.Make (String)

  type 'v t = 'v M.t

  let empty = M.empty
  let insert k v d = M.add k v d
  let find k d = M.find_opt k d
end

module ListEngine = Make (ListDict)
module TreeEngine = Make (TreeDict)

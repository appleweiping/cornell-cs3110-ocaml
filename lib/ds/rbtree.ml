(** A persistent red-black tree set, using Okasaki's insertion-time balancing
    as presented in the CS3110 textbook's data-structures chapter.

    Invariants maintained:
    - Local: no red node has a red child.
    - Global: every root-to-leaf path passes through the same number of black
      nodes (the black height).

    Both are checked by {!is_valid}, exercised by the test suite. *)

module type OrderedType = sig
  type t

  val compare : t -> t -> int
end

module Make (Ord : OrderedType) = struct
  type color = Red | Black
  type t = Leaf | Node of color * t * Ord.t * t

  let empty = Leaf
  let is_empty = function Leaf -> true | _ -> false

  let rec mem x = function
    | Leaf -> false
    | Node (_, l, v, r) ->
        let c = Ord.compare x v in
        if c = 0 then true else if c < 0 then mem x l else mem x r

  (* Okasaki's [balance]: repair a single red-red violation. *)
  let balance = function
    | Black, Node (Red, Node (Red, a, x, b), y, c), z, d
    | Black, Node (Red, a, x, Node (Red, b, y, c)), z, d
    | Black, a, x, Node (Red, Node (Red, b, y, c), z, d)
    | Black, a, x, Node (Red, b, y, Node (Red, c, z, d)) ->
        Node (Red, Node (Black, a, x, b), y, Node (Black, c, z, d))
    | color, l, v, r -> Node (color, l, v, r)

  let insert x t =
    let rec ins = function
      | Leaf -> Node (Red, Leaf, x, Leaf)
      | Node (color, l, v, r) as node ->
          let c = Ord.compare x v in
          if c = 0 then node
          else if c < 0 then balance (color, ins l, v, r)
          else balance (color, l, v, ins r)
    in
    match ins t with
    | Node (_, l, v, r) -> Node (Black, l, v, r) (* recolour the root black *)
    | Leaf -> Leaf (* unreachable: [ins] never returns [Leaf] *)

  let of_list lst = List.fold_left (fun acc x -> insert x acc) empty lst

  (* In-order traversal; yields elements in ascending order. *)
  let to_list t =
    let rec aux acc = function
      | Leaf -> acc
      | Node (_, l, v, r) -> aux (v :: aux acc r) l
    in
    aux [] t

  let rec size = function
    | Leaf -> 0
    | Node (_, l, _, r) -> 1 + size l + size r

  (** [is_valid t] checks both red-black invariants and the BST ordering.
      Returns the black height if valid, else [None]. *)
  let is_valid t =
    (* no red node has a red child *)
    let rec no_red_red = function
      | Leaf -> true
      | Node (Red, (Node (Red, _, _, _) as _c), _, _) -> false
      | Node (Red, _, _, Node (Red, _, _, _)) -> false
      | Node (_, l, _, r) -> no_red_red l && no_red_red r
    in
    (* uniform black height *)
    let rec black_height = function
      | Leaf -> Some 1
      | Node (color, l, _, r) -> (
          match (black_height l, black_height r) with
          | Some hl, Some hr when hl = hr ->
              Some (hl + match color with Black -> 1 | Red -> 0)
          | _ -> None)
    in
    (* BST ordering *)
    let rec ordered lo hi = function
      | Leaf -> true
      | Node (_, l, v, r) ->
          (match lo with None -> true | Some x -> Ord.compare x v < 0)
          && (match hi with None -> true | Some x -> Ord.compare v x < 0)
          && ordered lo (Some v) l
          && ordered (Some v) hi r
    in
    if no_red_red t && ordered None None t then black_height t else None
end

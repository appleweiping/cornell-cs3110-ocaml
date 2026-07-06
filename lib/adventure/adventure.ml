(** The [Adventure] module of CS3110 assignment A2 ("Adventure").

    An {e adventure} is a static description of a world: a collection of rooms
    connected by named exits, together with a designated starting room.  It is
    loaded from a JSON file (see {!Json} and the files under [data/adventures]).

    This module is purely a query interface over that immutable world; the
    player's changing position lives in {!State}. *)

type room_id = string
type exit_name = string

type exit = { name : exit_name; room_id : room_id }

type room = {
  id : room_id;
  description : string;
  exits : exit list;
}

(** The abstract type of values representing adventures. *)
type t = {
  rooms : room list;
  start_room : room_id;
}

exception UnknownRoom of room_id
exception UnknownExit of exit_name

(* ------------------------------------------------------------------ *)
(* Construction from JSON                                              *)
(* ------------------------------------------------------------------ *)

let exit_of_json j =
  {
    name = Json.(j |> member "name" |> to_string);
    room_id = Json.(j |> member "room_id" |> to_string);
  }

let room_of_json j =
  {
    id = Json.(j |> member "id" |> to_string);
    description = Json.(j |> member "description" |> to_string);
    exits = Json.(j |> member "exits" |> to_list |> List.map exit_of_json);
  }

(** [from_json j] is the adventure that [j] represents.  Requires: [j] is a
    valid JSON adventure representation. *)
let from_json (j : Json.t) : t =
  {
    rooms = Json.(j |> member "rooms" |> to_list |> List.map room_of_json);
    start_room = Json.(j |> member "start_room" |> to_string);
  }

let from_file (path : string) : t = from_json (Json.from_file path)
let from_string (s : string) : t = from_json (Json.from_string s)

(* ------------------------------------------------------------------ *)
(* Queries                                                            *)
(* ------------------------------------------------------------------ *)

let find_room adv id =
  match List.find_opt (fun r -> r.id = id) adv.rooms with
  | Some r -> r
  | None -> raise (UnknownRoom id)

(** [start_room a] is the identifier of the starting room in adventure [a]. *)
let start_room adv = adv.start_room

(** [room_ids a] is a set-like list of all of the room identifiers in [a]. *)
let room_ids adv =
  List.sort_uniq compare (List.map (fun r -> r.id) adv.rooms)

(** [description a r] is the description of room [r] in adventure [a].
    Raises [UnknownRoom r] if [r] is not a room in [a]. *)
let description adv r = (find_room adv r).description

(** [exits a r] is a set-like list of all exit names from room [r] in [a].
    Raises [UnknownRoom r] if [r] is not a room in [a]. *)
let exits adv r =
  (find_room adv r).exits
  |> List.map (fun e -> e.name)
  |> List.sort_uniq compare

(** [next_room a r e] is the identifier of the room to which exit [e] leads
    from room [r] in [a].  Raises [UnknownRoom r] if [r] is not a room, and
    [UnknownExit e] if [e] is not an exit from [r]. *)
let next_room adv r e =
  let room = find_room adv r in
  match List.find_opt (fun ex -> ex.name = e) room.exits with
  | Some ex -> ex.room_id
  | None -> raise (UnknownExit e)

(** [next_rooms a r] is a set-like list of all rooms reachable in one step
    from room [r] in [a].  Raises [UnknownRoom r] if [r] is not a room. *)
let next_rooms adv r =
  (find_room adv r).exits
  |> List.map (fun e -> e.room_id)
  |> List.sort_uniq compare

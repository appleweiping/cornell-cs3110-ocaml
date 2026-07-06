(** The [State] module of CS3110 A2 — the {e dynamic} state of an adventure
    game as the player moves around.

    Unlike {!Adventure}, which is immutable world data, a [State.t] tracks where
    the player currently is and which rooms they have visited.  All operations
    are purely functional: {!go} returns a fresh state rather than mutating. *)

type t = {
  current : Adventure.room_id;
  visited : Adventure.room_id list; (* most-recent first, no duplicates *)
}

(** [init_state a] is the initial state of the game when playing adventure [a].
    The player starts in the adventure's start room, which counts as visited. *)
let init_state (adv : Adventure.t) : t =
  let start = Adventure.start_room adv in
  { current = start; visited = [ start ] }

(** [current_room_id st] is the identifier of the room in which the player
    currently is. *)
let current_room_id st = st.current

(** [visited st] is a set-like list of the room identifiers the player has
    visited, in no particular order and without duplicates. *)
let visited st = List.sort_uniq compare st.visited

(** The result of attempting to move. *)
type result =
  | Legal of t
  | Illegal

(** [go exit adv st] is [Legal st'] where [st'] is the state after taking the
    exit named [exit] from the current room of [st] in adventure [adv], or
    [Illegal] if [exit] is not a valid exit from the current room. *)
let go (exit : Adventure.exit_name) (adv : Adventure.t) (st : t) : result =
  match Adventure.next_room adv st.current exit with
  | dest ->
      let visited = if List.mem dest st.visited then st.visited else dest :: st.visited in
      Legal { current = dest; visited }
  | exception (Adventure.UnknownExit _ | Adventure.UnknownRoom _) -> Illegal

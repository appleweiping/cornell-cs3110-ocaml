(** The [Command] module of CS3110 A2 — parsing the player's textual input
    into structured commands. *)

(** The type [object_phrase] represents the object phrase of a player command.
    Each element is a word, in order, with whitespace removed.  For example,
    the input ["go   clock   tower"] becomes the object phrase
    [["clock"; "tower"]]. *)
type object_phrase = string list

(** The type representing a fully-parsed player command. *)
type command =
  | Go of object_phrase
  | Quit

exception Empty
(** Raised when an empty command is parsed. *)

exception Malformed
(** Raised when a malformed command is parsed. *)

(* Split on any run of whitespace, dropping empty tokens. *)
let words s =
  s |> String.split_on_char ' '
  |> List.concat_map (String.split_on_char '\t')
  |> List.filter (fun w -> w <> "")

(** [parse str] parses a player's input into a [command].  The first word
    becomes the verb and the rest becomes the object phrase.

    Raises [Empty] if [str] is empty or only whitespace.
    Raises [Malformed] if the command is otherwise ill-formed: the verb is
    neither ["go"] nor ["quit"], or ["quit"] is followed by an object phrase,
    or ["go"] has an empty object phrase. *)
let parse (str : string) : command =
  match words str with
  | [] -> raise Empty
  | "quit" :: rest -> if rest = [] then Quit else raise Malformed
  | "go" :: rest -> if rest = [] then raise Malformed else Go rest
  | _ -> raise Malformed

(** Interactive driver for the CS3110 A2 "Adventure" game engine.

    Usage:
    {v
      dune exec bin/play.exe data/adventures/ho_plaza.json
    v}

    Reads player commands ["go <exit>"] and ["quit"] from standard input and
    walks the world described by the given JSON adventure file. *)

open Adventure_game

let print_room adv rid =
  print_endline (Adventure.description adv rid);
  match Adventure.exits adv rid with
  | [] -> print_endline "There are no exits."
  | es -> print_endline ("Exits: " ^ String.concat ", " es)

let rec loop adv st =
  print_string "> ";
  match read_line () with
  | exception End_of_file -> print_endline "\nGoodbye."
  | line -> (
      match Command.parse line with
      | exception Command.Empty ->
          print_endline "Please enter a command.";
          loop adv st
      | exception Command.Malformed ->
          print_endline "I don't understand that command.";
          loop adv st
      | Command.Quit -> print_endline "Thanks for playing!"
      | Command.Go phrase -> (
          let exit = String.concat " " phrase in
          match State.go exit adv st with
          | State.Illegal ->
              print_endline ("You can't go '" ^ exit ^ "' from here.");
              loop adv st
          | State.Legal st' ->
              print_newline ();
              print_room adv (State.current_room_id st');
              loop adv st'))

let () =
  match Sys.argv with
  | [| _; file |] -> (
      match Adventure.from_file file with
      | exception Sys_error msg ->
          print_endline ("Could not open adventure file: " ^ msg)
      | exception Json.Json_error msg ->
          print_endline ("Malformed adventure file: " ^ msg)
      | adv ->
          let st = State.init_state adv in
          print_endline "Welcome to the adventure! Type 'go <exit>' or 'quit'.\n";
          print_room adv (State.current_room_id st);
          loop adv st)
  | _ -> print_endline "usage: play <adventure-file.json>"

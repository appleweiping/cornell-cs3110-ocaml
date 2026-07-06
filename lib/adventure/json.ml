(** A small, self-contained JSON parser — just enough to read the adventure
    files used by the CS3110 A2/A3 assignments.

    The real assignment uses [Yojson]; we hand-roll an equivalent so the whole
    repository builds with only the OCaml standard library (no network / opam
    packages required to compile).  It supports objects, arrays, strings,
    numbers, booleans and [null], which is everything the adventure format and
    the tests exercise. *)

type t =
  | Null
  | Bool of bool
  | Int of int
  | Float of float
  | String of string
  | List of t list
  | Assoc of (string * t) list

exception Json_error of string

(* ------------------------------------------------------------------ *)
(* Parsing                                                            *)
(* ------------------------------------------------------------------ *)

type state = { s : string; len : int; mutable pos : int }

let peek st = if st.pos < st.len then Some st.s.[st.pos] else None

let skip_ws st =
  let rec go () =
    match peek st with
    | Some (' ' | '\t' | '\n' | '\r') ->
        st.pos <- st.pos + 1;
        go ()
    | _ -> ()
  in
  go ()

let expect st c =
  match peek st with
  | Some c' when c' = c -> st.pos <- st.pos + 1
  | Some c' ->
      raise (Json_error (Printf.sprintf "expected %C but found %C" c c'))
  | None -> raise (Json_error (Printf.sprintf "expected %C but reached end" c))

let parse_literal st word value =
  let n = String.length word in
  if st.pos + n <= st.len && String.sub st.s st.pos n = word then begin
    st.pos <- st.pos + n;
    value
  end
  else raise (Json_error ("invalid literal, expected " ^ word))

(* Parse a JSON string (assumes the opening quote is the current char). *)
let parse_string_raw st =
  expect st '"';
  let buf = Buffer.create 16 in
  let rec go () =
    match peek st with
    | None -> raise (Json_error "unterminated string")
    | Some '"' -> st.pos <- st.pos + 1
    | Some '\\' -> (
        st.pos <- st.pos + 1;
        match peek st with
        | Some 'n' -> Buffer.add_char buf '\n'; st.pos <- st.pos + 1; go ()
        | Some 't' -> Buffer.add_char buf '\t'; st.pos <- st.pos + 1; go ()
        | Some 'r' -> Buffer.add_char buf '\r'; st.pos <- st.pos + 1; go ()
        | Some '"' -> Buffer.add_char buf '"'; st.pos <- st.pos + 1; go ()
        | Some '\\' -> Buffer.add_char buf '\\'; st.pos <- st.pos + 1; go ()
        | Some '/' -> Buffer.add_char buf '/'; st.pos <- st.pos + 1; go ()
        | Some c -> Buffer.add_char buf c; st.pos <- st.pos + 1; go ()
        | None -> raise (Json_error "unterminated escape"))
    | Some c ->
        Buffer.add_char buf c;
        st.pos <- st.pos + 1;
        go ()
  in
  go ();
  Buffer.contents buf

let parse_number st =
  let start = st.pos in
  let is_num_char c =
    (c >= '0' && c <= '9') || c = '-' || c = '+' || c = '.' || c = 'e' || c = 'E'
  in
  while st.pos < st.len && is_num_char st.s.[st.pos] do
    st.pos <- st.pos + 1
  done;
  let text = String.sub st.s start (st.pos - start) in
  match int_of_string_opt text with
  | Some i -> Int i
  | None -> (
      match float_of_string_opt text with
      | Some f -> Float f
      | None -> raise (Json_error ("invalid number " ^ text)))

let rec parse_value st =
  skip_ws st;
  match peek st with
  | Some '{' -> parse_object st
  | Some '[' -> parse_array st
  | Some '"' -> String (parse_string_raw st)
  | Some 't' -> parse_literal st "true" (Bool true)
  | Some 'f' -> parse_literal st "false" (Bool false)
  | Some 'n' -> parse_literal st "null" Null
  | Some c when c = '-' || (c >= '0' && c <= '9') -> parse_number st
  | Some c -> raise (Json_error (Printf.sprintf "unexpected char %C" c))
  | None -> raise (Json_error "unexpected end of input")

and parse_object st =
  expect st '{';
  skip_ws st;
  if peek st = Some '}' then (st.pos <- st.pos + 1; Assoc [])
  else
    let rec members acc =
      skip_ws st;
      let key = parse_string_raw st in
      skip_ws st;
      expect st ':';
      let v = parse_value st in
      let acc = (key, v) :: acc in
      skip_ws st;
      match peek st with
      | Some ',' -> st.pos <- st.pos + 1; members acc
      | Some '}' -> st.pos <- st.pos + 1; Assoc (List.rev acc)
      | _ -> raise (Json_error "expected ',' or '}' in object")
    in
    members []

and parse_array st =
  expect st '[';
  skip_ws st;
  if peek st = Some ']' then (st.pos <- st.pos + 1; List [])
  else
    let rec elements acc =
      let v = parse_value st in
      let acc = v :: acc in
      skip_ws st;
      match peek st with
      | Some ',' -> st.pos <- st.pos + 1; elements acc
      | Some ']' -> st.pos <- st.pos + 1; List (List.rev acc)
      | _ -> raise (Json_error "expected ',' or ']' in array")
    in
    elements []

let from_string (s : string) : t =
  let st = { s; len = String.length s; pos = 0 } in
  let v = parse_value st in
  skip_ws st;
  if st.pos <> st.len then raise (Json_error "trailing characters after JSON");
  v

let from_file (path : string) : t =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () ->
      let n = in_channel_length ic in
      let s = really_input_string ic n in
      from_string s)

(* ------------------------------------------------------------------ *)
(* Accessors (a tiny subset of the Yojson.Basic.Util API)              *)
(* ------------------------------------------------------------------ *)

let member key = function
  | Assoc pairs -> ( match List.assoc_opt key pairs with Some v -> v | None -> Null)
  | _ -> raise (Json_error ("member " ^ key ^ ": not an object"))

let to_string = function
  | String s -> s
  | _ -> raise (Json_error "expected a string")

let to_list = function
  | List l -> l
  | _ -> raise (Json_error "expected a list")

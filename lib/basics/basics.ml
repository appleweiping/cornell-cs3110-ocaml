(** Chapter 2 — The Basics of OCaml.

    Solutions to the exercises from
    {{:https://cs3110.github.io/textbook/chapters/basics/exercises.html} the
    CS3110 textbook}: expressions, functions, recursion and operators. *)

(* --------------------------------------------------------------------- *)
(* double fun / more fun [*/**]                                            *)
(* --------------------------------------------------------------------- *)

let double x = 2 * x
let cube x = x * x * x

(** The sign of [x] as [-1], [0] or [1]. *)
let sign x = if x < 0 then -1 else if x = 0 then 0 else 1

(** The area of a circle of radius [r]. *)
let area r = Float.pi *. r *. r

(* --------------------------------------------------------------------- *)
(* RMS [**]                                                                *)
(* --------------------------------------------------------------------- *)

(** Root mean square of two numbers. *)
let rms x y = sqrt (((x *. x) +. (y *. y)) /. 2.0)

(* --------------------------------------------------------------------- *)
(* date fun [***]                                                          *)
(* --------------------------------------------------------------------- *)

(** Whether [(day, month)] forms a valid date, accounting for month lengths
    (February is treated as 28 days). *)
let valid_date day month =
  if day < 1 then false
  else
    match month with
    | "Jan" | "Mar" | "May" | "Jul" | "Aug" | "Oct" | "Dec" -> day <= 31
    | "Apr" | "Jun" | "Sep" | "Nov" -> day <= 30
    | "Feb" -> day <= 28
    | _ -> false

(* --------------------------------------------------------------------- *)
(* fib / fib fast [**/***]                                                 *)
(* --------------------------------------------------------------------- *)

(** The [n]th Fibonacci number, naive exponential recursion. *)
let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

(** The [n]th Fibonacci number in linear time via an accumulating helper. *)
let fib_fast n =
  let rec aux n prev curr = if n = 0 then prev else aux (n - 1) curr (prev + curr) in
  aux n 0 1

(* --------------------------------------------------------------------- *)
(* divide / average [**]                                                   *)
(* --------------------------------------------------------------------- *)

(** Divide two floats using named arguments. *)
let divide ~numerator ~denominator = numerator /. denominator

(** Infix average of two floats. *)
let ( +/. ) x y = (x +. y) /. 2.0

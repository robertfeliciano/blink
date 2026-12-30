(** Mathematical integers, independent of Blink's machine integer widths. *)
type term =
  | Int of Z.t
  | Var of string
  | Sub of term * term
  | Rem of term * Z.t

type predicate =
  | Bool of bool
  | Ge of term * term
  | Gt of term * term
  | Eq of term * term
  | Not of predicate
  | And of predicate * predicate
  | Or of predicate * predicate
  | Xor of predicate * predicate

type obligation = { assumptions : predicate list; goal : predicate }

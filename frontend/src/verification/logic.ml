(** Mathematical integers, independent of Blink's machine integer widths. *)
type term =
  | Int of Z.t
  | Var of string
  | Add of term * term
  | Sub of term * term
  | Mul of term * term
  | Neg of term
  | Div of term * term
  | Rem of term * term

type predicate =
  | Bool of bool
  | Ge of term * term
  | Gt of term * term
  | Eq of term * term
  | Not of predicate
  | And of predicate * predicate
  | Or of predicate * predicate
  | Xor of predicate * predicate
  | Implies of predicate * predicate

type obligation = { assumptions : predicate list; goal : predicate }

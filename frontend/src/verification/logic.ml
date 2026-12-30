(** Mathematical integers, independent of Blink's machine integer widths. *)
type term = Int of Z.t | Var of string | Sub of term * term

type predicate = Ge of term * term
type obligation = { assumptions : predicate list; goal : predicate }

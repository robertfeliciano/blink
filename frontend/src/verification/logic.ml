(** The OCaml index tracks the sort of an expression. Machine widths are
    constraints on mathematical integers, not separate solver sorts. *)
type _ sort = Integer : Z.t sort | Boolean : bool sort

(* Matching Same lets OCaml use two separately packed values together. *)
type (_, _) equality = Same : ('a, 'a) equality

let same_sort : type a b. a sort -> b sort -> (a, b) equality option =
 fun a b ->
  match (a, b) with
  | Integer, Integer -> Some Same
  | Boolean, Boolean -> Some Same
  | _ -> None

type _ expr =
  | Var : 'a sort * string -> 'a expr
  | Int : Z.t -> Z.t expr
  | Add : Z.t expr * Z.t expr -> Z.t expr
  | Sub : Z.t expr * Z.t expr -> Z.t expr
  | Mul : Z.t expr * Z.t expr -> Z.t expr
  | Neg : Z.t expr -> Z.t expr
  | Div : Z.t expr * Z.t expr -> Z.t expr
  | Rem : Z.t expr * Z.t expr -> Z.t expr
  | Bool : bool -> bool expr
  | Ge : Z.t expr * Z.t expr -> bool expr
  | Gt : Z.t expr * Z.t expr -> bool expr
  | Eq : 'a expr * 'a expr -> bool expr
  | Not : bool expr -> bool expr
  | And : bool expr * bool expr -> bool expr
  | Or : bool expr * bool expr -> bool expr
  | Xor : bool expr * bool expr -> bool expr
  | Implies : bool expr * bool expr -> bool expr

type term = Z.t expr
type predicate = bool expr
type obligation = { assumptions : predicate list; goal : predicate }
type literal = IntValue of Z.t | BoolValue of bool

let show_literal = function
  | IntValue n -> Z.to_string n
  | BoolValue b -> string_of_bool b

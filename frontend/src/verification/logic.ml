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
  | Require : bool expr list * 'a expr -> 'a expr
  | Ite : bool expr * 'a expr * 'a expr -> 'a expr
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

(* Z3 defines division by zero. Blink requires each evaluated divisor to be
   nonzero. Share these obligations between standalone goals and checks that
   precede introducing an equation into the current path. *)
let definedness expr =
  let rec collect : type a. a expr -> predicate list -> predicate list =
   fun expr acc ->
    match expr with
    | Int _ | Bool _ | Var _ -> acc
    | Require (facts, body) -> List.rev_append facts (collect body acc)
    | Neg x -> collect x acc
    | Not x -> collect x acc
    | Eq (x, y) -> collect x (collect y acc)
    | And (x, y) | Or (x, y) | Xor (x, y) -> collect x (collect y acc)
    | Add (x, y) | Sub (x, y) | Mul (x, y) | Ge (x, y) | Gt (x, y) ->
        collect x (collect y acc)
    | Div (x, y) | Rem (x, y) ->
        let acc =
          match y with
          | Int n when not (Z.equal n Z.zero) -> acc
          | _ -> Not (Eq (y, Int Z.zero)) :: acc
        in
        collect x (collect y acc)
    | Implies (guard, body) -> collect guard (under guard body acc)
    | Ite (guard, yes, no) ->
        collect guard (under guard yes (under (Not guard) no acc))
  and under : type a. predicate -> a expr -> predicate list -> predicate list =
   fun guard body acc ->
    List.fold_left
      (fun acc fact -> Implies (guard, fact) :: acc)
      acc (collect body [])
  in
  collect expr []

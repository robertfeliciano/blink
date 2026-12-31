open Logic
module T = Typing.Typed_ast
module U = Typing.Type_util

exception Unsupported of string

let binary op x y =
  match op with
  | T.Add -> Add (x, y)
  | Sub -> Sub (x, y)
  | Mul -> Mul (x, y)
  | Div -> Div (x, y)
  | Mod -> Rem (x, y)
  | _ -> raise (Unsupported "Unsupported integer expression in refinement.")

let unsupported () =
  raise (Unsupported "A refined local requires a supported integer expression.")

(* Heterogeneous scopes store the sort alongside the expression and any
   known constant. Unpack only at an operation that requires a given sort. *)
type value = Value : 'a sort * 'a expr * 'a option -> value

let integer (Value (sort, expr, _)) : term =
  match sort with Integer -> expr | _ -> unsupported ()

let boolean (Value (sort, expr, _)) : predicate =
  match sort with Boolean -> expr | _ -> unsupported ()

let equation (Value (sort, left, _)) (Value (other, right, _)) : predicate =
  match same_sort sort other with
  | Some Same -> Eq (left, right)
  | None -> unsupported ()

let assignment op old rhs =
  match T.compound_operator op with
  | None -> rhs
  | Some op -> Value (Integer, binary op (integer (old ())) (integer rhs), None)

let version name (Value (sort, _, known)) = Value (sort, Var (sort, name), known)

let merged name (Value (sort, _, left)) (Value (other, _, right)) =
  match same_sort sort other with
  | Some Same ->
      Value (sort, Var (sort, name), if left = right then left else None)
  | None -> unsupported ()

let conditional condition (Value (sort, yes, _)) (Value (other, no, _)) =
  match same_sort sort other with
  | Some Same -> Value (sort, Ite (condition, yes, no), None)
  | None -> unsupported ()

let translate ?(invocation = fun _ -> unsupported ())
    ?(call = fun _ _ _ -> unsupported ()) lookup =
  let known id : Z.t option =
    match lookup id with Value (Integer, _, n) -> n | _ -> unsupported ()
  in
  let rec number = function
    | T.Int (n, base) -> (Int n, base)
    | Char c -> (Int (U.char_value c), T.TUnsigned Tu8)
    | Id (id, TInt base) -> (integer (lookup id), base)
    | Call (_, _, _, TInt base, Some id) -> (integer (invocation id), base)
    | Call (Id (name, _), args, _, (TInt base as ty), None) ->
        (integer (call name ty (lazy (List.map value args))), base)
    | Conditional (test, yes, no, TInt base) ->
        (Ite (boolean (value test), term yes, term no), base)
    | Cast (expr, TInt dest) as cast -> (
        let value, base = number expr in
        let lo, hi = U.integer_bounds base in
        if U.fits_in_int_ty lo dest && U.fits_in_int_ty hi dest then
          (value, base)
        else
          match U.integer_constant ~lookup:known cast with
          | Some n -> (Int n, dest)
          | None -> unsupported ())
    | Uop (Neg, x, TInt (TSigned _ as base)) -> (Neg (term x), base)
    | Bop (op, a, b, TInt base) ->
        let x = term a in
        let y = term b in
        (binary op x y, base)
    | _ -> unsupported ()
  and term expr = fst (number expr)
  and value = function
    | T.Conditional (test, yes, no, TBool) ->
        conditional (boolean (value test)) (value yes) (value no)
    | T.Bool b -> Value (Boolean, Bool b, Some b)
    | Id (name, TBool) -> lookup name
    | Call (_, _, _, TBool, Some id) -> invocation id
    | Call (Id (name, _), args, _, TBool, None) ->
        call name TBool (lazy (List.map value args))
    | (Uop (_, _, TBool) | Bop (_, _, _, TBool)) as expr ->
        Value (Boolean, predicate expr, None)
    | expr -> Value (Integer, term expr, U.integer_constant ~lookup:known expr)
  and predicate = function
    | T.Uop (Not, p, _) -> Not (boolean (value p))
    | Bop (And, a, b, _) -> And (boolean (value a), boolean (value b))
    | Bop (Or, a, b, _) -> Or (boolean (value a), boolean (value b))
    | Bop (Xor, a, b, _) -> Xor (boolean (value a), boolean (value b))
    | Bop (Gte, a, b, _) -> Ge (term a, term b)
    | Bop (Lte, a, b, _) -> Ge (term b, term a)
    | Bop (Gt, a, b, _) -> Gt (term a, term b)
    | Bop (Lt, a, b, _) -> Gt (term b, term a)
    | Bop (Eqeq, a, b, _) -> equation (value a) (value b)
    | Bop (Neq, a, b, _) -> Not (equation (value a) (value b))
    | _ -> raise (Unsupported "Unsupported Boolean expression in refinement.")
  in
  value

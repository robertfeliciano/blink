open Logic
module T = Typing.Typed_ast

exception Unsupported = Symbolic.Unsupported

let failure loc message =
  Error
    (Core.Error.of_string
       ("Verification " ^ Typing.Type_util.format_error loc message))

(* The parser admits only the binder as a variable, and no explicit casts.
   Integer promotions inserted by typing preserve the mathematical value. *)
let translate binder (r : T.refinement) =
  let rec term = function
    | T.Id (name, TInt _) when name = r.binder -> binder
    | Cast (expr, TInt _) -> term expr
    | Uop (Neg, x, TInt (TSigned _)) -> Neg (term x)
    | Bop (op, a, b, TInt _) -> Symbolic.binary op (term a) (term b)
    | expr -> (
        match Typing.Type_util.integer_literal_value expr with
        | Some n -> Int n
        | None ->
            raise (Unsupported "Unsupported integer expression in refinement."))
  in
  let rec predicate = function
    | T.Bool b -> Bool b
    | Uop (Not, p, _) -> Not (predicate p)
    | Bop (And, a, b, _) -> And (predicate a, predicate b)
    | Bop (Or, a, b, _) -> Or (predicate a, predicate b)
    | Bop (Xor, a, b, _) -> Xor (predicate a, predicate b)
    | Bop (Gte, a, b, _) -> Ge (term a, term b)
    | Bop (Lte, a, b, _) -> Ge (term b, term a)
    | Bop (Gt, a, b, _) -> Gt (term a, term b)
    | Bop (Lt, a, b, _) -> Gt (term b, term a)
    | Bop (Eqeq, a, b, _) -> Eq (term a, term b)
    | Bop (Neq, a, b, _) -> Not (Eq (term a, term b))
    | _ -> raise (Unsupported "Unsupported Boolean expression in refinement.")
  in
  try Ok (predicate r.predicate.elt) with Unsupported message -> Error message

let ( let* ) = Result.bind

let with_assumptions binder assumptions r =
  let* goal = translate binder r in
  Ok { assumptions; goal }

let obligation (r : T.refinement) value =
  let binder = Var r.binder in
  with_assumptions binder [ Eq (binder, Int value) ] r

(* These facts hold for every inhabitant of the declared type. The
   initializer equations below further constrain this particular value. *)
let input_assumptions acc (id, (ty : T.refined_type)) =
  let binder = Var id in
  let lower, upper = Typing.Type_util.integer_bounds ty.base in
  let rec collect acc = function
    | [] -> Ok acc
    | r :: rest -> (
        match translate binder r with
        | Ok fact -> collect (fact :: acc) rest
        | Error message -> failure r.predicate.loc message)
  in
  collect
    (Ge (binder, Int lower) :: Ge (Int upper, binder) :: acc)
    ty.predicates

let counterexample values =
  let values =
    List.map
      (fun (name, n) -> (List.hd (String.split_on_char '$' name), n))
      values
  in
  match values with
  | [] -> ""
  | _ ->
      let assignment (id, n) = id ^ " = " ^ Z.to_string n in
      " Counterexample: "
      ^ String.concat ", " (List.map assignment values)
      ^ "."

(* Check divisors before assuming the equation for a local. Otherwise
   assuming a defined quotient would silently exclude the zero case. *)
let check_divisors facts loc =
  let rec check = function
    | Int _ | Var _ -> Ok ()
    | Neg x -> check x
    | Add (x, y) | Sub (x, y) | Mul (x, y) ->
        let* () = check x in
        check y
    | Div (x, y) | Rem (x, y) -> (
        let* () = check x in
        let* () = check y in
        match y with
        | Int n when not (Z.equal n Z.zero) -> Ok ()
        | _ -> (
            let goal = Not (Eq (y, Int Z.zero)) in
            match Z3_solver.prove { assumptions = facts; goal } with
            | Verified -> Ok ()
            | Counterexample values ->
                failure loc ("Divisor may be zero." ^ counterexample values)
            | Unknown reason ->
                failure loc ("Could not verify nonzero divisor: " ^ reason)))
  in
  check

let explain value target values =
  match value with
  | Int n ->
      Printf.sprintf "Value %s does not satisfy refinement '%s'."
        (Z.to_string n) target
  | _ ->
      Printf.sprintf "Expression does not satisfy refinement '%s'.%s" target
        (counterexample values)

let check_expression (target : T.refined_type) loc facts value =
  let rec verify = function
    | [] -> Ok ()
    | r :: rest -> (
        match with_assumptions value facts r with
        | Error message -> failure r.T.predicate.loc message
        | Ok goal -> (
            match Z3_solver.prove goal with
            | Verified -> verify rest
            | Unknown reason ->
                failure loc
                  (Printf.sprintf "Could not verify refinement '%s': %s" r.alias
                     reason)
            | Counterexample values ->
                failure loc
                  (Printf.sprintf "%s\nFailed predicate of '%s' at %s."
                     (explain value target.name values)
                     r.alias
                     (Ast.Range.string_of_range r.predicate.loc))))
  in
  verify target.predicates

open Logic
module T = Typing.Typed_ast

exception Unsupported = Symbolic.Unsupported

let failure loc message =
  Error
    (Core.Error.of_string
       ("Verification " ^ Typing.Type_util.format_error loc message))

let translate binder (r : T.refinement) =
  match r.predicate.elt with
  | T.Predicate (name, expr) -> (
      let lookup id =
        if id = name then (binder, None) else Symbolic.unsupported ()
      in
      try Ok (Symbolic.predicate (Symbolic.term lookup) expr)
      with Unsupported message -> Error message)
  | Reference _ | Negate _ | Combine _ ->
      Error "Unsupported refinement composition."

let ( let* ) = Result.bind

let with_assumptions binder assumptions r =
  let* goal = translate binder r in
  Ok { assumptions; goal }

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
  match values with
  | [] -> ""
  | _ ->
      let assignment (id, n) = id ^ " = " ^ Z.to_string n in
      " Counterexample: "
      ^ String.concat ", " (List.map assignment values)
      ^ "."

(* Check divisors before assuming the equation for a local. Otherwise
   assuming a defined quotient would silently exclude the zero case. *)
let check_divisors ?(display = Fun.id) facts loc =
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
                failure loc
                  ("Divisor may be zero." ^ counterexample (display values))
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

let check_expression ?(display = Fun.id) ?context (target : T.refined_type) loc
    facts value =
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
                     (match context with
                     | None -> explain value target.name (display values)
                     | Some label ->
                         Printf.sprintf "%s does not satisfy refinement '%s'.%s"
                           label target.name
                           (counterexample (display values)))
                     r.alias
                     (Ast.Range.string_of_range r.predicate.loc))))
  in
  verify target.predicates

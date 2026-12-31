open Logic
module T = Typing.Typed_ast

exception Unsupported = Symbolic.Unsupported

let failure loc message =
  Error
    (Core.Error.of_string
       ("Verification " ^ Typing.Type_util.format_error loc message))

let ( let* ) = Result.bind

(* All leaves describe the same value, even when each alias uses a different
   binder. Keep inherited predicates inside their operand before negation. *)
let translate binder (r : T.refinement) =
  let rec formula (node : T.formula Ast.node) =
    match node.elt with
    | T.Predicate (name, expr) -> (
        let lookup id =
          if id = name then Symbolic.Value (Integer, binder, None)
          else Symbolic.unsupported ()
        in
        try Ok (Symbolic.boolean (Symbolic.translate lookup expr))
        with Unsupported message -> failure node.loc message)
    | Reference clauses -> conjunction clauses
    | Negate operand ->
        let* p = formula operand in
        Ok (Not p)
    | Combine (op, left, right) ->
        let* a = formula left in
        let* b = formula right in
        Ok
          (match op with
          | Ast.TypeAnd -> And (a, b)
          | TypeOr -> Or (a, b)
          | TypeXor -> Xor (a, b))
  and conjunction = function
    | [] -> assert false
    | [ clause ] -> formula clause.T.predicate
    | clause :: rest ->
        let* p = formula clause.T.predicate in
        let* q = conjunction rest in
        Ok (And (p, q))
  in
  formula r.predicate

let with_assumptions binder assumptions r =
  let* goal = translate binder r in
  Ok { assumptions; goal }

(* These facts hold for every inhabitant of the declared type. The
   initializer equations below further constrain this particular value. *)
let input_assumptions acc (id, (ty : T.refined_type)) =
  let binder = Var (Integer, id) in
  let lower, upper = Typing.Type_util.integer_bounds ty.base in
  let rec collect acc = function
    | [] -> Ok acc
    | r :: rest ->
        let* fact = translate binder r in
        collect (fact :: acc) rest
  in
  collect
    (Ge (binder, Int lower) :: Ge (Int upper, binder) :: acc)
    ty.predicates

let counterexample values =
  match values with
  | [] -> ""
  | _ ->
      let assignment (id, n) = id ^ " = " ^ show_literal n in
      " Counterexample: "
      ^ String.concat ", " (List.map assignment values)
      ^ "."

(* Check divisors before assuming the equation for a local. Otherwise
   assuming a defined quotient would silently exclude the zero case. *)
let check_divisors ?(display = Fun.id) facts loc =
  let rec check : type a. a expr -> (unit, Core.Error.t) result = function
    | Int _ | Bool _ | Var _ -> Ok ()
    | Neg x -> check x
    | Not x -> check x
    | Eq (x, y) ->
        let* () = check x in
        check y
    | And (x, y) | Or (x, y) | Xor (x, y) | Implies (x, y) ->
        let* () = check x in
        check y
    | Ge (x, y) | Gt (x, y) | Add (x, y) | Sub (x, y) | Mul (x, y) ->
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
        let* goal = with_assumptions value facts r in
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
                 (Ast.Range.string_of_range r.predicate.loc)))
  in
  verify target.predicates

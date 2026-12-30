open Logic
module T = Typing.Typed_ast

exception Unsupported of string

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
    | Bop (Mod, lhs, rhs, _) -> (
        match term rhs with
        | Int n when Z.sign n > 0 -> Rem (term lhs, Int n)
        | _ ->
            raise
              (Unsupported "Remainder requires a positive constant divisor."))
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

(* Rebind every predicate in both alias chains to one symbolic integer.
   A subtype proof must hold for every inhabitant of the source type. *)
let subtype_assumptions binder (ty : T.refined_type) =
  let lower, upper = Typing.Type_util.integer_bounds ty.base in
  let rec collect acc = function
    | [] -> Ok acc
    | r :: rest -> (
        match translate binder r with
        | Ok fact -> collect (fact :: acc) rest
        | Error message -> failure r.predicate.loc message)
  in
  collect [ Ge (binder, Int lower); Ge (Int upper, binder) ] ty.predicates

let check (site : T.refinement_check) =
  let rec verify make_goal explain = function
    | [] -> Ok ()
    | r :: rest -> (
        match make_goal r with
        | Error message -> failure r.T.predicate.loc message
        | Ok goal -> (
            match Z3_solver.prove goal with
            | Verified -> verify make_goal explain rest
            | Unknown reason ->
                failure site.source.loc
                  (Printf.sprintf "Could not verify refinement '%s': %s" r.alias
                     reason)
            | Counterexample values ->
                failure site.source.loc
                  (Printf.sprintf "%s\nFailed predicate of '%s' at %s."
                     (explain values) r.alias
                     (Ast.Range.string_of_range r.predicate.loc))))
  in
  match Symbolic.translate site with
  | Error message -> failure site.source.loc message
  | Ok { value = Int n; _ } ->
      let explain _ =
        Printf.sprintf "Value %s does not satisfy refinement '%s'."
          (Z.to_string n) site.target.name
      in
      verify (fun r -> obligation r n) explain site.target.predicates
  | Ok { value = Var id; inputs; _ } when List.mem_assoc id inputs ->
      let source = List.assoc id inputs in
      let binder = Var "value" in
      let* assumptions = subtype_assumptions binder source in
      let explain values =
        let witness =
          match values with
          | [ (_, n) ] -> " Counterexample: " ^ Z.to_string n ^ "."
          | _ -> ""
        in
        Printf.sprintf "Refinement '%s' is not a subtype of '%s'.%s" source.name
          site.target.name witness
      in
      verify
        (with_assumptions binder assumptions)
        explain site.target.predicates
  | Ok _ -> failure site.source.loc "Symbolic arithmetic is not yet supported."

let check_program ((program : T.program), checks) =
  let rec loop = function
    | [] -> Ok program
    | site :: rest ->
        let* () = check site in
        loop rest
  in
  loop checks

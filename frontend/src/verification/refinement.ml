open Logic
module T = Typing.Typed_ast

exception Unsupported of string

(* The parser admits only the binder as a variable, and no explicit casts.
   Integer promotions inserted by typing preserve the mathematical value. *)
let obligation (r : T.refinement) value =
  let binder = Var r.binder in
  let rec term = function
    | T.Id (name, TInt _) when name = r.binder -> binder
    | Cast (expr, TInt _) -> term expr
    | Bop (Mod, lhs, rhs, _) -> (
        match term rhs with
        | Int n when Z.sign n > 0 -> Rem (term lhs, n)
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
  try
    Ok
      {
        assumptions = [ Eq (binder, Int value) ];
        goal = predicate r.predicate.elt;
      }
  with Unsupported message -> Error message

let failure loc message =
  Error
    (Core.Error.of_string
       ("Verification " ^ Typing.Type_util.format_error loc message))

let check (site : T.refinement_check) =
  let rec verify value = function
    | [] -> Ok ()
    | (r : T.refinement) :: rest -> (
        match obligation r value with
        | Error message -> failure r.predicate.loc message
        | Ok goal -> (
            match Z3_solver.prove goal with
            | Verified -> verify value rest
            | Unknown reason ->
                failure site.value.loc
                  (Printf.sprintf "Could not verify refinement '%s': %s" r.alias
                     reason)
            | Counterexample _ ->
                failure site.value.loc
                  (Printf.sprintf
                     "Value %s does not satisfy refinement '%s'.\n\
                      Failed predicate of '%s' at %s."
                     (Z.to_string value) site.expected_alias r.alias
                     (Ast.Range.string_of_range r.predicate.loc))))
  in
  match Typing.Type_util.integer_literal_value site.value.elt with
  | None ->
      failure site.value.loc
        "A refined local requires a compile-time integer initializer."
  | Some value -> verify value site.predicates

let check_program ((program : T.program), checks) =
  let rec loop = function
    | [] -> Ok program
    | site :: rest -> (
        match check site with Ok () -> loop rest | Error _ as err -> err)
  in
  loop checks

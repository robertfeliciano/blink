module T = Typing.Typed_ast

type bindings = (T.id * Symbolic.value) list

(* Use the same substitution for entry values and for actual arguments. *)
let translate pure (bindings : bindings) (clause : T.exp Ast.node) =
  let lookup id =
    match List.assoc_opt id bindings with
    | Some value -> value
    | None -> Symbolic.unsupported ()
  in
  try
    let value = Symbolic.translate ~call:(Pure.call pure) lookup clause.elt in
    Ok (Symbolic.boolean value)
  with Symbolic.Unsupported message -> Refinement.failure clause.loc message

let prove ~display ~label ~loc assumptions (clause : Logic.predicate Ast.node) =
  let message =
    if loc = clause.loc then label ^ " failed."
    else
      Printf.sprintf "%s failed (condition at %s)." label
        (Ast.Range.string_of_range clause.loc)
  in
  match Z3_solver.prove { assumptions; goal = clause.elt } with
  | Verified -> Ok ()
  | Counterexample values ->
      Refinement.failure loc
        (message ^ Refinement.counterexample (display values))
  | Unknown reason ->
      Refinement.failure loc (message ^ " Solver returned unknown: " ^ reason)

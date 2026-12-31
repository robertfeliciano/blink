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

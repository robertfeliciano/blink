(** Create a fresh solver and the context shared by its expressions. Enable
    models so failed proof obligations can yield counterexamples. *)
let create () =
  let context = Z3.mk_context [ ("model", "true") ] in
  (context, Z3.Solver.mk_solver context None)

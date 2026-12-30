open Logic

type result =
  | Verified
  | Counterexample of (string * Z.t) list
  | Unknown of string

(** A counterexample satisfies every assumption and falsifies the goal. *)
let prove { assumptions; goal } =
  let open Z3 in
  let module Integer = Arithmetic.Integer in
  let module Variables = Map.Make (String) in
  try
    let context = mk_context [ ("model", "true") ] in
    let solver = Solver.mk_solver context None in
    let variables = ref Variables.empty in
    let rec term = function
      | Int n -> Integer.mk_numeral_s context (Z.to_string n)
      | Var name ->
          let value = Integer.mk_const_s context name in
          variables := Variables.add name value !variables;
          value
      | Sub (a, b) -> Arithmetic.mk_sub context [ term a; term b ]
    in
    let predicate (Ge (a, b)) = Arithmetic.mk_ge context (term a) (term b) in
    Solver.add solver (List.map predicate assumptions);
    Solver.add solver [ Boolean.mk_not context (predicate goal) ];
    match Solver.check solver [] with
    | Solver.UNSATISFIABLE -> Verified
    | Solver.UNKNOWN -> Unknown (Solver.get_reason_unknown solver)
    | Solver.SATISFIABLE -> (
        match Solver.get_model solver with
        | None -> Unknown "Z3 returned no model."
        | Some model ->
            let binding (name, expr) =
              match Model.eval model expr true with
              | Some n -> (name, Integer.get_big_int n)
              | None -> raise (Error ("Missing model value for " ^ name))
            in
            Counterexample (List.map binding (Variables.bindings !variables)))
  with Z3.Error message -> Unknown message

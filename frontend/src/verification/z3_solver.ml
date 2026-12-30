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
    let numeral n = Integer.mk_numeral_s context (Z.to_string n) in
    let rec term = function
      | Int n -> numeral n
      | Var name ->
          let value = Integer.mk_const_s context name in
          variables := Variables.add name value !variables;
          value
      | Sub (a, b) -> Arithmetic.mk_sub context [ term a; term b ]
      | Rem (a, divisor) ->
          if Z.sign divisor <= 0 then
            raise (Error "Expected a positive divisor.");
          (* Blink's remainder follows the dividend's sign. Z3 mod is
             nonnegative, so apply it to the magnitude and restore the sign. *)
          let x = term a and d = numeral divisor in
          let neg = Arithmetic.mk_unary_minus context in
          let rem x = Integer.mk_mod context x d in
          Boolean.mk_ite context
            (Arithmetic.mk_lt context x (numeral Z.zero))
            (neg (rem (neg x)))
            (rem x)
    in
    let rec predicate = function
      | Bool true -> Boolean.mk_true context
      | Bool false -> Boolean.mk_false context
      | Ge (a, b) -> Arithmetic.mk_ge context (term a) (term b)
      | Gt (a, b) -> Arithmetic.mk_gt context (term a) (term b)
      | Eq (a, b) -> Boolean.mk_eq context (term a) (term b)
      | Not p -> Boolean.mk_not context (predicate p)
      | And (p, q) -> Boolean.mk_and context [ predicate p; predicate q ]
      | Or (p, q) -> Boolean.mk_or context [ predicate p; predicate q ]
      | Xor (p, q) -> Boolean.mk_xor context (predicate p) (predicate q)
    in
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

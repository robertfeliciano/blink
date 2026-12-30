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
    let zero = numeral Z.zero in
    let neg = Arithmetic.mk_unary_minus context in
    let negative x = Arithmetic.mk_lt context x zero in
    let magnitude x = Boolean.mk_ite context (negative x) (neg x) x in
    let divisors = ref [] in
    let rec term = function
      | Int n -> numeral n
      | Var name ->
          let value = Integer.mk_const_s context name in
          variables := Variables.add name value !variables;
          value
      | Add (a, b) -> Arithmetic.mk_add context [ term a; term b ]
      | Sub (a, b) -> Arithmetic.mk_sub context [ term a; term b ]
      | Mul (a, b) -> Arithmetic.mk_mul context [ term a; term b ]
      | Neg a -> neg (term a)
      | (Div (a, b) | Rem (a, b)) as op ->
          let x = term a and y = term b in
          divisors := y :: !divisors;
          (* Blink truncates division toward zero. Compute on magnitudes,
             then restore the quotient's sign or the dividend's for %. *)
          let lhs = magnitude x and rhs = magnitude y in
          let sign, value =
            match op with
            | Div _ ->
                ( Boolean.mk_xor context (negative x) (negative y),
                  Arithmetic.mk_div context lhs rhs )
            | _ -> (negative x, Integer.mk_mod context lhs rhs)
          in
          Boolean.mk_ite context sign (neg value) value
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
      | Implies (guard, body) ->
          let test = predicate guard in
          (* The body may contain division defined only on this path. *)
          let outer = !divisors in
          let result = defined_predicate body in
          divisors := outer;
          Boolean.mk_implies context test result
    (* Z3 totalizes division by zero. A Blink predicate must also be
       defined, even if it is negated or compares a term with itself. *)
    and defined_predicate p =
      divisors := [];
      let result = predicate p in
      let nonzero d = Boolean.mk_not context (Boolean.mk_eq context d zero) in
      Boolean.mk_and context (result :: List.map nonzero !divisors)
    in
    Solver.add solver (List.map defined_predicate assumptions);
    Solver.add solver [ Boolean.mk_not context (defined_predicate goal) ];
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

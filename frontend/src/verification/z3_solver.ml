open Logic

type result =
  | Verified
  | Counterexample of (string * literal) list
  | Unknown of string

type variable = Variable : 'a sort * Z3.Expr.expr -> variable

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
    let variable : type a. a sort -> string -> Expr.expr =
     fun sort name ->
      match Variables.find_opt name !variables with
      | Some (Variable (prior, value)) -> (
          match (sort, prior) with
          | Integer, Integer | Boolean, Boolean -> value
          | _ -> raise (Error ("Conflicting sorts for " ^ name)))
      | None ->
          let value =
            match sort with
            | Integer -> Integer.mk_const_s context name
            | Boolean -> Boolean.mk_const_s context name
          in
          variables := Variables.add name (Variable (sort, value)) !variables;
          value
    in
    let rec encode : type a. a expr -> Expr.expr = function
      | Int n -> numeral n
      | Var (sort, name) -> variable sort name
      | Add (a, b) -> Arithmetic.mk_add context [ encode a; encode b ]
      | Sub (a, b) -> Arithmetic.mk_sub context [ encode a; encode b ]
      | Mul (a, b) -> Arithmetic.mk_mul context [ encode a; encode b ]
      | Neg a -> neg (encode a)
      | (Div (a, b) | Rem (a, b)) as op ->
          let x = encode a and y = encode b in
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
      | Bool true -> Boolean.mk_true context
      | Bool false -> Boolean.mk_false context
      | Ge (a, b) -> Arithmetic.mk_ge context (encode a) (encode b)
      | Gt (a, b) -> Arithmetic.mk_gt context (encode a) (encode b)
      | Eq (a, b) -> Boolean.mk_eq context (encode a) (encode b)
      | Not p -> Boolean.mk_not context (encode p)
      | And (p, q) -> Boolean.mk_and context [ encode p; encode q ]
      | Or (p, q) -> Boolean.mk_or context [ encode p; encode q ]
      | Xor (p, q) -> Boolean.mk_xor context (encode p) (encode q)
      | Implies (guard, body) ->
          let test = encode guard in
          (* The body may contain division defined only on this path. *)
          let outer = !divisors in
          let result = defined_predicate body in
          divisors := outer;
          Boolean.mk_implies context test result
    (* Z3 totalizes division by zero. A Blink predicate must also be
       defined, even if it is negated or compares a term with itself. *)
    and defined_predicate p =
      divisors := [];
      let result = encode p in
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
            let binding (name, Variable (sort, expr)) =
              match Model.eval model expr true with
              | Some n ->
                  let value =
                    match sort with
                    | Integer -> IntValue (Integer.get_big_int n)
                    | Boolean when Boolean.is_true n -> BoolValue true
                    | Boolean when Boolean.is_false n -> BoolValue false
                    | Boolean ->
                        raise
                          (Error ("Invalid Boolean model value for " ^ name))
                  in
                  (name, value)
              | None -> raise (Error ("Missing model value for " ^ name))
            in
            Counterexample (List.map binding (Variables.bindings !variables)))
  with Z3.Error message -> Unknown message

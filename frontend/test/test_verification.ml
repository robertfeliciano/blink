open OUnit2

let test_solver _ =
  let context, solver = Verification.Z3_solver.create () in
  let open Z3 in
  let integer = Arithmetic.Integer.mk_const_s context in
  let a = integer "a" and b = integer "b" in
  let zero = Arithmetic.Integer.mk_numeral_i context 0 in
  let difference = Arithmetic.mk_sub context [ a; b ] in
  (* A negative difference is impossible under a >= b, but possible alone. *)
  Solver.add solver [ Arithmetic.mk_lt context difference zero ];
  assert_equal ~printer:Solver.string_of_status Solver.UNSATISFIABLE
    (Solver.check solver [ Arithmetic.mk_ge context a b ]);
  assert_equal ~printer:Solver.string_of_status Solver.SATISFIABLE
    (Solver.check solver []);
  assert_bool "expected a counterexample"
    (Option.is_some (Solver.get_model solver))

let suite = "Verification" >::: [ "Z3 integer arithmetic" >:: test_solver ]

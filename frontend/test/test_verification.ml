open OUnit2
open Verification.Logic
open Verification.Z3_solver

let a = Var "a"
let b = Var "b"
let goal = Ge (Sub (a, b), Int Z.zero)

let test_difference _ =
  assert_equal Verified (prove { assumptions = [ Ge (a, b) ]; goal });
  match prove { assumptions = []; goal } with
  | Counterexample values ->
      assert_bool "the counterexample must make a - b negative"
        (Z.lt (List.assoc "a" values) (List.assoc "b" values))
  | Verified -> assert_failure "the second proof inherited an assumption"
  | Unknown message -> assert_failure message

let test_integer_precision _ =
  let lower = Z.neg (Z.shift_left Z.one 100) in
  let assumptions = [ Ge (a, Int lower) ] in
  let goal = Ge (a, Int (Z.succ lower)) in
  assert_equal (Counterexample [ ("a", lower) ]) (prove { assumptions; goal })

let suite =
  "Verification"
  >::: [
         "difference with and without a premise" >:: test_difference;
         "exact negative counterexample" >:: test_integer_precision;
       ]

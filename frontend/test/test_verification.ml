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

let refinement source =
  let program =
    Frontend_test_support.parse_exn ("type Test = { v: i64 | " ^ source ^ " };")
  in
  let _, aliases = Typing.Type_aliases.expand program in
  match Hashtbl.find aliases "Test" with
  | _, [ r ] -> r
  | _ -> assert_failure "expected a single predicate"

let test_predicates _ =
  let check source n valid =
    let value = Z.of_int n in
    let goal = Verification.Refinement.obligation (refinement source) value in
    let expected =
      if valid then Verified else Counterexample [ ("v", value) ]
    in
    match goal with
    | Ok obligation -> assert_equal ~msg:source expected (prove obligation)
    | Error msg -> assert_failure msg
  in
  check "v >= 0 and v < 10" 0 true;
  check "v > 0 and v <= 10" 0 false;
  check "not (v != 2) or v > 10" 2 true;
  check "v > 0 xor v == 2" 2 false;
  check "v % 2 == 0" 42 true;
  check "v % 2 == -1" (-3) true;
  check "v % 2 == 1" (-3) false

let test_unsupported _ =
  List.iter
    (fun source ->
      assert_bool source
        (Result.is_error
           (Verification.Refinement.obligation (refinement source) Z.one)))
    [ "v % 0 == 0"; "v % v == 0"; "v + 1 > 0"; "v > 1.5" ]

let suite =
  "Verification"
  >::: [
         "difference with and without a premise" >:: test_difference;
         "exact negative counterexample" >:: test_integer_precision;
         "translate typed predicates" >:: test_predicates;
         "reject unsupported operations" >:: test_unsupported;
       ]

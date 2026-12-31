open OUnit2
open Frontend_test_support

let filename = "contract.bl"

let rejects name expected source =
  name >:: fun _ ->
  assert_program_type_error ~filename ~expected:[ expected ] source

let body source =
  let program, bodies = get_ok (Typing.Type.type_prog (parse_exn source)) in
  match bodies with
  | [ body ] -> (Verification.Pure.collect program, body)
  | _ -> assert_failure "expected one verified function"

let test_entry _ =
  let open Verification in
  let pure, body =
    body
      "fun f(x:i32,ok:bool)=>i32 ensures {ok == (result == x)} {x=0; return x;}"
  in
  let state = Flow.start pure body in
  let _, spec = Option.get body.current_function in
  let updated = Option.get (Flow.block (ref []) state [ List.hd body.steps ]) in
  let input = List.assoc "x" state.entry in
  let bindings = ("result", input) :: updated.entry in
  let goal =
    get_ok (Contract.translate pure bindings (List.hd spec.contract.ensures))
  in
  let ok = Symbolic.boolean (List.assoc "ok" state.entry) in
  assert_equal Z3_solver.Verified
    (Z3_solver.prove { assumptions = [ ok ]; goal });
  let current =
    Flow.read updated (ref Flow.Facts.empty) (List.hd body.parameters)
  in
  assert_bool "assignment changes current binding" (current <> input)

let suite =
  "Contracts"
  >::: [
         "postconditions retain parameter entry values" >:: test_entry;
         accepts ~filename "forward helper and refined result"
           "type N={x:i32|x>=0}; fun f(x:N)=>N requires {ok(x)} ensures \
            {result==x} {return x;} pure fun ok(x:i32)=>bool{return x>=0;}";
         accepts ~filename "contextual result"
           "fun f(result:i32)=>i32{return result;}";
         rejects "result in requires" "Unavailable variable"
           "fun f() => i32 requires {result>0} {return 1;}";
         rejects "void result" "Unavailable variable"
           "fun f() ensures {result>0} {}";
         rejects "global" "Unavailable variable"
           "const n=1; fun f() requires {n>0} {}";
         rejects "ordinary call" "only pure functions"
           "fun ok()=>bool{return true;} fun f() requires {ok()} {}";
         rejects "nonbool" "type bool" "fun f(n:i32) requires {n} {}";
         rejects "invalid prototype" "Mismatched contracts"
           "fun f(n:i32) requires {n>0}; fun f(n:i32) requires {n>=0} {}";
         rejects "pure contract" "Pure functions cannot"
           "pure fun f(n:i32)=>i32 requires {n>0} {return n;}";
         rejects "main" "main cannot" "fun main() requires {false} {}";
         rejects "non-scalar" "integer, char or bool"
           "fun f(x:string) requires {true} {}";
         rejects "generic" "non-generic" "fun f<T>(x:T) requires {true} {}";
         rejects "method" "Methods" "class A {fun f() requires {true} {}}";
         rejects "function value" "only be called directly"
           "fun f(x:i32) requires {x>0} {} fun g(){const cb=f;}";
       ]

open OUnit2
open Frontend_test_support

let filename = "contract.bl"

let rejects name expected source =
  name >:: fun _ ->
  assert_program_type_error ~filename ~expected:[ expected ] source

let suite =
  "Contracts"
  >::: [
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

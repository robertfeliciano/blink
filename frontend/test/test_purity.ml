open OUnit2
open Frontend_test_support

let filename = "pure.bl"

let rejects name expected source =
  name >:: fun _ ->
  assert_program_type_error ~filename ~expected:[ expected ] source

let body name expected stmt =
  rejects name expected ("pure fun f(x: i32) => i32 { " ^ stmt ^ " return x; }")

let test_expand _ =
  let open Verification in
  let open Logic in
  let functions =
    Pure.collect
      (type_program_exn
         {|
    pure fun safe(x:i32) => bool {
      if x == 0 {return true;}
      const q = divide(x);
      return q == 1;
    }
    pure fun divide(y:i32) => i32 {return y / y;}
    pure fun unsafe(x:i32) => bool {const ignored = divide(x); return true;}
  |})
  in
  let check id =
    let arg = Symbolic.Value (Integer, Var (Integer, "input"), None) in
    let result = Pure.expand functions (Hashtbl.find functions id) [ arg ] in
    Z3_solver.prove { assumptions = []; goal = Symbolic.boolean result }
  in
  assert_equal Z3_solver.Verified (check "safe");
  assert_equal
    (Z3_solver.Counterexample [ ("input", IntValue Z.zero) ])
    (check "unsafe")

let suite =
  "Purity"
  >::: [
         "early returns guard nested division" >:: test_expand;
         accepts ~filename "nested forward calls"
           "pure fun f(x:i32) => i32 {return g(g(x));} pure fun g(x:i32) => \
            i32 {return x+1;}";
         rejects "ordinary predicate call" "only pure functions"
           "type N = {x:i32 | ok(x)}; fun ok(x:i32) => bool {return x>0;}";
         rejects "predicate arity" "number of arguments"
           "type N = {x:i32 | ok(x, x)}; pure fun ok(x:i32) => bool {return \
            x>0;}";
         rejects "predicate result" "must have type bool"
           "type N = {x:i32 | id(x)}; pure fun id(x:i32) => i32 {return x;}";
         rejects "self recursion" "f -> f"
           "pure fun f(x:i32) => i32 {if false {return f(x);} return x;}";
         rejects "mutual recursion" "f -> g -> h -> f"
           "pure fun f() => i32 {return g();} pure fun g() => i32 {const \
            x=h(); return x;} pure fun h() => i32 {return f();}";
         rejects "shadowed pure function" "direct"
           "pure fun g() => i32 {return 1;} pure fun f(g:i32) => i32 {return \
            g();}";
         accepts ~filename "scalar aliases and branches"
           {|
    type N = i32;
    pure fun abs(x:N) => N;
    pure fun abs(x:N) => N { const neg = x < 0; if neg {return -x;} return x; }
    fun main() => i32 {return abs(-42);}
  |};
         accepts ~filename "character comparisons"
           "pure fun isDigit(c:char) => bool {return c >= '0' and c <= '9';}";
         body "mutable declaration" "initialized const" "let y = x;";
         body "assignment" "Assignments" "x = 0;";
         body "compound update" "Assignments" "x += 1;";
         body "loop" "Only const" "while false {}";
         body "lambda" "Unsupported expression"
           "const g = fn[]() -> i32 {return 0;};";
         body "array" "Unsupported expression" "const a = [x];";
         body "statement call" "Only const" "f(x);";
         body "unsupported operator" "Unsupported expression" "const y = x & 1;";
         rejects "global" "local constants"
           "const g = 1; pure fun f() => i32 {return g;}";
         rejects "impure call" "only call other pure"
           "fun g() => i32 {return 1;} pure fun f() => i32 {return g();}";
         rejects "function value" "local constants"
           "pure fun f() => i32 {const g = f; return 1;}";
         rejects "void" "return a value" "pure fun f() {}";
         rejects "generic" "non-generic" "pure fun f<T>(x:T) => T {return x;}";
         rejects "method" "Pure methods"
           "class A {pure fun f() => i32 {return 1;}}";
         rejects "external" "Blink host" "@C pure fun f() => i32;";
         rejects "device" "Blink host"
           "enable cuda; @device pure fun f() => i32 {return 1;}";
         rejects "non-scalar" "integer, char or bool"
           "pure fun f(x:string) => i32 {return 1;}";
         rejects "refined signature" "cannot contain refinements"
           "type N = {n:i32 | n>0}; pure fun f(x:N) => i32 {return x;}";
         rejects "ordinary prototype" "agree on purity"
           "fun f() => i32; pure fun f() => i32 {return 1;}";
         rejects "pure prototype" "agree on purity"
           "pure fun f() => i32; fun f() => i32 {return 1;}";
       ]

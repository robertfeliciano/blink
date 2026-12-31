open OUnit2
open Frontend_test_support

let filename = "contract.bl"

let rejects name expected source =
  name >:: fun _ ->
  assert_program_type_error ~filename ~expected:[ expected ] source

let verify source =
  parse_exn ~filename source |> Typing.Type.type_prog |> get_ok
  |> Verification.Flow.check_program

let passes name source = name >:: fun _ -> ignore (get_ok (verify source))

let fails name expected source =
  name >:: fun _ ->
  match verify source with
  | Ok _ -> assert_failure "expected a verification failure"
  | Error e ->
      Test_support.assert_diagnostic expected (Core.Error.to_string_hum e)

let natural = "type Natural={n:i32|n>=0}; "

let sub =
  natural
  ^ "fun sub(a:Natural,b:Natural)=>Natural requires {a>=b} {return a-b;} "

let suite =
  "Contracts"
  >::: [
         passes "matching prototype with forward pure helper"
           "fun f(x:i32)=>i32 requires {ok(x)} ensures {result==x}; pure fun \
            ok(x:i32)=>bool{return x>0;} fun f(x:i32)=>i32 requires {ok(x)} \
            ensures {result==x} {return x;} fun main(){const \
            result=f(42);assert result==42;}";
         passes "saved guard refers to argument at call"
           "fun zero(x:i32)=>bool requires {x>=0} ensures {result==(x==0)} \
            {return x==0;} fun f(x:i32) requires {x>=0} {const y=zero(x); \
            x+=1; if y {assert x==1;}}";
         fails "postcondition cannot follow later writes"
           [ "Assertion failed"; "y = 1"; "x = 2" ]
           "fun f(x:i32)=>i32 requires {x>0} ensures {result==x} {return x;} \
            fun main(){let x=1;const y=f(x); x=2; assert y==x;}";
         passes "assert pure predicate"
           "fun f(x:i32){if x>0 {assert pos(x);} } pure fun \
            pos(x:i32)=>bool{return x>0;}";
         passes "unreachable assertion"
           "fun f(n:i32) requires {n>0} {if n<=0 {assert false;}}";
         fails "stale assertion" [ "Assertion failed" ]
           "fun f(n:i32) requires {n>0} {assert n>0; n=0;assert n>0;}";
         fails "undefined assertion" [ "Assertion failed" ]
           "fun f(n:i32){assert n/n==1;}";
         rejects "assert ordinary call" "only pure"
           "fun ok()=>bool{return true;} fun f(){assert ok();}";
         passes "propagate numeric postcondition"
           "type Answer={x:i32|x==42}; fun twice(x:i32)=>i32 ensures \
            {result==x*2} {return x*2;} fun f()=>Answer {return twice(21);}";
         passes "nested calls and snapshots"
           "fun inc(x:i32)=>i32 ensures {result==x+1} {x+=1;return x;} fun \
            f(n:i32)=>i32 ensures {result==n+2} {return inc(inc(n));}";
         passes "recursive postcondition"
           "fun count(n:i32)=>i32 requires {n>=0} ensures {result==0} {if \
            n==0{return 0;}return count(n-1);}";
         passes "conditional call results"
           "fun pos(n:i32)=>i32 requires {n>=0} ensures {result==n} {return \
            n;} fun f(n:i32)=>i32 ensures {result>=0} {return n>=0 ? pos(n) : \
            pos(-n);}";
         passes "unreachable conditional arm"
           (natural
          ^ "fun pos(n:i32)=>i32 requires {n>0} ensures {result==n} {return \
             n;} fun f(){const x:Natural=true ? pos(1) : pos(0);}");
         fails "fresh call results" [ "Postcondition of f" ]
           "fun any()=>i32 ensures {result>=0} {return 1;} fun f()=>bool \
            ensures {result} {return any()==any();}";
         fails "skipped call cannot establish facts" [ "Postcondition of f" ]
           "fun diverge()=>bool ensures {false} {return diverge();} fun \
            f(b:bool)=>bool ensures {result} {const x=b ? diverge() : false; \
            return x;}";
         fails "wrong frozen argument"
           [ "Postcondition of f"; "x =" ]
           "fun f(x:i32)=>i32 ensures {result==x} {x=0;return x;}";
         fails "second clause and second return"
           [ "Postcondition of f"; "condition at" ]
           "fun f(x:i32)=>i32 ensures {result>=0,result>=x} {if x<0{return \
            -x;}return 0;}";
         passes "unreachable postcondition"
           "fun f(x:i32)=>i32 requires {x>0} ensures {result>0} {if \
            x==0{return 0;}return x;}";
         fails "return refinement remains checked" [ "Natural" ]
           (natural ^ "fun f()=>Natural ensures {result<0} {return -1;}");
         fails "explicit void exit" [ "Postcondition" ]
           "fun f(x:bool) ensures {not x} {if x{return;}}";
         fails "implicit void exit" [ "Postcondition" ]
           "fun f(x:bool) ensures {x} {if x{return;}}";
         passes "guarded calls"
           (sub
          ^ "fun distance(a:Natural,b:Natural)=>Natural {if a>=b {return \
             sub(a,b);} return sub(b,a);}");
         fails "wrong arm"
           [ "Precondition of sub"; "condition at"; "a ="; "b =" ]
           (sub
          ^ "fun bad(a:Natural,b:Natural)=>Natural {if a>=b {return sub(a,b);} \
             return sub(a,b);}");
         fails "bad refined argument" [ "Argument 'b'" ]
           (sub ^ "fun f(){const x=sub(0,-1);}");
         fails "ignored result" [ "Precondition of sub" ]
           (sub ^ "fun f(){sub(1,3);}");
         fails "nested call" [ "Precondition of sub" ]
           (sub ^ "fun f(){const x=sub(5,sub(1,2));}");
         fails "loop rechecks calls" [ "Precondition of test" ]
           "fun test(n:i32)=>bool requires {n>0} {return n>1;} fun f(){let \
            x=1; while test(x){x=0;}}";
         passes "requires multiple clauses"
           (natural
          ^ "fun f(x:i32,y:i32)=>Natural requires {x>=0,y>0} {return x/y;}");
         fails "missing premise" [ "Natural" ]
           (natural
          ^ "fun f(a:i32,b:i32)=>Natural requires {a>=0} {return a-b;}");
         rejects "global" "Unavailable variable"
           "const n=1; fun f() requires {n>0} {}";
         rejects "result in requires" "Unavailable variable"
           "fun f() => i32 requires {result>0} {return 1;}";
         rejects "void result" "Unavailable variable"
           "fun f() ensures {result>0} {}";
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

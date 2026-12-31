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
            ensures {result==x} {return x;} fun main(){const y=f(42);assert \
            y==42;}";
         passes "saved guard refers to argument at call"
           "fun zero(x:i32)=>bool requires {x>=0} ensures {result==(x==0)} \
            {return x==0;} fun f(x:i32) requires {x>=0} {const y=zero(x); \
            x+=1; if y {assert x==1;}}";
         fails "postcondition cannot follow later writes"
           [ "Assertion failed"; "y = 1"; "x = 2" ]
           "fun f(x:i32)=>i32 requires {x>0} ensures {result==x} {return x;} \
            fun main(){let x=1;const y=f(x); x=2; assert y==x;}";
         passes "assert saved result"
           "fun twice(x:i32)=>i32 ensures {result==x*2} {return x*2;} fun \
            f(){const n=twice(21);assert n==42;}";
         passes "assert pure predicate"
           "fun f(x:i32){if x>0 {assert pos(x);} } pure fun \
            pos(x:i32)=>bool{return x>0;}";
         passes "assert before and after assignment"
           "fun f(x:i32) requires {x==1} {assert x==1; x+=1; assert x==2;}";
         passes "unreachable assertion"
           "fun f(n:i32) requires {n>0} {if n<=0 {assert false;}}";
         fails "assertion is a goal"
           [ "Assertion failed"; "n =" ]
           "fun f(n:i32){assert n>0;}";
         fails "stale assertion" [ "Assertion failed" ]
           "fun f(n:i32) requires {n>0} {assert n>0; n=0;assert n>0;}";
         fails "undefined assertion" [ "Assertion failed" ]
           "fun f(n:i32){assert n/n==1;}";
         rejects "assert ordinary call" "only pure"
           "fun ok()=>bool{return true;} fun f(){assert ok();}";
         rejects "assert nonboolean" "type bool" "fun f(){assert 1;}";
         rejects "assert cannot read global" "Unavailable"
           "const g=1; fun f(){assert g==1;}";
         ( "assertions erase" >:: fun _ ->
           let open Typing.Typed_ast in
           match get_ok (verify "fun f(){assert true;}") with
           | Prog (_, [ { body = []; _ } ], _, _, _, _) -> ()
           | _ -> assert_failure "assertion left a runtime statement" );
         passes "propagate numeric postcondition"
           "type Answer={x:i32|x==42}; fun twice(x:i32)=>i32 ensures \
            {result==x*2} {return x*2;} fun f()=>Answer {return twice(21);}";
         passes "nested calls and snapshots"
           "fun inc(x:i32)=>i32 ensures {result==x+1} {x+=1;return x;} fun \
            f(n:i32)=>i32 ensures {result==n+2} {return inc(inc(n));}";
         passes "Boolean call guard"
           (natural
          ^ "fun ok(n:i32)=>bool ensures {result==(n>=0)} {return n>=0;} fun \
             f(n:i32){if ok(n){const x:Natural=n;}}");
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
         fails "postcondition does not expose implementation"
           [ "Postcondition of f" ]
           "fun any()=>i32 ensures {result>=0} {return 1;} fun f()=>i32 \
            ensures {result==1} {return any();}";
         fails "skipped call cannot establish facts" [ "Postcondition of f" ]
           "fun diverge()=>bool ensures {false} {return diverge();} fun \
            f(b:bool)=>bool ensures {result} {const x=b ? diverge() : false; \
            return x;}";
         passes "entry values after write"
           "fun inc(x:i32)=>i32 ensures {result==x+1} {x+=1;return x;}";
         fails "wrong frozen argument"
           [ "Postcondition of f"; "x =" ]
           "fun f(x:i32)=>i32 ensures {result==x} {x=0;return x;}";
         passes "multiple exits"
           (natural
          ^ "fun abs(x:i32)=>Natural ensures {result>=x,result>=0} {if \
             x<0{return -x;}return x;}");
         fails "second clause and second return"
           [ "Postcondition of f"; "condition at" ]
           "fun f(x:i32)=>i32 ensures {result>=0,result>=x} {if x<0{return \
            -x;}return 0;}";
         passes "Boolean result"
           "fun f(x:i32)=>bool ensures {result==(x>0)} {return x>0;}";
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
         passes "conditional call"
           (sub
          ^ "fun f(a:Natural,b:Natural)=>Natural{return a>=b ? sub(a,b) : \
             sub(b,a);}");
         passes "void requires"
           "fun take(b:bool) requires {b} {} fun f(b:bool){if b {take(b);}}";
         fails "loop rechecks calls" [ "Precondition of test" ]
           "fun test(n:i32)=>bool requires {n>0} {return n>1;} fun f(){let \
            x=1; while test(x){x=0;}}";
         passes "precondition relates inputs"
           (natural
          ^ "fun sub(a:Natural,b:Natural)=>Natural requires {a>=b} {return \
             a-b;}");
         passes "requires multiple clauses"
           (natural
          ^ "fun f(x:i32,y:i32)=>Natural requires {x>=0,y>0} {return x/y;}");
         passes "pure guard on Boolean input"
           (natural
          ^ "pure fun ok(x:i32)=>bool{return x>0;} fun \
             f(x:i32,b:bool)=>Natural requires {ok(x)==b} {if b {return x;} \
             return 0;}");
         fails "missing premise" [ "Natural" ]
           (natural
          ^ "fun f(a:i32,b:i32)=>Natural requires {a>=0} {return a-b;}");
         fails "old assumption after write" [ "Natural" ]
           (natural ^ "fun f(x:i32)=>Natural requires {x>0} {x=-1; return x;}");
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

open OUnit2
open Verification.Logic
open Verification.Z3_solver

let a = Var (Integer, "a")
let b = Var (Integer, "b")
let goal = Ge (Sub (a, b), Int Z.zero)

let number name values =
  match List.assoc name values with
  | IntValue n -> n
  | BoolValue _ -> assert_failure ("expected an integer for " ^ name)

let test_boolean_choices _ =
  let flag = Var (Boolean, "flag") in
  let assumptions = [ Eq (flag, Gt (a, Int Z.zero)) ] in
  assert_equal Verified
    (prove { assumptions; goal = Implies (flag, Ge (a, Int Z.one)) });
  assert_equal
    (Counterexample [ ("a", IntValue Z.zero); ("flag", BoolValue false) ])
    (prove { assumptions = Eq (a, Int Z.zero) :: assumptions; goal = flag });
  match prove { assumptions; goal = Var (Boolean, "a") } with
  | Unknown _ -> ()
  | _ -> assert_failure "conflicting sorts must not share a model binding"

let test_difference _ =
  assert_equal Verified (prove { assumptions = [ Ge (a, b) ]; goal });
  match prove { assumptions = []; goal } with
  | Counterexample values ->
      assert_bool "the counterexample must make a - b negative"
        (Z.lt (number "a" values) (number "b" values))
  | Verified -> assert_failure "the second proof inherited an assumption"
  | Unknown message -> assert_failure message

let test_arithmetic _ =
  let int n = Int (Z.of_int n) in
  let check x y q r =
    let assumptions = [ Eq (a, int x); Eq (b, int y) ] in
    let goal =
      And
        ( Eq (Div (a, b), int q),
          And
            (Eq (Rem (a, b), int r), Eq (Add (Mul (b, int q), Neg a), int (-r)))
        )
    in
    assert_equal Verified (prove { assumptions; goal })
  in
  check 7 3 2 1;
  check (-7) 3 (-2) (-1);
  check 7 (-3) (-2) 1;
  check (-7) (-3) 2 (-1);
  List.iter
    (fun expr ->
      match prove { assumptions = []; goal = Eq (expr, expr) } with
      | Counterexample values -> assert_equal Z.zero (number "b" values)
      | _ -> assert_failure "possible zero divisor went unchecked")
    [ Div (a, b); Rem (a, b) ]

let test_integer_precision _ =
  let lower = Z.neg (Z.shift_left Z.one 100) in
  let assumptions = [ Ge (a, Int lower) ] in
  let goal = Ge (a, Int (Z.succ lower)) in
  assert_equal
    (Counterexample [ ("a", IntValue lower) ])
    (prove { assumptions; goal })

let refinement source =
  let program =
    Frontend_test_support.parse_exn ("type Test = { v: i64 | " ^ source ^ " };")
  in
  let _, aliases, _ = Typing.Type_aliases.expand program in
  match Hashtbl.find aliases "Test" with
  | _, [ r ] -> r
  | _ -> assert_failure "expected a single predicate"

let obligation r value =
  let binder = Var (Integer, "v") in
  Verification.Refinement.with_assumptions binder [ Eq (binder, Int value) ] r

let test_predicates _ =
  let check source n valid =
    let value = Z.of_int n in
    let goal = obligation (refinement source) value in
    let expected =
      if valid then Verified else Counterexample [ ("v", IntValue value) ]
    in
    let obligation = Frontend_test_support.get_ok goal in
    assert_equal ~msg:source expected (prove obligation)
  in
  check "v >= 0 and v < 10" 0 true;
  check "v > 0 and v <= 10" 0 false;
  check "not (v != 2) or v > 10" 2 true;
  check "v > 0 xor v == 2" 2 false;
  check "v % 2 == 0" 42 true;
  check "v % 2 == -1" (-3) true;
  check "v % 2 == 1" (-3) false;
  check "v % v == 0" (-3) true;
  check "v % v == 0" 0 false;
  check "v % 0 == 0" 1 false;
  check "-v / 3 == -2" 7 true;
  check "v / -3 == 2" (-7) true

let test_unsupported _ =
  List.iter
    (fun source ->
      assert_bool source
        (Result.is_error (obligation (refinement source) Z.one)))
    [ "(v & 1) == 0"; "v > 1.5" ]

let type_program source =
  Frontend_test_support.parse_exn source
  |> Typing.Type.type_prog |> Frontend_test_support.get_ok

let verify source = Verification.Flow.check_program (type_program source)

let functions body =
  verify
    ({|
  type Natural = { n: i32 | n >= 0 };
  type Positive = { p: Natural | p > 0 };
  type Zero = { z: i32 | z == 0 };
|}
   ^ body)

let valid body = ignore (Frontend_test_support.get_ok (functions body))

let invalid body expected =
  match functions body with
  | Ok _ -> assert_failure ("expected verification failure for " ^ body)
  | Error e ->
      Test_support.assert_diagnostic expected (Core.Error.to_string_hum e)

let test_pure_predicates _ =
  let digits =
    {|
    type Digit = { v:char | isDigit(v) };
    type Byte = char;
    pure fun isDigit(c:Byte) => bool {return between(c, '0', '9');}
    pure fun between(x:Byte, low:Byte, high:Byte) => bool {
      return x >= low and x <= high;
    }
  |}
  in
  valid (digits ^ "fun f() => Digit {return '7';}");
  invalid (digits ^ "fun f() => Digit {return 'a';}") [ "'Digit'" ];
  valid
    (digits
   ^ "type High = {x:char | x >= '0'}; fun f(d:Digit) => High {return d;}");
  valid
    "type N = {x:i32 | positive(inc(x))}; pure fun inc(x:i32)=>i32{return \
     x+1;} pure fun positive(x:i32)=>bool{return x>0;} fun \
     f(x:N)=>Natural{return x;}"

let composition_types =
  {|
  type Negative = { x: i32 | x < 0 };
  type Even = { y: i32 | y % 2 == 0 };
  type PositiveEven = Positive and Even;
  type NonZero = Positive or Negative;
  type Odd = not Even;
  type Either = Positive xor Even;
|}

let test_truth_tables _ =
  let check formula values =
    List.iter2
      (fun n expected ->
        let source =
          Printf.sprintf "%s type Test = %s; fun main() { const x: Test = %d; }"
            composition_types formula n
        in
        if expected then valid source
        else invalid source [ "Failed predicate of 'Test'" ])
      [ -3; -2; 0; 3; 4 ] values
  in
  check "Positive and Even" [ false; false; false; false; true ];
  check "Positive or Even" [ false; true; true; true; true ];
  check "not Even" [ true; false; false; true; false ];
  check "Positive xor Even" [ false; true; true; true; false ];
  check "not (Negative or Zero) and not Even"
    [ false; false; false; true; false ]

let test_negated_inheritance _ =
  let types =
    {|
    type Small = { s: Natural | s <= 10 };
    type Outside = not Small;
    type Large = Outside and Natural;
  |}
  in
  valid (types ^ "fun f() { const a: Outside = -1; const b: Large = 11; }");
  invalid (types ^ "fun f() { const a: Outside = 0; }") [ "'Outside'" ];
  valid (types ^ "fun f(v: Outside) { if v >= 0 { const p: Positive = v; } }")

let test_composed_definedness _ =
  let types = "type Div = { d: i32 | d / d == 1 }; " in
  List.iter
    (fun rhs ->
      invalid
        (types ^ "type Bad = " ^ rhs ^ "; fun f() { const x: Bad = 0; }")
        [ "Failed predicate of 'Bad'" ])
    [ "not Div"; "Zero or Div"; "Zero xor Div" ];
  valid
    (types
   ^ "type Safe = Div and Natural; fun f(n: Safe) { const x: Positive = n; }");
  invalid
    "type Bit = { b: i32 | (b & 1) == 0 }; type T = Zero or Bit; fun f() { \
     const x: T = 0; }"
    [ "Unsupported integer expression" ]

let test_composed_subtyping _ =
  let pass body = valid (composition_types ^ body) in
  let fail body message = invalid (composition_types ^ body) [ message ] in
  pass
    {|
    type Small = { x: PositiveEven | x <= 100 };
    type Copy = Small;
    fun f(n: Copy) => NonZero {
      const p: Positive = n;
      const e: Even = n;
      const bound: Natural = 100 - n;
      return n;
    }
    fun main() { const x: Natural = 42; const result = f(x); }
  |};
  pass "fun f(n: Odd) => NonZero { return n; }";
  pass "fun f(n: NonZero) { const q = 100 / n; const same: Zero = q - q; }";
  pass "fun f(n: Positive) => Either { if n % 2 == 0 { return 0; } return n; }";
  fail "fun f(n: PositiveEven) { const x: Odd = n; }" "'Odd'";
  fail "fun f(n: NonZero) { const p: Positive = n; }" "'Positive'";
  fail
    "type Small = { s: PositiveEven | s <= 100 }; fun f() { const n: Small = \
     3; }"
    "Failed predicate of 'PositiveEven'";
  fail
    "type Small = { s: PositiveEven | s <= 100 }; fun f() { const n: Small = \
     102; }"
    "Failed predicate of 'Small'"

let test_composed_flow _ =
  valid
    (composition_types
   ^ {|
    fun countdown(n: PositiveEven) => PositiveEven {
      while n > 2 { n -= 2; }
      return n;
    }
    fun select(n: Either) => Odd {
      if n > 0 { return n; }
      return 1;
    }
    fun update(n: NonZero) => Natural {
      let value: PositiveEven = 2;
      if n > 0 { value = 4; } else { value += 4; }
      return value - 4;
    }
  |}
    );
  invalid
    (composition_types ^ "fun f() { let n: PositiveEven = 4; n -= 1; }")
    [ "'PositiveEven'"; "n = 4" ];
  invalid
    (composition_types
   ^ "fun f(n: NonZero) { if n > 0 { n = -1; const p: Positive = n; } }")
    [ "'Positive'"; "n = -1" ];
  invalid
    (composition_types ^ "fun f(n: PositiveEven) { while n > 0 { n -= 2; } }")
    [ "'PositiveEven'"; "n = 2" ]

let test_composed_calls _ =
  let declarations =
    composition_types
    ^ {|
    type Pair = PositiveEven;
    fun halve(n: Pair) => Positive;
    fun halve(n: PositiveEven) => Positive { return n / 2; }
    fun twice(n: Positive) => PositiveEven { return n * 2; }
  |}
  in
  valid
    (declarations ^ "fun f(n: Positive) => Positive { return halve(twice(n)); }");
  invalid
    (declarations ^ "fun f() { const x = halve(3); }")
    [ "Argument 'n' of halve"; "'PositiveEven'" ];
  invalid
    (declarations ^ "fun bad(n: Positive) => PositiveEven { return n; }")
    [ "Return value of bad"; "'PositiveEven'" ];
  invalid (declarations ^ "fun f() { const x: Odd = twice(1); }") [ "'Odd'" ]

let test_parameters _ =
  valid "fun f(n: Positive) { const x: Natural = n - 1; }";
  valid "fun f(n: Natural) { if n > 0 { n -= 1; } }";
  valid "fun f(n: Natural) { n = 42; const p: Positive = n; }";
  invalid "fun f(n: Natural) { n -= 1; }" [ "'Natural'"; "n = 0" ];
  invalid "fun f(n: Natural) { const p: Positive = n; }"
    [ "'Positive'"; "n = 0" ];
  invalid "fun f(n: Positive) { while n > 0 { n -= 1; } }"
    [ "'Positive'"; "n = 1" ]

let test_results _ =
  valid "fun decrement(n: Positive) => Natural { return n - 1; }";
  valid "fun clamp(n: i32) => Natural { if n < 0 { return 0; } return n; }";
  valid "fun clamp(n: i32) => Natural { return n >= 0 ? n : 0; }";
  valid "fun f(n: Natural) => Natural { if n < 0 { return -1; } return n; }";
  valid
    "fun f() => Natural { const g = fn[]() -> i32 { return -1; }; return 0; }";
  invalid "fun decrement(n: Natural) => Natural { return n - 1; }"
    [ "Return value of decrement"; "'Natural'"; "n = 0" ];
  invalid "fun bad() => Natural { return -1; }"
    [ "Return value of bad"; "'Natural'" ];
  invalid "fun f(n: i32) => Natural { if n >= 0 { return n; } return -1; }"
    [ "Return value of f" ];
  invalid "fun f(n: i32) => Natural { while n < 0 { return n; } return 0; }"
    [ "Return value of f" ];
  invalid "fun f(n: i32) => Natural { return 4 / n; }" [ "Divisor may be zero" ]

let test_arguments _ =
  let prelude =
    {|
    fun take(n: Positive) {}
    fun test(a: i32, n: Natural) => bool { return n > a; }
  |}
  in
  let pass body = valid (prelude ^ body) in
  let fail body name = invalid (prelude ^ body) [ "Argument 'n' of " ^ name ] in
  pass "fun main() { const a: Natural = 42; take(a); }";
  pass "fun f(n: i32) { if n > 0 { take(n); } }";
  pass "fun f(n: i32) { const x = n >= 0 ? test(0, n) : false; }";
  pass "fun main() { const x = true ? false : test(0, -1); }";
  pass
    "fun id<T>(v: T) => T { return v; } fun f(n: i32) { const x = id(n >= 0 ? \
     test(0, n) : false); }";
  fail
    "fun id<T>(v: T) => T { return v; } fun f() { const x = id(test(0, -1)); }"
    "test";
  pass "fun rec(n: Natural) { if n > 0 { rec(n - 1); } }";
  fail "fun main() { take(0); }" "take";
  fail "fun main() { const unused = test(0, -1); }" "test";
  fail "fun f(n: Natural) { if n > 0 { n = 0; take(n); } }" "take";
  fail "fun f(n: i32) { const x = n < 0 ? test(0, n) : false; }" "test";
  fail "fun f() { let n = 1; while test(0,n) { n = -1; } }" "test";
  fail "fun f() { const g = fn[]() -> i32 { take(0); return 0; }; }" "take";
  fail "fun f() { if test(0, -1) { return; } }" "test";
  fail "fun f() { const a = [test(0, -1)]; }" "test"

let test_call_results _ =
  let prelude =
    {|
    fun prev(n: Positive) => Natural { return n - 1; }
    fun one() => Positive { return 1; }
    fun use(n: Natural) {}
  |}
  in
  let pass body = valid (prelude ^ body) in
  let fail body expected = invalid (prelude ^ body) [ expected ] in
  pass "fun f() => Natural { return prev(one()); }";
  pass "fun f() { const a = prev(42); const x: Zero = a - a; use(a); }";
  pass "fun f() { let n: Natural = 0; n = prev(one()); n += one(); }";
  pass "fun f() { const x: Positive = prev(42) + one(); }";
  pass "fun f() { if one() <= 0 { use(-1); } }";
  pass "fun f(n: Natural) => Natural { if n == 0 { return 0; } return f(n-1); }";
  pass
    "fun f() => Natural { return later(); } fun later() => Positive { return \
     1; }";
  pass "fun f() => Natural { return 10 / one(); }";
  fail "fun f() { const x: Positive = prev(42); }" "'Positive'";
  fail "fun f() { const x: Zero = prev(42) - prev(42); }" "'Zero'";
  fail "fun f() { const x = prev(prev(42)); }" "Argument 'n' of prev";
  fail "fun f() { const x: Natural = prev(0); }" "Argument 'n' of prev";
  fail "fun f() { const one = fn[]() -> i32 {return -1;}; use(one()); }"
    "Argument 'n' of use"

let test_pure_flow _ =
  let helpers =
    {|
    pure fun positive(x:i32) => bool {return x>0;}
    pure fun abs(n:i32) => i32 {
      const neg = n < 0;
      if neg {const y = -n; return y;}
      return n;
    }
    pure fun zero(n:i32) => i32 {return n-n;}
    pure fun ignoreArg(n:i32) => i32 {return 0;}
    fun ordinary() => i32 {return 3;}
    fun use(n:Natural) {}
  |}
  in
  let pass body = valid (helpers ^ body) in
  let fail body message = invalid (helpers ^ body) [ message ] in
  pass "fun f(n:i32) => Natural {use(abs(n)); return abs(n);}";
  pass "fun f(n:i32) {let x:Natural = 0; x = abs(n);}";
  pass "fun f(n:i32) {if positive(n) {const p:Positive=n;}}";
  pass "fun f(n:i32) {const ok=positive(n); if not ok {use(-n);}}";
  pass "fun f() => Zero {return zero(ordinary());}";
  pass "fun f(n:i32) => Zero {return abs(n) - abs(n);}";
  fail "fun f(n:i32) {const ok=positive(n); n=0; if ok {const p:Positive=n;}}"
    "'Positive'";
  fail "fun f(n:i32) => Positive {return abs(n);}" "n = 0";
  fail "fun f(n:i32) => Zero {return ignoreArg(1/n);}" "Divisor may be zero";
  fail "fun f() => Zero {return ordinary()-ordinary();}" "'Zero'";
  fail "fun f() {const abs=fn[]() -> i32 {return -1;}; use(abs());}"
    "Argument 'n' of use"

let test_structure _ =
  let open Typing.Typed_ast in
  let _, bodies =
    type_program
      {|
    type Nat = { v: i32 | v >= 0 };
    fun check<T>(a: T) {
        let x = 1;
        if x > 0 { x = 2; } else { x = 3; }
        while x > 0 { x -= 1; break; }
        const n: Nat = 0;
        let f = fn[]() -> i32 { const n: Nat = 1; return n; };
    }
    fun main() { check(1); }
  |}
  in
  match bodies with
  | [
   { steps = [ Bind (inner, _); Exit `Return ]; _ };
   {
     parameters = [ _ ];
     steps =
       [
         Bind (x, _);
         Branch (_, [ Write (y, Eq, _) ], [ Write (z, Eq, _) ]);
         Loop ([], While_guard _, [ Write (w, MinEq, _); Exit `Break ]);
         Bind (outer, _);
       ];
     _;
   };
  ] ->
      assert_equal [ x.uid; x.uid; x.uid ] [ y.uid; z.uid; w.uid ];
      assert_bool "lambda has its own bindings" (inner.uid <> outer.uid)
  | _ -> assert_failure "expected isolated lambda and specialized function flow"

let test_symbolic _ =
  let program =
    type_program
      {|
    type Small = { v: i32 | v >= 0 and v <= 100 };
    type Natural = { n: i32 | n >= 0 };
    fun main() {
      const a: Small = 10;
      const b: Small = 20;
      const c = a + b;
      const copy = c;
      const d: Natural = copy * 2 + c;
    }|}
  in
  ignore
    (Frontend_test_support.get_ok (Verification.Flow.check_program program));
  match snd program with
  | [ { steps = [ _; _; Bind (c, _); _; _ ]; _ } ] ->
      assert_equal Typing.Typed_ast.(TInt (TSigned Ti32), true) c.binding;
      assert_equal None c.refined
  | _ -> assert_failure "missing intermediate"

let arithmetic_program body =
  verify
    ({|type Natural = { v: i32 | v >= 0 };
            type Small = { v: Natural | v <= 100 };
            type Positive = { v: Natural | v > 0 };
            type Zero = { v: i32 | v == 0 };
            type DoubleSmall = { v: Natural | v + 1 <= 201 };
            fun main() {
              const a: Small = 10;
              const b: Small = 20;
          |}
   ^ body ^ " }")

let accepts body =
  ignore (Frontend_test_support.get_ok (arithmetic_program body))

let rejects body expected =
  match arithmetic_program body with
  | Ok _ -> assert_failure ("expected verification failure for " ^ body)
  | Error error ->
      Test_support.assert_diagnostic expected (Core.Error.to_string_hum error)

let test_arithmetic_proofs _ =
  accepts "const c = a + b; const d: Natural = c * 2;";
  accepts "const c = a + b; const d: DoubleSmall = c;";
  accepts "const c = a; const d: Zero = c - a;";
  accepts "const c = a + b; const d: Zero = c - a - b;";
  accepts "const c: Positive = a * b + 1;";
  accepts "const c = a & b; const d: Positive = a + 1;";
  accepts "const c: Natural = a; const d: Positive = c + 1;";
  accepts "const c: Natural = b - a;";
  accepts "const c: Positive = a * b;";
  accepts "const c = a + b; const d: Small = c;";
  accepts "const c: Natural = a - 1;";
  rejects "const c: Natural = a - b;"
    [ "Expression"; "Natural"; "a = 10"; "b = 20" ];
  rejects "const c: Positive = a * (b - 20);" [ "Expression"; "Positive" ];
  rejects "const c = a * b; const d: Small = c;"
    [ "Failed predicate of 'Small'" ];
  rejects "const c: Natural = a - 11;" [ "Failed predicate of 'Natural'" ];
  rejects "const c = (a + b) as i8; const d: Natural = c;"
    [ "does not satisfy" ];
  accepts "let c = 1; const d: Natural = a + c;"

let test_versions _ =
  accepts "let x = 10; const copy = x; x = -1; const p: Positive = copy;";
  accepts "let x = 0; x = x + 1; const p: Positive = x;";
  accepts "let x = 2; let y = x; x -= 3; const z: Zero = y - x - 3;";
  accepts "let x = 255; x = 1; const n: Positive = x as i8;";
  rejects "let x = 1; x = -1; const p: Positive = x;" [ "Positive" ];
  rejects "let x = 1; x = a & 0; const p: Positive = x;" [ "Positive" ];
  rejects "let x = 1; if a > 0 { x = 0; } const p: Positive = x;" [ "Positive" ];
  rejects "let x = 1; while x > 0 { x = 0; } const p: Positive = x;"
    [ "Positive" ];
  ignore
    (Frontend_test_support.get_ok
       (verify
          "type P = {v:i32 | v > 0}; fun f(n:i32) { n = 1; const p:P = n; }"))

let flow_program body =
  verify
    ({|type Natural = { v: i32 | v >= 0 };
            type Positive = { v: Natural | v > 0 };
            type Zero = { v: i32 | v == 0 };
            type NonZero = { v: i32 | v != 0 };
            fun example(x: i32, y: i32) { |}
   ^ body ^ " }")

let passes body = ignore (Frontend_test_support.get_ok (flow_program body))

let fails body message =
  match flow_program body with
  | Ok _ -> assert_failure ("expected verification failure for " ^ body)
  | Error error ->
      Test_support.assert_diagnostic [ message ]
        (Core.Error.to_string_hum error)

let test_guards _ =
  passes "if x > 0 { const p: Positive = x; }";
  passes "if x < 0 {} else { const n: Natural = x; }";
  passes "if x > y { if y >= 0 { const p: Positive = x; } }";
  passes "if x >= y and y > 0 { const p: Positive = x; }";
  passes "if x < 0 or x > 0 { const n: NonZero = x; }";
  passes "if x != 0 { const q: Positive = x / x; }";
  passes "if x > 0 { const saved = x; x = 0; const p: Positive = saved; }";
  passes "let z = x + 1; if z > 0 { const n: Natural = x; }";
  fails "if x > 0 {} const p: Positive = x;" "Positive";
  fails "if x > 0 {} else { const p: Positive = x; }" "Positive";
  fails "if x > 0 { x = 0; const p: Positive = x; }" "Positive";
  fails "if (x & 1) == 0 { const p: Positive = x; }" "Positive";
  fails "if x / x == 1 { const n: NonZero = x; }" "NonZero";
  fails "const q = x / x; if x != 0 { const p: Positive = q; }"
    "Divisor may be zero"

let test_symbolic_sorts _ =
  let module S = Verification.Symbolic in
  let flag = S.Value (Boolean, Bool true, Some true) in
  let n = S.Value (Integer, Int Z.one, Some Z.one) in
  let rejects f =
    match f () with
    | exception S.Unsupported _ -> ()
    | _ -> assert_failure "expected a sort mismatch"
  in
  rejects (fun () -> S.equation n flag);
  rejects (fun () -> S.merged "mixed" flag n);
  rejects (fun () -> S.integer flag);
  rejects (fun () -> S.boolean n)

let test_boolean_guards _ =
  passes "const ok = x > 0; if ok { const p: Positive = x; }";
  passes "const neg = x < 0; if not neg { const n: Natural = x; }";
  passes
    "const ok = x > 0; const copy = ok; if copy == true { const p: Positive = \
     x; }";
  passes
    "const a = x >= 0; const b = y >= 0; if a and b { const n: Natural = x + \
     y; }";
  passes "const flag = x > 0; if flag != false { const p: Positive = x; }";
  passes "if (x > 0) == (y > 0) { if x > 0 { const p: Positive = y; } }";
  passes
    "const saved = x; const ok = x > 0; x = 0; if ok { const p: Positive = \
     saved; }";
  fails "const ok = x > 0; x = 0; if ok { const p: Positive = x; }" "Positive";
  fails "let ok = x > 0; ok = true; if ok { const p: Positive = x; }" "Positive";
  fails "const ok = x / x == 1; if ok { const p: NonZero = x; }" "NonZero";
  passes "const ok = x != 0; if ok { const p: Positive = x / x; }"

let test_boolean_flow _ =
  valid
    "fun f(flag: bool) { if flag { if not flag { const n: Natural = -1; } } }";
  valid
    "fun f(flag: bool, x: i32) { let ok = false; if flag { ok = x > 0; } else \
     { ok = x > 1; } if ok { const p: Positive = x; } }";
  valid
    "fun f(flag: bool) { let x = 0; if flag { x = 1; } if flag { const p: \
     Positive = x; } }";
  valid
    "fun f(flag: bool) { let x = 0; if flag { x = 1; } flag = not flag; if \
     flag { const n: Zero = x; } }";
  invalid "fun f(flag: bool) { if not flag { const n: Natural = -1 + 0; } }"
    [ "'Natural'" ];
  invalid "fun f(flag: bool, x: i32) { if flag { const n: Natural = x; } }"
    [ "flag = true"; "'Natural'" ];
  fails
    "let ok = true; while x > 0 { ok = false; break; } if not ok { const n: \
     Natural = -1; }"
    "Natural";
  valid
    "fun test() => bool { return true; } fun f() { const a = test(); if a and \
     not a { const n: Natural = -1; } }";
  invalid
    "fun test() => bool { return true; } fun f() { if test() and not test() { \
     const n: Natural = -1; } }"
    [ "'Natural'" ]

let test_conditionals _ =
  passes "const n: Natural = x < 0 ? -x : x;";
  passes "const n: Natural = x == 0 ? 0 : x / x;";
  passes "const n: Natural = x != 0 ? x / x : 0;";
  passes
    "const ok = x == 0 ? false : x / x == 1; if ok { const n: NonZero = x; }";
  fails "const n: Natural = x == 0 ? x / x : 0;" "Divisor may be zero";
  fails "const n: Natural = x / x == 1 ? 0 : 1;" "Divisor may be zero";
  fails "const n: Positive = x >= 0 ? x : -x;" "Positive";
  let zero = Int Z.zero in
  let test = Eq (a, zero) in
  let unsafe = Div (a, a) in
  let prove_term term = prove { assumptions = []; goal = Eq (term, term) } in
  assert_equal Verified (prove_term (Ite (test, zero, unsafe)));
  assert_equal
    (Counterexample [ ("a", IntValue Z.zero) ])
    (prove_term (Ite (test, unsafe, zero)))

let test_joins _ =
  passes "let q = 1 / x; if true { q = 1; } const p: Positive = q;";
  passes "let q = 1 / x; if x != x {} else { q = 1; } const p: Positive = q;";
  fails "let q = 1 / x; if y > 0 { q = 1; } const p: Positive = q;"
    "Divisor may be zero";
  passes "if x < 0 { return; } const n: Natural = x;";
  passes "if x > 0 {} else { return; } const p: Positive = x;";
  passes "if x < 0 { x = 0; } const n: Natural = x;";
  passes "if x > 0 { y = 1; } else { y = 2; } const p: Positive = y;";
  passes
    "if x > 0 { x = 1; y = 2; } else { x = 2; y = 1; } const z: Zero = x + y - \
     3;";
  passes
    "if (x & 1) == 0 { x = 1; y = 2; } else { x = 2; y = 1; } const z: Zero = \
     x + y - 3;";
  passes "if x != 0 { y = x / x; } else { y = 1; } const p: Positive = y;";
  fails "if x != 0 { y = x / x; } else { y = 0; } const p: Positive = y;"
    "Positive";
  passes
    "if x > 0 { if y <= 0 { return; } } else { y = 1; } const p: Positive = y;";
  fails "if x > 0 { y = 1; } const p: Positive = y;" "Positive";
  fails "if x > 0 { y = 1; } else { y = -1; } const n: Natural = y;" "Natural";
  fails "if x > 0 { x = -1; } else { return; } const p: Positive = x;"
    "Positive";
  passes
    (String.concat ""
       (List.init 24 (fun _ -> "if x > 0 { y = 1; } else { y = 2; } "))
    ^ "const p: Positive = y;")

let test_mutable_refinements _ =
  passes "let n: Natural; const z: Zero = n;";
  passes "let n: Natural = 10; n -= 1; const z: Zero = n - 9;";
  passes
    "let n: Natural = 10; n += 2; n *= 3; n /= 2; n %= 5; const z: Zero = n - \
     3;";
  passes "let n: Natural = 10; const old = n; n = 0; const p: Positive = old;";
  passes "if x < 0 { return; } let n: Natural = x; if n > 0 { n -= 1; }";
  passes
    "let n: Natural = 1; if x > 0 { n = x; } else { n = 2; } const p: Positive \
     = n;";
  passes "let n: Natural = 0; if x < 0 and x >= 0 { n = -1; }";
  fails "let n: Positive;" "Positive";
  fails "let n: Natural = -1;" "Natural";
  fails "let n: Natural = 1; n = -1; n = 2;" "Natural";
  fails "let n: Natural = 0; n -= 1;" "Natural";
  fails "let n: Natural = 1; n += -2;" "Natural";
  fails "let n: Positive = 1; n *= 0;" "Positive";
  fails "let n: Natural = 2; n /= x;" "Divisor may be zero";
  fails "let n: Natural = 2; n %= 0;" "Divisor may be zero";
  fails "let n: Natural = 2; n &= 1;" "Unsupported";
  fails "if x < 0 { return; } let n: Natural = x; n -= 1;" "Natural";
  fails "let n: Natural = 10; if x > 0 { n = 0; } const p: Positive = n;"
    "Positive";
  rejects "let n: Small = 0; n -= 1;" [ "Failed predicate of 'Natural'" ]

let test_loops _ =
  passes "let n: Natural = 10; while n > 0 { n -= 1; } const z: Zero = n;";
  passes
    "let n: Natural = 10; const saved = n; while n > 0 { n -= 1; continue; } \
     const p: Positive = saved;";
  passes "let n: Natural = 0; while n > 0 { n -= 1; } const z: Zero = n;";
  passes
    "let n: Natural = 10; while n > 0 { while x > 1 { break; } n -= 1; } const \
     z: Zero = n;";
  passes
    "let n: Natural = 10; while n > 0 { if x > 0 { break; } n -= 1; } const p: \
     Natural = n;";
  passes
    "let n: Natural = 10; for i in 0..5 { if n == 0 { continue; } n -= 1; }";
  passes
    "let n: Natural = 10; let xs = [1,2]; for i in xs { if i > 0 { n += i; } }";
  passes "let n: Natural = 1; for n in 0..2 { n = -1; } const p: Positive = n;";
  fails "let n: Natural = 1; while x > 0 { n -= 1; }" "Natural";
  fails "let n: Natural = 1; while n > 0 { break; } const z: Zero = n;" "Zero";
  fails "let n: Natural = 1; while n > 0 { n = -1; break; }" "Natural";
  fails "let n: Natural = 1; while n > 0 { n = -1; continue; }" "Natural";
  fails "let n = 0; while x > 0 { n = 1; break; } const p: Positive = n;"
    "Positive";
  fails "let n: Natural = 1; for i in 0..3 { n -= 1; }" "Natural";
  fails
    "let n = 1; let xs = [1,2]; for i in xs { n = 0; } const p: Positive = n;"
    "Positive";
  fails
    "let n: Natural = 5; while n > 0 { while x > 0 { n = 0; break; } n -= 1; }"
    "Natural"

let test_flow_diagnostics _ =
  let check body expected forbidden =
    match flow_program body with
    | Ok _ -> assert_failure "expected an invalid write"
    | Error error ->
        Test_support.assert_diagnostic ~forbidden:("$" :: forbidden) expected
          (Core.Error.to_string_hum error)
  in
  check "let n: Natural = 1; n -= 1; n -= 1;"
    [ "Counterexample: n = 0."; "Failed predicate of 'Natural'" ]
    [ "n = 1" ];
  check "let n = 0; const saved = n; n = 1; const p: Positive = saved;"
    [ "saved = 0" ] [ "n = " ];
  check "if x > 0 { y = 1; } else { y = 0; } const p: Positive = y;" [ "y = 0" ]
    [ "y = 1" ];
  check "let n: Natural = 2; n &= 1;" [ "Unsupported" ] [ "Counterexample" ]

let test_division _ =
  accepts "const d: Positive = a + 1; const q: Natural = b / d;";
  accepts "const d = a + 1; const r: Zero = d % d;";
  accepts "const d: Positive = a + 1; const q: Positive = d / d;";
  accepts "const q = -a / -3; const r: Natural = q;";
  accepts "const x = -7; const q: Zero = x / 3 + 2;";
  accepts "const x = -7; const r: Zero = x % -3 + 1;";
  accepts "const unused = b / (a - a); const ok: Natural = a + b;";
  accepts "const q: Positive = b / a;";
  accepts "const r: Zero = b % a;";
  accepts "const q: Positive = a / 2;";
  rejects "const d: Natural = 0; const q: Natural = b / d;"
    [ "Divisor may be zero"; "d = 0" ];
  rejects "const d: Natural = a - 10; const r: Natural = b % d;"
    [ "Divisor may be zero" ];
  rejects "const q = b / (a - a); const d: Zero = q - q;"
    [ "Divisor may be zero" ];
  rejects "const q: Natural = a / (1 / (b + 1));" [ "Divisor may be zero" ];
  rejects "const q: Natural = -a;" [ "Expression"; "Natural" ];
  rejects "const q: Positive = a / 11;" [ "Expression"; "Positive" ]

let test_refined_values _ =
  accepts "const n: Natural = 42; const p: Positive = n;";
  accepts "const n: Natural = 10; const x: Natural = n - 1;";
  accepts
    "const p: Positive = 42; const n: Natural = p; const copy = n; const q: \
     Positive = copy;";
  accepts
    "const n: Natural = a + b; const p: Positive = n; const z: Zero = p - 30;";
  rejects "const n: Natural = 0; const p: Positive = n;"
    [ "does not satisfy refinement 'Positive'"; "n = 0" ];
  rejects "const n: Natural = b - a; const copy = n; const z: Zero = copy;"
    [ "Failed predicate of 'Zero'"; "n = 10" ];
  rejects "const n: Natural = a - b; const p: Positive = n;"
    [ "Failed predicate of 'Natural'" ]

let test_subtyping _ =
  (* Check implication for an arbitrary source value. Adding the initializer
     equation x = 42 here would mask counterexamples such as x = 0. *)
  let implies declarations =
    let _, checks =
      type_program
        (declarations
       ^ "fun main() { const x: Source = 42; const y: Target = x; }")
    in
    match checks with
    | [
     {
       steps =
         [
           Bind ({ refined = Some source; _ }, _);
           Bind ({ refined = Some target; _ }, site);
         ];
       _;
     };
    ] ->
        let module R = Verification.Refinement in
        let facts =
          Frontend_test_support.get_ok (R.input_assumptions [] ("x", source))
        in
        R.check_expression target site.source.loc facts (Var (Integer, "x"))
    | _ -> assert_failure "expected source and target refinements"
  in
  let accepts declarations =
    ignore (Frontend_test_support.get_ok (implies declarations))
  in
  let rejects declarations expected =
    match implies declarations with
    | Ok _ -> assert_failure "expected a counterexample"
    | Error error ->
        Test_support.assert_diagnostic
          ("does not satisfy refinement" :: expected)
          (Core.Error.to_string_hum error)
  in
  accepts
    {|type Source = { p: i32 | p > 0 };
            type Target = { n: i32 | n >= 0 };|};
  rejects
    {|type Source = { n: i32 | n >= 0 };
            type Target = { p: i32 | p > 0 };|}
    [ "Counterexample: x = 0." ];
  accepts
    {|type Natural = { x: i32 | x >= 0 };
            type Small = { y: Natural | y <= 100 };
            type Source = Small;
            type Target = { n: i32 | n >= 0 and n < 101 };|};
  rejects
    {|type Source = { x: i32 | x <= 100 };
            type Natural = { n: i32 | n >= 0 };
            type Target = { p: Natural | p <= 100 };|}
    [ "Failed predicate of 'Natural'" ];
  accepts
    {|type Source = { x: u8 | x % 2 == 0 };
            type Target = { y: i32 | y >= 0 and y < 256 };|};
  accepts
    {|type Source = { x: i8 | x != 0 };
            type Target = { y: i64 | y >= -128 and y <= 127 };|};
  rejects
    {|type Source = { x: i32 | x > 0 };
            type Target = { y: i32 | y % 2 == 0 };|}
    [ "Counterexample" ]

let suite =
  "Verification"
  >::: [
         "Boolean branch choices and typed models" >:: test_boolean_choices;
         "difference with and without a premise" >:: test_difference;
         "signed arithmetic and possible zero divisors" >:: test_arithmetic;
         "exact negative counterexample" >:: test_integer_precision;
         "pure refinement predicates" >:: test_pure_predicates;
         "translate typed predicates" >:: test_predicates;
         "reject unsupported operations" >:: test_unsupported;
         "composed truth tables" >:: test_truth_tables;
         "negate all inherited predicates" >:: test_negated_inheritance;
         "definedness under logical composition" >:: test_composed_definedness;
         "subtyping and further refinement of compositions"
         >:: test_composed_subtyping;
         "composed refinements across paths and writes" >:: test_composed_flow;
         "composed parameter and result contracts" >:: test_composed_calls;
         "assume and preserve parameter refinements" >:: test_parameters;
         "verify every reachable refined return" >:: test_results;
         "check direct arguments at evaluation" >:: test_arguments;
         "expand direct pure calls in flow proofs" >:: test_pure_flow;
         "use fresh modular call results" >:: test_call_results;
         "record verification control flow" >:: test_structure;
         "check each refined write against the previous state"
         >:: test_mutable_refinements;
         "counterexamples use current source names" >:: test_flow_diagnostics;
         "verify arbitrary loop iterations and exits" >:: test_loops;
         "prevent mixing symbolic sorts" >:: test_symbolic_sorts;
         "track saved Boolean guards with their original operands"
         >:: test_boolean_guards;
         "track Boolean parameters, branches, loops and calls"
         >:: test_boolean_flow;
         "conditional values and guarded division" >:: test_conditionals;
         "merge reachable branches and correlated writes" >:: test_joins;
         "scope branch facts to the values tested" >:: test_guards;
         "track mutable value versions" >:: test_versions;
         "track typed arithmetic through immutable locals" >:: test_symbolic;
         "prove arithmetic against inherited refinements"
         >:: test_arithmetic_proofs;
         "verify signed division, remainder and negation" >:: test_division;
         "retain values through refinement annotations" >:: test_refined_values;
         "prove subtyping from source predicates and integer bounds"
         >:: test_subtyping;
       ]

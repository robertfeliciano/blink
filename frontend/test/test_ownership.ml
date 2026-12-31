open OUnit2
open Frontend_test_support
open Ast
module T = Typing.Typed_ast
module D = Desugaring.Desugared_ast

let test_prefixes _ =
  let program =
    parse_exn
      "fun main() {\n\
       let a = unique User {};\n\
       let b = move /* transfer */ a;\n\
       let x = move(1);\n\
       let xs = unique [1, 2];\n\
       let y = unique[0];\n\
       }"
  in
  let functions, _, _, _ = partition_declarations program in
  let init = function
    | { elt = Decl (Ordinary (_, _, Some value, _)); _ } -> value
    | _ -> assert_failure "expected initialized local"
  in
  let main = (List.hd functions).elt in
  match List.map init main.body with
  | [
   { elt = Unique { elt = ObjInit _; _ }; loc };
   { elt = Move { elt = Id "a"; loc = src }; _ };
   { elt = Call ({ elt = Id "move"; _ }, _); _ };
   { elt = Unique { elt = Array ([ _; _ ], true); loc = arr }; _ };
   { elt = Index ({ elt = Id "unique"; _ }, _); _ };
  ] ->
      assert_equal ("", (2, 9), (2, 23)) loc;
      assert_equal ("", (3, 29), (3, 30)) src;
      assert_equal ("", (5, 17), (5, 23)) arr
  | _ -> assert_failure (show_prog program)

let header =
  {|class User {
  let age: i32 = 20;
  fun escape() => User { return this; }
}
fun consume(x: User) {}
fun take(x: Unique<User>) {}
fun read(x: Unique<User>) => i32 { return x.age; }
fun make() => Unique<User> { return unique User {}; }
fun pair(x: Unique<User>, y: Unique<User>) {}
fun later(x: Unique<User>, value: i32) {}
|}

let cuda_header = "enable cuda;\n" ^ header

let checked_exn source =
  get_ok (Ownership.check_program (type_program_exn source))

let assert_checked source = ignore (checked_exn source)

let assert_rejected ?(expected = []) source =
  let filename = "ownership.bl" in
  let message =
    match Typing.Type.type_prog (parse_exn ~filename source) with
    | Error _ as error -> check_error_message ~prefix:"Type Error:" error
    | Ok (typed, _) ->
        check_error_message ~prefix:"Ownership Error:"
          (Ownership.check_program typed)
  in
  Test_support.assert_diagnostic ((filename ^ ":") :: expected) message

let test_host_and_device _ =
  assert_checked
    (cuda_header
   ^ "@device fun helper() {} fun test() { let a = unique User {}; a.age += 1; \
      }")

let local body = "fun test() { let a = unique User {}; " ^ body ^ " }"

let check_errors program cases =
  List.iter
    (fun (body, diagnostic) ->
      assert_rejected ~expected:[ diagnostic ] (program body))
    cases

let test_owner_errors _ =
  check_errors
    (fun body -> header ^ local body)
    [
      ("while true { take(move a); }", "Use of possibly moved owner a");
      ( "while true { let b = move a; break; } take(move a);",
        "Use of moved owner a" );
      ("for i in 0..a.age { take(move a); }", "Use of possibly moved owner a");
      ( "for i in [1,2] { take(move a); if i == 1 { continue; } a = make(); }",
        "Use of possibly moved owner a" );
      ( "while true { while true { take(move a); break; } continue; }",
        "Use of possibly moved owner a" );
      ( "for i in 0..2 { take(move a); break; } take(move a);",
        "Use of possibly moved owner a" );
      ("let b = make(); a = b;", "Use move b");
      ("const b = move a; b = make();", "constant binding");
      ("a += make();", "requires a numeric target");
      ("let b = make(); b = move a; take(move a);", "Use of moved owner a");
      ("take(move a); a = unique User { age = a.age };", "Use of moved owner a");
      ( "take(move a); if true { a = make(); } take(move a);",
        "Use of possibly moved owner a" );
      ( "take(move a); while false { a = make(); } take(move a);",
        "Use of possibly moved owner a" );
    ]

let test_field_errors _ =
  let classes =
    header
    ^ {|
class Root { let child: Unique<Child>; }
class Child { let user: Unique<User>; let xs: Unique<[i32; 2]>; }
fun child() => Unique<Child> {
  return unique Child { user = make(), xs = unique [0, 1] };
}
fun index(r: Unique<Root>) => i32 { return 0; }
|}
  in
  let program body =
    classes ^ "fun test() { let r = unique Root { child = child() }; " ^ body
    ^ " }"
  in
  check_errors program
    [
      ("let x = new Root { child = child() };", "requires unique construction");
      ("let x = unique Root {};", "Missing fields");
      ("let x = r.child.user;", "Cannot copy or move an owned field");
      ("let x = move r.child.user;", "Cannot partially move");
      ("free r.child.xs;", "Cannot copy or move an owned field");
      ("let u = make(); r.child.user = u;", "Use move u");
      ( "let u = make(); r.child.user = move u; take(move u);",
        "Use of moved owner u" );
      ("let x = unique Root { child = move r };", "Expected Unique");
      ( "let b = child(); let x = unique Root { child = move b }; let n = \
         b.user.age;",
        "Use of moved owner b" );
      ("r.child.user.age = index(move r);", "Use of moved owner r");
      ("r.child.xs = unique [index(move r), 0];", "Use of moved owner r");
      ("let x = r.child.xs[index(move r)];", "Use of moved owner r");
      ("for v in r.child.xs { r.child = child(); }", "while iterating");
      ("for v in r.child.xs { r.child.xs = unique [1,2]; }", "while iterating");
      ("for v in r.child.xs { let x = move r; }", "while iterating");
    ];
  assert_checked
    (program "for v in r.child.xs { r.child.user = make(); r.child.xs[0] = v; }");
  assert_rejected ~expected:[ "scalar or owned" ]
    "class A { let x: Unique<B>; } class B { let text = \"x\"; }"

let test_array_errors _ =
  let program body =
    "type Pair = Unique<[i32; 2]>; fun read(x: Pair) => i32 { return x[0]; } "
    ^ "fun test() { let a = unique [1, 2]; " ^ body ^ " }"
  in
  check_errors program
    [
      ("let b: Pair = [1, 2];", "Expected a fresh unique");
      ("let b: Pair = new [1, 2];", "Expected a fresh unique");
      ("let b = unique [];", "Could not infer type of empty array");
      ("a = unique [1];", "Array length mismatch");
      ("let b = unique [[1], [2]];", "require scalar elements");
      ("let b: Unique<[string; 1]> = unique [\"x\"];", "require scalar elements");
      ("let b = a;", "cannot be copied");
      ("free a;", "freed automatically");
      ("let b = move a; a[0] = 1;", "Use of moved owner a");
      ("if true { let b = move a; } let n = a[1];", "possibly moved owner a");
      ("let n = a[read(move a)];", "Use of moved owner a");
      ("a[0] += read(move a);", "Use of moved owner a");
      ("for v in a { a = unique [v, v]; }", "while iterating over it");
      ("for v in a { let n = read(move a); }", "while iterating over it");
    ]

let test_array_types _ =
  let source =
    {|fun pass<T>(a: Unique<[T; 2]>) => Unique<[T; 2]> { return move a; }
fun test() {
  let bytes: Unique<[u8; 2]> = pass(unique [20, 22]);
  let flags = unique [true, false];
  for flag in flags { if flag { bytes[0] += 1; } }
  let other = move flags;
  let values: Unique<[f64; 2]> = unique [1.0, 2.0];
}|}
  in
  assert_checked source

let test_loop_transfers _ =
  List.iter
    (fun body -> assert_checked (header ^ local body))
    [
      "while a.age > 0 { take(move a); a = make(); } take(move a);";
      "take(move a); while true { a = make(); break; } take(move a);";
      "for i in 0..3 { if i == 1 { take(move a); return; } } take(move a);";
      "for i in [1,2] { if i == 1 { let b = move a; a = move b; continue; } } \
       take(move a);";
    ]

let rejected =
  let cases =
    [
      ("implicit argument", "take(a);");
      ("implicit annotated copy", "let b: Unique<User> = a;");
      ("call after move", "take(move a); take(move a);");
      ("double argument", "pair(move a, move a);");
      ("later argument", "later(move a, a.age);");
      ("conditional use", "if true { take(move a); } let age = a.age;");
      ("conditional move", "if true { take(move a); } take(move a);");
      ("store after transfer", "a.age = read(move a);");
      ("non-owning return slot", "let b: User = make();");
      ("uninitialized", "let b: Unique<User>;");
      ("manual adoption", "let b: Unique<User> = new User {};");
      ("null adoption", "let b: Unique<User> = null;");
      ("free returned owner", "free make();");
      ("nested owner", "let b: Unique<Unique<User>> = move a;");
      ("copy", "let b = a;");
      ("raw alias", "let b: User = a;");
      ("typed transfer", "let b: User = move a;");
      ("assignment", "a = new User {};");
      ("free", "free a;");
      ("double move", "let b = move a; let c = move a;");
      ("read after move", "let b = move a; let c = a.age;");
      ("write after move", "let b = move a; a.age += 1;");
      ("free after move", "let b = move a; free a;");
      ("branch transfer", "if true { let b = move a; } take(move a);");
      ("loop shadow", "for a in 0..3 {}");
      ("unmanaged move", "let b = new User {}; let c = move b;");
      ("call", "consume(a);");
      ("method", "let b = a.escape();");
      ("temporary argument", "consume(unique User {});");
      ("moved argument", "consume(move a);");
      ("capture", "let f: () -> i32 = fn[a]() { return a.age; };");
      ("tuple", "let pair = (a, 1);");
      ("array", "let items = [a];");
      ("temporary projection", "let age = (unique User {}).age;");
    ]
  in
  let locals = List.map (fun (name, body) -> (name, local body)) cases in
  let other =
    [
      ( "implicit return",
        "fun test(x: Unique<User>) => Unique<User> { return x; }" );
      ("unmanaged return", "fun test() => Unique<User> { return new User {}; }");
      ("unmanaged argument", "fun test(x: User) { take(x); }");
      ( "mismatched owner",
        "class Other {} fun test(x: Unique<Other>) { take(move x); }" );
      ( "mismatched replacement",
        "class Other {} fun f(x: Unique<User>) { x = unique Other {}; }" );
      ("prototype mismatch", "fun f(x: Unique<User>); fun f(x: User) {}");
      ("duplicate parameters", "fun f(x: Unique<User>, x: Unique<User>) {}");
      ( "captured parameter",
        "fun f(x: Unique<User>) { let cb: () -> i32 = fn[x]() { return x.age; \
         }; }" );
      ("C argument", "@C fun f(x: Unique<User>);");
      ("C result", "@C fun f() => Unique<User>;");
      ("C callback", "@C fun f(cb: (Unique<User>) -> i32);");
      ("device parameter", "@device fun f(x: Unique<User>) {}");
      ("main signature", "fun main(x: Unique<User>) => i32 { return x.age; }");
      ( "owner field default",
        "class Holder { let x: Unique<User> = unique User {}; }" );
      ("scalar", "type Bad = Unique<i32>;");
      ( "invalid alias after inference",
        "class Bad { let s = \"text\"; } type Owner = Unique<Bad>;" );
      ("return", "fun test() => User { let a = unique User {}; return a; }");
      ( "moved return",
        "fun test() => User { let a = unique User {}; return move a; }" );
      ("global", "let a = unique User {};");
      ("field", "class Box { let u = unique User {}; }");
      ( "reference field",
        "class Box { let u = new User {}; } fun test() { let b = unique Box \
         {}; }" );
      ( "array field",
        "class Box { let xs = [1,2]; } fun test() { let b = unique Box {}; }" );
      ("device", "@device fun test() { let a = unique User {}; }");
    ]
  in
  List.map
    (fun (name, source) ->
      name >:: fun _ -> assert_rejected (cuda_header ^ source))
    (locals @ other)

let user_class = "class User { let age: i32 = 1; }\n"

let test_lowering _ =
  let typed =
    checked_exn
      (user_class
     ^ {|fun read() => i32 {
  let a = unique User {};
  let b = move a;
  let c = unique User {};
  return b.age + c.age;
}|}
      )
  in
  let (D.Prog (_, functions, _, _, _, _)) =
    get_ok (Desugaring.Desugar.desugar_prog typed)
  in
  let body = (List.hd functions).body in
  match List.rev body with
  | D.Ret (Some (Id (result, _)))
    :: D.Free [ Id ("c", _); Id ("b", _) ]
    :: D.Decl (temp, _, Util.Gpu.Initialized (Bop _), true)
    :: _ ->
      assert_equal result temp
  | _ -> assert_failure (Desugaring.Pprint_desugared_ast.show_block body)

let test_lexical_scopes _ =
  let typed =
    checked_exn
      (user_class
     ^ {|fun test() {
  let a = unique User {};
  while true {
    let b = unique User {};
    if a.age == 0 { let c = unique User {}; continue; }
    break;
  }
  let b = move a;
}|}
      )
  in
  let (T.Prog (_, functions, _, _, _, _)) = typed in
  match (List.hd functions).body with
  | [ UniqueDecl _; While (_, body); UniqueDecl _; Drop [ Id ("b", _) ] ] -> (
      match body with
      | [ UniqueDecl _; If (_, branch, []); Drop [ Id ("b", _) ]; Break ] -> (
          match branch with
          | [ UniqueDecl _; Drop [ Id ("c", _); Id ("b", _) ]; Continue ] -> ()
          | _ -> assert_failure "continue must drop c, then b")
      | _ -> assert_failure "break must only drop b")
  | _ -> assert_failure (Typing.Pprint_typed_ast.show_typed_program typed)

let test_signature _ =
  let typed =
    checked_exn
      (header
     ^ "fun forward(x: Unique<User>) => Unique<User> { return move x; }")
  in
  let (T.Prog (_, fns, _, _, _, _)) = typed in
  let fn = List.find (fun (fn : T.fdecl) -> fn.fname = "forward") fns in
  let ty = T.TUnique (TRef (RClass "User")) in
  assert_equal [ (ty, "x") ] fn.args;
  assert_equal (T.RetVal ty) fn.frtyp;
  match fn.body with
  | [ T.Ret (Some (Move (OwnerRead ("x", _, _), _))) ] -> ()
  | _ -> assert_failure "the returned owner must leave without a drop"

let test_borrow_rules _ =
  let prelude =
    header
    ^ {|
class Parent { let child: Unique<User>; let values: Unique<[i32; 1]>; }
fun age(x: &User) => i32 { return x.age; }
fun bump(x: &mut User) { x.age += 1; }
fun both(x: &mut User, y: &User) {}
fun two(x: &mut User, y: &mut User) {}
fun set(x: &mut User, n: i32) { x.age = n; }
fun consumeAfter(x: &User, y: Unique<User>) {}
fun update(p: &mut Parent, x: &User) { p.child = make(); }
fun reset(p: &mut Parent) => i32 { p.child = make(); return 1; }
|}
  in
  check_errors
    (fun source -> prelude ^ source)
    [
      ("fun bad(x: &User) { x.age += 1; }", "read-only borrow");
      ("fun bad(p: &Parent) { p.child = make(); }", "read-only borrow");
      ("fun bad(p: &Parent) { p.values[0] = 1; }", "read-only borrow");
      ("fun bad(p: &Parent) { bump(&mut p.child); }", "read-only borrow");
      ("fun bad(x: &User) { let y = x; }", "cannot be copied");
      ("fun bad(x: &mut User) { free x; }", "cannot be freed");
      ("fun bad(x: &User) { let y = move x; }", "unique owner");
      ( "fun bad(x: &User) { let f = fn[x]() -> i32 { return x.age; }; }",
        "cannot be captured" );
      ( "fun bad(x: &User) => &User { return x; }",
        "only allowed on function parameters" );
      ("class Bad { let x: &User; }", "only allowed on function parameters");
      ("fun bad(x: &mut User) { x.escape(); }", "non-class type");
      ("@C fun bad(x: &User);", "@C signatures");
      ("fun bad(x: &i32) {}", "concrete class");
      ( "fun bad(p: Unique<Parent>) { update(&mut p, &p.child); }",
        "Conflicting access" );
      ( "fun bad(p: Unique<Parent>) { p.child.age = reset(&mut p); }",
        "storage is in use" );
      ( "fun bad(p: Unique<Parent>) { for x in p.values { reset(&mut p); } }",
        "storage is in use" );
    ];
  check_errors
    (fun body -> prelude ^ local body)
    [
      ("let b = &a;", "call argument");
      ("age(a);", "borrowed argument");
      ("bump(&a);", "Expected type &mut");
      ("let x = new User {}; age(&x);", "unique class instance");
      ("two(&mut a, &mut a);", "Conflicting access");
      ("both(&mut a, &a);", "Conflicting access");
      ("set(&mut a, a.age);", "Conflicting access");
      ("set(&mut a, age(&a));", "Conflicting access");
      ("consumeAfter(&a, move a);", "Conflicting access");
      ("take(move a); bump(&mut a);", "Use of moved owner a");
      ( "let xs = [move a, make()]; let i = 1; two(&mut xs[0], &mut xs[i]);",
        "Conflicting access" );
    ];
  assert_checked
    (prelude
   ^ {|
fun f(p: Unique<Parent>, q: Unique<Parent>) {
  update(&mut p, &q.child);
  let xs = [make(), make()];
  two(&mut xs[0], &mut xs[1]);
  let t = (make(), make());
  both(&mut t[0], &t[1]);
  bump(&mut p.child);
  let moved = move p;
}
|}
    )

let test_array_borrows _ =
  let prelude =
    {|
type Pair = [i32; 2];
class Box { let values: Unique<Pair>; }
fun first(values: &Pair) => i32 { return values[0]; }
fun read_both(a: &Pair, b: &Pair) => i32 { return first(&a) + first(&b); }
fun bump(values: &mut [i32; 2]) { values[0] += 1; }
fun bump_both(a: &mut Pair, b: &mut Pair) { bump(&mut a); bump(&mut b); }
fun bump_after(a: &Pair, b: &mut Pair) { b[0] += first(&a); }
fun consume(owner: Unique<Pair>) {}
fun consume_after(values: &Pair, owner: Unique<Pair>) {}
fun read_after(values: &Pair, n: i32) {}
fun replace(box: &mut Box) => i32 { box.values = unique [0, 0]; return 0; }
|}
  in
  assert_checked
    (prelude
   ^ {|
fun read(box: Unique<Box>) => i32 {
  return read_both(&box.values, &box.values);
}
fun update(box: &mut Box, other: &mut Pair) {
  bump_both(&mut box.values, &mut other);
}
fun update_all(boxes: Unique<[Unique<Box>; 2]>) {
  for &mut box in boxes { bump(&mut box.values); }
}
|}
    );
  check_errors
    (fun source -> prelude ^ source)
    [
      ("fun bad(xs: &Pair) { xs[0] = 1; }", "read-only borrow");
      ("fun bad(xs: &Pair) { let alias = xs; }", "cannot be copied");
      ("fun bad(xs: &Pair) { bump(&mut xs); }", "read-only borrow");
      ("fun bad(box: &Box) { bump(&mut box.values); }", "read-only borrow");
      ("fun bad(xs: &[string; 2]) {}", "scalar elements");
      ("fun bad(xs: &mut [string; 2]) {}", "scalar elements");
      ("fun bad(xs: Unique<Pair>) { bump(&xs); }", "Expected type &mut");
      ( "fun bad(xs: Unique<[i32; 1]>) { first(&xs); }",
        "Expected type &i32_x_2, received type &i32_x_1" );
      ( "fun bad(xs: Unique<[u32; 2]>) { first(&xs); }",
        "Expected type &i32_x_2, received type &u32_x_2" );
      ("fun bad(xs: Pair) { first(&xs); }", "unique array");
      ( "fun bad(xs: Unique<Pair>) { consume(move xs); first(&xs); }",
        "Use of moved owner xs" );
      ( "fun bad(xs: Unique<Pair>) { consume_after(&xs, move xs); }",
        "Conflicting access" );
      ( "fun bad(xs: Unique<Pair>) { bump_both(&mut xs, &mut xs); }",
        "Conflicting access" );
      ( "fun bad(xs: Unique<Pair>) { bump_after(&xs, &mut xs); }",
        "Conflicting access" );
      ( "fun bad(xs: Unique<Pair>) { for value in xs { bump(&mut xs); } }",
        "storage is in use" );
      ( "fun bad(box: Unique<Box>) { read_after(&box.values, replace(&mut \
         box)); }",
        "Conflicting access" );
    ]

let iteration_prelude =
  header
  ^ {|
type Users = Unique<[Unique<User>; 2]>;
class Group { let users: Users; let other: Unique<User>; }
fun age(u: &User) => i32 { return u.age; }
fun bump(u: &mut User) { u.age += 1; }
fun change(g: &mut Group) {}
|}

let test_owner_array_borrows _ =
  let prelude =
    iteration_prelude
    ^ {|
type Pair = [Unique<User>; 2];
fun inspect(xs: &Pair) => i32 { return age(&xs[0]); }
fun update(xs: &mut Pair) { bump(&mut xs[0]); }
fun both(xs: &mut Pair, user: &User) {}
fun consumeAfter(xs: &Pair, owner: Users) {}
|}
  in
  assert_checked
    (prelude
   ^ {|
fun visit(g: &mut Group) {
  update(&mut g.users);
  both(&mut g.users, &g.other);
  let total = inspect(&g.users);
}
|}
    );
  check_errors
    (fun source -> prelude ^ source)
    [
      ("fun f(xs: &Pair) { xs[0].age += 1; }", "read-only borrow");
      ("fun f(xs: &Pair) { xs[0] = make(); }", "read-only borrow");
      ("fun f(xs: &Pair) { bump(&mut xs[0]); }", "read-only borrow");
      ("fun f(xs: &Pair) { for &mut u in xs {} }", "read-only borrow");
      ("fun f(xs: &mut Pair) { let a = xs[0]; }", "array element");
      ("fun f(xs: &mut Pair) { take(move xs[0]); }", "partially move");
      ("fun f(xs: &mut Pair) { free xs; }", "cannot be freed");
      ("fun f(xs: &mut Pair) { both(&mut xs, &xs[1]); }", "Conflicting access");
      ("fun f(xs: Users) { consumeAfter(&xs, move xs); }", "Conflicting access");
      ( "fun f() { let xs = [make(), make()]; let ys = move xs; update(&mut \
         xs); }",
        "Use of moved owner xs" );
      ("fun f(xs: &[User; 2]) {}", "scalar elements");
      ("fun f(xs: &[(Unique<User>, i32); 2]) {}", "scalar elements");
    ]

let test_borrowed_iteration _ =
  assert_checked
    (iteration_prelude
   ^ {|
fun visit(g: &mut Group) {
  for &u in g.users {
    for &v in g.users { let sum = age(&u) + age(&v) + g.users[0].age; }
    bump(&mut g.other);
  }
  for &mut u in g.users {
    u.age += age(&u);
    bump(&mut u);
    if u.age == 1 { continue; }
    break;
  }
  change(&mut g);
  g.users[1] = make();
}
fun f() {
  let xs = [make(), make()];
  let ys = unique [make(), make()];
  for &mut x in xs {
    for &mut y in ys { y.age += x.age; break; }
    ys[0].age += 1;
  }
  let moved = move xs;
  let heap = move ys;
}
|}
    )

let test_invalid_iteration _ =
  check_errors
    (fun body ->
      iteration_prelude ^ "fun f() { let xs = [make(), make()]; " ^ body ^ " }")
    [
      ("for &x in [1, 2] {}", "array of uniquely owned class");
      ( "let a = [new User {}]; for &mut x in a {}",
        "array of uniquely owned class" );
      ("let a = [(make(), 1)]; for &x in a {}", "array of uniquely owned class");
      ("for &x in xs { x.age += 1; }", "read-only borrow");
      ("for &x in xs { bump(&mut x); }", "read-only borrow");
      ("for &mut x in xs { x = x; }", "constant binding");
      ("for &mut x in xs { let y = x; }", "cannot be copied");
      ("for &mut x in xs { take(move x); }", "unique owner");
      ("for &x in xs { free x; }", "cannot be freed");
      ( "for &x in xs { let f = fn[x]() -> i32 { return x.age; }; }",
        "cannot be captured" );
      ("for &x in xs {} let n = x.age;", "not defined");
      ("for &x in xs { xs[0].age = 0; }", "Conflicting access");
      ("for &x in xs { xs[0] = make(); }", "Conflicting access");
      ("for &x in xs { let i = 1; bump(&mut xs[i]); }", "Conflicting access");
      ( "for &mut x in xs { let n = xs[1].age; }",
        "Conflicting access to xs[1].age while xs[_] is borrowed" );
      ("for &mut x in xs { let n = age(&xs[0]); }", "Conflicting access");
      ("for &mut x in xs { for &y in xs {} }", "Conflicting access");
      ("for &x in xs { for &mut y in xs {} }", "Conflicting access");
      ("for &x in xs { let a = move xs; }", "Conflicting access");
      ("let a = move xs; for &x in xs {}", "Use of moved owner");
    ];
  check_errors
    (fun source -> iteration_prelude ^ source)
    [
      ("fun f(g: &Group) { for &mut u in g.users {} }", "read-only borrow");
      ( "fun f(g: &mut Group) { for &u in g.users { change(&mut g); } }",
        "Conflicting access" );
      ( "fun f(g: Unique<Group>) { for &u in g.users { let a = move g; } }",
        "Conflicting access" );
      ( "fun f(g: Unique<Group>) { for &u in g.users { g.users = unique \
         [make(), make()]; } }",
        "Conflicting access" );
      ( "class Row { let values: Unique<[i32; 2]>; }\n\
        \         fun f(rows: Unique<[Unique<Row>; 2]>) {\n\
        \           for &mut row in rows { for x in rows[0].values {} }\n\
        \         }",
        "Conflicting access to rows[0].values while rows[_] is borrowed" );
      ( "fun f(groups: Unique<[Unique<Group>; 2]>) {\n\
        \           for &mut g in groups {\n\
        \             for &u in g.users { g.users[0].age += 1; }\n\
        \           }\n\
        \         }",
        "Conflicting access" );
    ]

let test_aggregate_rules _ =
  let prelude = header ^ "type Pair = (Unique<User>, i32); " in
  check_errors
    (fun body ->
      prelude ^ "fun f() { let p = (make(), 1); let a = [make()]; " ^ body
      ^ " }")
    [
      ("let q = p;", "Use move p");
      ("let x = p[0];", "tuple element");
      ("let x = move p[0];", "partially move");
      ("let (x, _) = p;", "Use move p");
      ("let (_, n) = move p; let m = p[1];", "Use of moved owner p");
      ("if true { let q = move p; } let x = p[1];", "possibly moved owner p");
      ("let f = fn[p]() -> i32 { return p[1]; };", "cannot be captured");
      ("let b = a;", "Use move a");
      ("let b = a[0];", "array element");
      ("let b = move a[0];", "partially move");
      ("let b = move a; a[0] = make();", "Use of moved owner a");
      ("let b = (move a, 1);", "stack array");
      ("let b = new [make()];", "Use unique");
      ("let b = unique [unique [1]];", "independently owned arrays");
      ("let b: Unique<[Unique<User>; 2]> = unique [];", "must be initialized");
      ("let b: [Unique<User>; 2] = [];", "must be initialized");
      ("for x in a {}", "Iteration would copy");
      ("free a;", "freed automatically");
    ];
  check_errors
    (fun source -> prelude ^ source)
    [
      ("fun escape() => [Unique<User>; 1] { return [make()]; }", "local-only");
      ("fun takeArray(a: [Unique<User>; 1]) {}", "local-only");
      ("class C { let a: [Unique<User>; 1]; }", "local-only");
      ("fun f(p: Pair) { p = move p; }", "into itself");
      ( "class C { let p: Pair; } fun f() { let x = new C { p = (make(), 1) }; }",
        "requires unique construction" );
      ("fun main() => Pair { return (make(), 1); }", "main cannot");
      ("@C fun f(p: Pair);", "@C signatures");
    ]

let test_tuple_flags _ =
  let source =
    header
    ^ {|
fun f(p: (Unique<User>, i32), flag: bool) {
  let always = (make(), 1);
  if flag { let other = move p; }
  p = (make(), 2);
}
|}
  in
  let (T.Prog (_, fns, _, _, _, _)) = checked_exn source in
  let fn = List.find (fun (fn : T.fdecl) -> fn.fname = "f") fns in
  match fn.body with
  | T.Decl (flag, TBool, _, _)
    :: UniqueDecl _
    :: If
         ( _,
           [ UniqueDecl _; SCall _; Assn (Id (a, _), Eq, Bool false, _) ],
           [ Assn (Id (b, _), Eq, Bool true, _) ] )
    :: Decl _
    :: If (Id (guard, _), [ SCall _ ], [])
    :: _ ->
      List.iter (assert_equal flag) [ a; b; guard ]
  | _ ->
      assert_failure "Only the conditionally moved tuple needs a cleanup flag"

let test_destructors _ =
  check_errors Fun.id
    [
      ("class C { fun drop(n: i32) {} }", "fun drop()");
      ("class C<T> { fun drop() => T {} }", "fun drop()");
      ("class C { fun drop() {} fun drop() {} }", "Duplicate class method");
      ("class C { @C fun drop() {} }", "cannot be declared @C");
      ("interface I { fun drop(); }", "reserved for class destruction");
      ( "class C { fun drop() {} } fun f(c: Unique<C>) { c.drop(); }",
        "Cannot call drop explicitly" );
      ( "class C { fun drop() {} } fun f(c: C) { c.drop(); }",
        "Cannot call drop explicitly" );
    ];
  check_errors
    (fun body -> "class C { let tag: i32; fun drop() { " ^ body ^ " } }")
    [
      ("this.drop();", "Cannot call drop explicitly");
      ("free this;", "freed automatically");
      ("let x = this;", "this cannot be copied");
      ("let x = move this;", "Cannot move this");
      ("let f = fn[this]() -> i32 { return this.tag; };", "cannot be captured");
      ("this = unique C { tag = 1 };", "constant binding");
    ];
  assert_checked
    {|
fun drop(n: i32) {}
class Child { let tag: i32; }
class Parent {
  let child: Unique<Child>;
  fun drop() { drop(child.tag); }
}
|}

let test_pass_boundary _ =
  let source =
    user_class
    ^ {|
class Box { let user: Unique<User>; }
fun make() => Unique<Box> { return unique Box { user = unique User {} }; }
fun test() { let b = make(); make(); }
|}
  in
  let typed = type_program_exn source in
  let body (T.Prog (_, fns, _, _, _, _)) =
    let test = List.find (fun (fn : T.fdecl) -> fn.fname = "test") fns in
    (List.length fns, test.body)
  in
  (match body typed with
  | 2, [ UniqueDecl _; SCall (_, _, _, RetVal (TUnique _)) ] -> ()
  | _ ->
      assert_failure "typing should preserve the call without inserting cleanup");
  (match body (get_ok (Ownership.check_program typed)) with
  | ( 3,
      [
        UniqueDecl _;
        SCall (Id (drop, _), [ Call _ ], _, RetVoid);
        SCall (Id (other, _), [ Id ("b", _) ], _, RetVoid);
      ] ) ->
      assert_equal drop other
  | _ -> assert_failure "one generated helper should clean both results");
  assert_program_type_error ~expected:[ "Expected" ]
    (user_class ^ "fun bad(x: Unique<User>) => i32 { return x; }")

let test_ownership_diagnostics _ =
  let check source expected =
    let typed = type_program_exn ~filename:"pass.bl" source in
    let msg =
      check_error_message ~prefix:"Ownership Error:"
        (Ownership.check_program typed)
    in
    Test_support.assert_diagnostic ("pass.bl:" :: expected) msg
  in
  check
    (user_class
   ^ {|
class C { fun bad(x: Unique<User>) { let y = move x; x.age += 1; } }
|}
    )
    [ "Use of moved owner x"; "Moved at" ];
  let lambda = "fn(x: Unique<User>) -> i32 { let y = move x; return x.age; }" in
  List.iter
    (fun source -> check (user_class ^ source) [ "Use of moved owner x" ])
    [
      "fun f() { let cb = " ^ lambda ^ "; }";
      "@inspect(" ^ lambda ^ ") fun f() {}";
      "class C { let callbacks = (" ^ lambda ^ ", 1); }";
    ];
  check
    {|
fun bad<T>(xs: Unique<[T; 1]>) => T { let other = move xs; return xs[0]; }
fun f() => i32 { return bad(unique [42]); }
|}
    [ "Use of moved owner xs"; "While specializing"; "bad<i32>" ]

let suite =
  "unique locals"
  >::: [
         "function borrows" >:: test_borrow_rules;
         "unique array borrows" >:: test_array_borrows;
         "borrowing arrays of owners" >:: test_owner_array_borrows;
         "iteration borrows" >:: test_borrowed_iteration;
         "invalid iteration borrows" >:: test_invalid_iteration;
         "owned aggregate rules" >:: test_aggregate_rules;
         "conditional tuple cleanup flag" >:: test_tuple_flags;
         "destructor rules" >:: test_destructors;
         "type and ownership phase boundary" >:: test_pass_boundary;
         "ownership in concrete bodies" >:: test_ownership_diagnostics;
         "fixed-size array types" >:: test_array_types;
         "owned field safety" >:: test_field_errors;
         "invalid array ownership" >:: test_array_errors;
         "explicit signature and transfer" >:: test_signature;
         "contextual prefixes and locations" >:: test_prefixes;
         "evaluate before reverse cleanup" >:: test_lowering;
         "loop exits and name reuse" >:: test_lexical_scopes;
         "host locals with CUDA enabled" >:: test_host_and_device;
         "loop ownership transfers" >:: test_loop_transfers;
         "invalid owner uses" >:: test_owner_errors;
         "invalid ownership" >::: rejected;
       ]

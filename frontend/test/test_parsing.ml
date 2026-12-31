open OUnit2
open Frontend_test_support
open Ast

let valid_programs =
  [
    ("remainder assignment", "fun f() { let n = 11; n %= 3; }");
    ("minimal function", "fun main() => i32 { return 1; }");
    ("comments", "// before\nfun main() => i32 { /* inside */ return 0; }");
    ( "GPU annotations and coordinate projection",
      "@device fun index() => u32 { return threadIdx.x; }\n\
       export @global fun kernel() { let x = index(); }" );
    ( "kernel transfer lists",
      "@global(out=[result], in=[a, b]) fun kernel(a: [u32; 4], b: [u32; 4], \
       result: [u32; 4]) {}" );
    ( "prototype",
      "@C fun puts(s: string) => i32;\nfun main() => i32 { return 0; }" );
    ( "class and method",
      "class Point {\n  let x: i32 = 0;\n  fun get() => i32 { return x; }\n}" );
    ( "control flow",
      "fun main() => i32 {\n\
      \  let total = 0;\n\
      \  while total < 3 { total += 1; }\n\
      \  for i in 0..3 { total += i; }\n\
      \  return total;\n\
       }" );
    ( "arrays and indexing",
      "fun main() => i32 { let xs = [1, 2, 3]; return xs[1]; }" );
    ( "capturing lambda",
      "fun main() => i32 {\n\
      \  let scale = 4;\n\
      \  let apply: (i32) -> i32 = fn[scale](value) {\n\
      \    return value * scale;\n\
      \  };\n\
      \  return apply(3);\n\
       }" );
    ( "parenthesized function type",
      "fun takesLambda(f: (i32, i32) -> i32, x: u8) => i32 {\n\
      \  return f(10, 10) + (x as i32);\n\
       }" );
    ( "zero-argument function type",
      "fun invoke(f: () -> i32) => i32 { return f(); }" );
  ]

let invalid_programs =
  [
    ("global constant needs an initializer", "const missing: i32;");
    ("broken argument list", "fun main( => i32 { return 1; }");
    ("missing semicolon", "fun main() => i32 { return 1 }");
    ("unclosed block", "fun main() => i32 { return 1;");
    ("invalid declaration", "fun main() => i32 { let = 1; return 0; }");
    ("mut is reserved", "fun main() { let mut = 0; }");
    ("mut cannot name an iterator", "fun f() { for &mut in xs {} }");
    ("shared is reserved", "fun main() { let shared = 1; }");
    ("ranges cannot be borrowed", "fun f() { for &mut i in 0..2 {} }");
    ("iterator must bind a name", "fun f() { for &xs[0] in xs {} }");
    ("shared declarations need a type", "@global fun kernel() { shared tile; }");
    ( "shared declarations have no initializer",
      "@global fun kernel() { shared tile: i32 = 1; }" );
    ("module shared declarations have no initializer", "shared tile: i32 = 1;");
    ( "shared declarations are allowed in module and function scope",
      "class Box { shared tile: i32; }" );
    ( "transfer lists take parameter names",
      "@global(in=[data[0]]) fun kernel(data: [u32; 4]) {}" );
    ( "bracketed function type",
      "fun apply(f: [i32] -> i32) => i32 { return f(1); }" );
  ]

let test_contracts _ =
  let program =
    parse_exn
      "fun f(x:i32) => i32 requires {x>0, x<5,} ensures {result==x} {assert \
       x>0; return x;} fun g() requires {true};"
  in
  (match partition_declarations program with
  | [ f ], [], [ p ], [] -> (
      assert_equal 2 (List.length f.elt.contract.requires);
      assert_equal ("", (1, 31), (1, 34)) (List.hd f.elt.contract.requires).loc;
      assert_equal 1 (List.length f.elt.contract.ensures);
      assert_equal 1 (List.length p.elt.contract.requires);
      match f.elt.body with
      | { elt = Assert _; _ } :: _ -> ()
      | _ -> assert_failure "missing assertion")
  | _ -> assert_failure "missing declarations");
  List.iter assert_parse_error
    [
      "fun f() requires {} {}";
      "fun f() requires {true false} {}";
      "fun f() ensures {true} requires {true} {}";
      "fun f() requires {true} requires {true} {}";
      "fun f(){assert true}";
    ]

let test_pure _ =
  let program =
    parse_exn
      "pure fun f(n: i32) => i32; export inline pure fun f(n: i32) => i32 \
       {return n;} fun g() {}"
  in
  (match partition_declarations program with
  | [ f; g ], [], [ proto ], [] ->
      assert_bool "pure prototype and definition"
        (proto.elt.pure && f.elt.pure && f.elt.inline);
      assert_bool "ordinary function" (not g.elt.pure);
      assert_equal ("", (1, 1), (1, 27)) proto.loc
  | _ -> assert_failure "expected pure function and prototype");
  List.iter assert_parse_error
    [ "pure pure fun f() {}"; "pure let x = 1;"; "fun pure f() {}" ]

let test_valid_program source _ = ignore (parse_exn source)
let test_invalid_program source _ = assert_parse_error source

let test_borrow_prefix _ =
  let functions, _, _, _ =
    partition_declarations
      (parse_exn
         "fun f(a: &[i32; 2], b: &mut [i32; 2]) { g(&a, &mut b, x & mask); }")
  in
  let fn = (List.hd functions).elt in
  let args =
    match fn.body with
    | [ { elt = SCall (_, args); _ } ] -> args
    | _ -> assert_failure "Expected a call"
  in
  match (fn.args, args) with
  | ( [
        (TBorrow (ReadOnly, TRef (RArray _)), "a");
        (TBorrow (Mutable, TRef (RArray _)), "b");
      ],
      [
        { elt = Borrow (ReadOnly, _); _ };
        { elt = Borrow (Mutable, _); loc };
        { elt = Bop (BAnd, _, { elt = Id "mask"; _ }); _ };
      ] ) ->
      assert_equal ("", (1, 47), (1, 53)) loc
  | _ -> assert_failure "Array borrow prefixes must preserve bitwise &"

let test_borrowed_iterators _ =
  let functions, _, _, _ =
    partition_declarations
      (parse_exn
         "fun f() {\n\
          for &user in xs {}\n\
          for &mut x in xs {}\n\
          for value in ys {}\n\
          for i in 0..2 {}\n\
          }")
  in
  match (List.hd functions).elt.body with
  | [
   {
     elt = ForEach (Some { elt = ReadOnly; loc }, { elt = "user"; _ }, _, _);
     _;
   };
   {
     elt =
       ForEach
         (Some { elt = Mutable; loc = prefix }, { elt = "x"; loc = name }, _, _);
     _;
   };
   { elt = ForEach (None, { elt = "value"; _ }, _, _); _ };
   { elt = For ({ elt = "i"; _ }, _, None, _); _ };
  ] ->
      assert_equal ("", (2, 5), (2, 6)) loc;
      assert_equal ("", (3, 5), (3, 9)) prefix;
      assert_equal ("", (3, 10), (3, 11)) name
  | _ -> assert_failure "Expected read-only, mutable, ordinary and range loops"

let test_char_literals _ =
  let prefix = "const letter': char = " in
  let start = String.length prefix + 1 in
  List.iter
    (fun (literal, expected) ->
      let program = parse_exn (prefix ^ literal ^ ";") in
      match partition_declarations program with
      | ( [],
          [],
          [],
          [
            {
              elt =
                Ordinary
                  ("letter'", Some annotation, Some { elt = Char c; loc }, true);
              _;
            };
          ] ) ->
          assert_equal ~printer:(Printf.sprintf "%C") expected c;
          assert_equal (TInt (TUnsigned Tu8)) annotation;
          assert_equal ("", (1, start), (1, start + String.length literal)) loc
      | _ -> assert_failure "Expected a character literal and a char annotation")
    [
      ("'A'", 'A');
      ("' '", ' ');
      ({|'\n'|}, '\n');
      ({|'\r'|}, '\r');
      ({|'\t'|}, '\t');
      ({|'\''|}, '\'');
      ({|'\"'|}, '"');
      ({|'\\'|}, '\\');
      ({|'\0'|}, '\000');
      ({|'\xfF'|}, '\255');
    ]

let test_invalid_char_literals _ =
  List.iter
    (fun literal ->
      let source = "const letter = " ^ literal ^ ";" in
      match Parsing.Parse.parse_prog_diagnostic (Lexing.from_string source) with
      | Ok _ -> assert_failure ("Expected invalid character literal: " ^ literal)
      | Error { loc; message } ->
          assert_equal ("", (1, 16), (1, 17)) loc;
          assert_bool message
            (Core.String.is_substring message
               ~substring:"Invalid character literal"))
    [ "''"; "'AB'"; "'A"; "'\n'"; "'é'"; {|'\q'|}; {|'\xF'|} ]

let test_sync_call _ =
  let program = parse_exn "@global fun kernel() { sync(); }" in
  match partition_declarations program with
  | [ { elt = { body = [ call ]; _ }; _ } ], [], [], [] -> (
      match call.elt with
      | SCall ({ elt = Id "sync"; _ }, []) -> ()
      | _ -> assert_failure "Expected an ordinary call to the identifier sync")
  | _ -> assert_failure "Expected a kernel with one call statement"

let test_shared_declaration _ =
  let program =
    parse_exn
      "@global fun kernel() {\n\
      \  shared tile: [f32; 4];\n\
       }\n\
       export shared module_tile: [f32; 4];"
  in
  match partition_declarations program with
  | ( [
        {
          elt =
            {
              body = [ { elt = Decl (Block_shared (name, annotation)); loc } ];
              _;
            };
          _;
        };
      ],
      [],
      [],
      [ { elt = Block_shared (module_name, module_type); _ } ] ) ->
      assert_equal "tile" name.elt;
      assert_equal "module_tile" module_name.elt;
      assert_equal annotation.elt module_type.elt;
      assert_equal (TRef (RArray (TFloat Tf32, Z.of_int 4))) annotation.elt;
      let _, (statement_line, statement_column), _ = loc in
      let _, (name_line, name_column), _ = name.loc in
      let _, (type_line, type_column), _ = annotation.loc in
      assert_equal (2, 2, 2) (statement_line, name_line, type_line);
      assert_bool "declaration, name, and type have distinct source ranges"
        (statement_column < name_column && name_column < type_column)
  | _ -> assert_failure "Expected a shared array declaration"

let test_top_level_declarations _ =
  let source =
    "fun helper() => void;\n\
     class Box { let value: i32 = 0; }\n\
     fun main() => i32 { return 0; }"
  in
  let functions, classes, prototypes, globals =
    partition_declarations (parse_exn source)
  in
  assert_equal ~printer:string_of_int 1 (List.length functions);
  assert_equal ~printer:string_of_int 1 (List.length classes);
  assert_equal ~printer:string_of_int 1 (List.length prototypes);
  assert_equal [] globals

let test_global_declarations _ =
  let source =
    "let count = 40;\n\
     export const limit: i32 = 100;\n\
     let enabled: bool;\n\
     fun main() => i32 { return count; }"
  in
  match partition_declarations (parse_exn source) with
  | ( [ _ ],
      [],
      [],
      [
        {
          elt = Ordinary ("count", None, Some { elt = Int value; _ }, false);
          _;
        };
        {
          elt = Ordinary ("limit", Some (TInt (TSigned Ti32)), Some _, true);
          loc;
        };
        { elt = Ordinary ("enabled", Some TBool, None, false); _ };
      ] ) ->
      assert_equal (Z.of_int 40) value;
      let _, (line, _), _ = loc in
      assert_equal 2 line
  | _ -> assert_failure "expected global declarations in their own partition"

let test_inline_modifier _ =
  let source =
    "inline fun increment(value: i32) => i32 { return value + 1; }\n\
     fun main() => i32 { return increment(1); }"
  in
  let program = parse_exn source in
  match partition_declarations program with
  | [ inline_function; main ], [], [], [] ->
      assert_bool "inline function should retain its modifier"
        inline_function.elt.inline;
      assert_bool "ordinary function should not be inline" (not main.elt.inline)
  | _ ->
      assert_failure
        (Printf.sprintf "unexpected AST for inline modifier:\n%s"
           (show_prog program))

let test_operator_precedence _ =
  let program = parse_exn "fun main() => i32 { return 2 + 3 * 4; }" in
  match partition_declarations program with
  | [ function_ ], [], [], [] -> (
      match function_.elt.body with
      | [ { elt = Ret (Some expression); _ } ] -> (
          match expression.elt with
          | Bop
              ( Add,
                { elt = Int two; _ },
                {
                  elt = Bop (Mul, { elt = Int three; _ }, { elt = Int four; _ });
                  _;
                } ) ->
              assert_equal (Z.of_int 2) two;
              assert_equal (Z.of_int 3) three;
              assert_equal (Z.of_int 4) four
          | _ ->
              assert_failure "multiplication should bind tighter than addition")
      | _ -> assert_failure "expected a single return statement")
  | _ ->
      assert_failure
        (Printf.sprintf "unexpected AST for precedence test:\n%s"
           (show_prog program))

let returned_expression source =
  let program = parse_exn source in
  match partition_declarations program with
  | [ function_ ], [], [], [] -> (
      match function_.elt.body with
      | [ { elt = Ret (Some expression); _ } ] -> expression.elt
      | _ -> assert_failure "expected a single return statement")
  | _ ->
      assert_failure
        (Printf.sprintf "unexpected expression program:\n%s" (show_prog program))

let test_conditional_expression_shape _ =
  match returned_expression "fun main() => i32 { return true ? 1 : 2; }" with
  | Conditional
      ( { elt = Bool true; _ },
        { elt = Int when_true; _ },
        { elt = Int when_false; _ } ) ->
      assert_equal (Z.of_int 1) when_true;
      assert_equal (Z.of_int 2) when_false
  | _ -> assert_failure "expected a conditional expression"

let test_conditional_precedence _ =
  match
    returned_expression "fun main() => i32 { return 1 < 2 ? 3 + 4 : 5 * 6; }"
  with
  | Conditional
      ( { elt = Bop (Lt, _, _); _ },
        { elt = Bop (Add, _, _); _ },
        { elt = Bop (Mul, _, _); _ } ) ->
      ()
  | _ ->
      assert_failure
        "binary operators should bind more tightly than the conditional \
         operator"

let test_conditional_right_associativity _ =
  match
    returned_expression "fun main() => i32 { return true ? 1 : false ? 2 : 3; }"
  with
  | Conditional
      ( { elt = Bool true; _ },
        { elt = Int one; _ },
        {
          elt =
            Conditional
              ( { elt = Bool false; _ },
                { elt = Int two; _ },
                { elt = Int three; _ } );
          _;
        } ) ->
      assert_equal (Z.of_int 1) one;
      assert_equal (Z.of_int 2) two;
      assert_equal (Z.of_int 3) three
  | _ -> assert_failure "conditional expressions should associate to the right"

let test_numeric_separators _ =
  let integer = returned_expression "fun main() => i32 { return 1_000_000; }" in
  let two_digit_leading_group =
    returned_expression "fun main() => i32 { return 12_345; }"
  in
  let decimal = returned_expression "fun main() => f64 { return 1_000.25; }" in
  let scientific =
    returned_expression "fun main() => f64 { return 1_000e-3; }"
  in
  (match integer with
  | Int value -> assert_equal (Z.of_int 1_000_000) value
  | _ -> assert_failure "expected a separated integer literal");
  (match two_digit_leading_group with
  | Int value -> assert_equal (Z.of_int 12_345) value
  | _ -> assert_failure "expected a two-digit leading group");
  (match decimal with
  | Float value -> assert_equal 1000.25 value
  | _ -> assert_failure "expected a separated decimal literal");
  match scientific with
  | Float value -> assert_equal 1. value
  | _ -> assert_failure "expected a separated scientific literal"

let test_invalid_numeric_separators _ =
  [
    "_100";
    "100_";
    "1__000";
    "12_3_45";
    "1_00";
    "1234_567";
    "1_0000";
    "1_000.25_0";
    "1e1_000";
  ]
  |> List.iter (fun literal ->
      assert_parse_error
        (Printf.sprintf "fun main() => i32 { return %s; }" literal))

let test_error_has_source_position _ =
  match parse "fun main() => i32 {\n  let = 1;\n}" with
  | Ok _ -> assert_failure "expected a parse error"
  | Error error ->
      let message = Core.Error.to_string_hum error in
      assert_bool
        (Printf.sprintf "expected source position in error, got: %s" message)
        (Core.String.is_substring message ~substring:"line 2")

let test_generic_declarations _ =
  let fns, _, pns, _ =
    partition_declarations
      (parse_exn
         "fun identity<T impl Value<i32>>(value: T) => T; inline fun \
          identity<U impl Value<i32>>(value: U) => U { let copy: U = value; \
          return copy; }")
  in
  match (fns, pns) with
  | [ fn ], [ pn ] -> (
      assert_equal [ "U" ] (List.map (fun p -> p.pname.elt) fn.elt.type_params);
      assert_equal [ "T" ] (List.map (fun p -> p.pname.elt) pn.elt.type_params);
      (match (List.hd fn.elt.type_params).bound with
      | Some { elt = TRef (RGeneric (name, [ TInt _ ])); loc } ->
          assert_equal "Value" (show_qualified_name name);
          assert_bool "bound range preserved" (loc <> Util.Range.norange)
      | _ -> assert_failure "expected a located interface bound");
      match (fn.elt.args, fn.elt.body) with
      | ( [ (TParam p, _) ],
          { elt = Decl (Ordinary (_, Some (TParam local), _, _)); _ } :: _ ) ->
          assert_equal "U" p.elt;
          assert_equal "U" local.elt;
          assert_bool "parameter range preserved" (p.loc <> Util.Range.norange)
      | _ -> assert_failure "type parameters were not bound")
  | _ -> assert_failure "generic declarations missing"

let test_generic_parser_boundaries _ =
  List.iter assert_parse_error
    [
      "fun f<>(value: i32) {}";
      "fun f<T,>(value: T) {}";
      "class Box<> {}";
      "fun make<T>(value: T) => T { return new T {}; }";
      "class Box<T,> {}";
      "fun f<T impl>(value: T) {}";
      "fun main() => i32 { return 8 > > 1; }";
      "fun main() => i32 { return 8 > /* gap */ > 1; }";
      "fun main() { identity<i32>(42); }";
    ];
  ignore
    (parse_exn
       "fun f<T>(value: T) => T { return value; } fun main() => i32 { if 1 < 2 \
        and 3 > 2 { return 8 >> 1; } return 1 << 2; }")

let test_kernel_launch_forms _ =
  let statement =
    "  gpu.run<<<blocks, (threads, 2), 0, queue>>>(input, count);"
  in
  let expression = "  let result = kernel<<<grid, block>>>();" in
  let fns, _, _, _ =
    partition_declarations
      (parse_exn
         (String.concat "\n" [ "fun main() {"; statement; expression; "}" ]))
  in
  match (List.hd fns).elt.body with
  | [
   { elt = SLaunch launch; loc = statement_loc };
   {
     elt =
       Decl
         (Ordinary
            ("result", _, Some { elt = Launch init; loc = expression_loc }, _));
     _;
   };
  ] ->
      (match launch.callee.elt with
      | Proj ({ elt = Id "gpu"; _ }, "run") -> ()
      | _ -> assert_failure "Expected a qualified launch target");
      (match launch.configuration with
      | [
       { elt = Id "blocks"; loc };
       { elt = Tuple [ { elt = Id "threads"; _ }; { elt = Int axes; _ } ]; _ };
       { elt = Int bytes; _ };
       { elt = Id "queue"; _ };
      ] ->
          assert_equal (Z.of_int 2) axes;
          assert_equal Z.zero bytes;
          assert_equal ("", (2, 13), (2, 19)) loc
      | _ -> assert_failure "Expected four launch configuration expressions");
      let expressions = List.map (fun node -> node.elt) in
      assert_equal [ Id "input"; Id "count" ] (expressions launch.arguments);
      assert_equal (Id "kernel") init.callee.elt;
      assert_equal [ Id "grid"; Id "block" ] (expressions init.configuration);
      assert_equal [] init.arguments;
      assert_equal ("", (2, 3), (2, 10)) launch.callee.loc;
      assert_equal ("", (2, 3), (2, String.length statement + 1)) statement_loc;
      assert_equal ("", (3, 16), (3, String.length expression)) expression_loc
  | _ -> assert_failure "Expected a launch statement and a launch expression"

let test_kernel_launch_parser_boundaries _ =
  let fns, _, _, _ =
    partition_declarations
      (parse_exn
         {|class Box<T> {}
fun main() {
  let shifted = 32 >>> 1;
  let comparison = 1 < 2 and 3 > 2;
  let box: Box<Box<Box<i32>>> = new Box<Box<Box<i32>>> {};
  kernel<<<pick(new Box<Box<Box<i32>>> {}), (shifted >>> 1)>>>(comparison);
  return 1 + kernel<<<blocks > 0 ? blocks : 1, threads >> 2>>>(shifted) * 2;
}|})
  in
  match List.map (fun node -> node.elt) (List.hd fns).elt.body with
  | [
   Decl (Ordinary ("shifted", _, Some { elt = Bop (Ashr, _, _); _ }, _));
   Decl (Ordinary ("comparison", _, _, _));
   Decl (Ordinary ("box", Some (TRef (RGeneric _)), _, _));
   SLaunch launch;
   Ret (Some { elt = Bop (Add, _, { elt = Bop (Mul, callee, _); _ }); _ });
  ] -> (
      (match launch.configuration with
      | [
       { elt = Call (_, [ { elt = ObjInit _; _ } ]); _ };
       { elt = Bop (Ashr, _, _); _ };
      ] ->
          ()
      | _ ->
          assert_failure
            "Expected a generic construction and a parenthesized shift");
      match callee.elt with
      | Launch
          {
            configuration =
              [
                { elt = Conditional (test, _, _); _ };
                { elt = Bop (Lshr, _, _); _ };
              ];
            _;
          } -> (
          match test.elt with
          | Bop (Gt, _, _) -> ()
          | _ ->
              assert_failure "Expected a comparison in the launch configuration"
          )
      | _ ->
          assert_failure
            "Expected a launch expression inside the multiplication")
  | _ -> assert_failure "Launch syntax changed expression or type boundaries"

let test_invalid_kernel_launch_syntax _ =
  List.iter assert_parse_error
    [
      "fun main() { kernel<<<16, 256>>(); }";
      "fun main() { kernel<< <16, 256>>>(); }";
      "fun main() { kernel<<<16, 256> >>(); }";
      "fun main() { kernel<<<16, 256>>>; }";
      "fun main() { kernel<<<16, 256 >>> 1>>>(); }";
    ]

let suite =
  let valid_tests =
    List.map
      (fun (name, source) -> name >:: test_valid_program source)
      valid_programs
  in
  let invalid_tests =
    List.map
      (fun (name, source) -> name >:: test_invalid_program source)
      invalid_programs
  in
  "Parsing"
  >::: [
         "valid programs" >::: valid_tests;
         "invalid programs" >::: invalid_tests;
         "borrow prefixes and bitwise and" >:: test_borrow_prefix;
         "borrowed iterators and source ranges" >:: test_borrowed_iterators;
         "character literals and source ranges" >:: test_char_literals;
         "invalid character literals" >:: test_invalid_char_literals;
         "shared declaration and source ranges" >:: test_shared_declaration;
         "sync parses as an ordinary call" >:: test_sync_call;
         "generic declarations" >:: test_generic_declarations;
         "generic parser boundaries" >:: test_generic_parser_boundaries;
         "kernel launch forms and source ranges" >:: test_kernel_launch_forms;
         "kernel launch parser boundaries"
         >:: test_kernel_launch_parser_boundaries;
         "invalid kernel launch syntax" >:: test_invalid_kernel_launch_syntax;
         "top-level declarations" >:: test_top_level_declarations;
         "global declarations" >:: test_global_declarations;
         "contract blocks and assertions" >:: test_contracts;
         "pure modifier" >:: test_pure;
         "inline modifier" >:: test_inline_modifier;
         "operator precedence" >:: test_operator_precedence;
         "conditional expression shape" >:: test_conditional_expression_shape;
         "conditional precedence" >:: test_conditional_precedence;
         "conditional right associativity"
         >:: test_conditional_right_associativity;
         "numeric separators" >:: test_numeric_separators;
         "invalid numeric separators" >:: test_invalid_numeric_separators;
         "errors include positions" >:: test_error_has_source_position;
       ]

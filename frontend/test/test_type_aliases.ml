open OUnit2
open Frontend_test_support
open Ast
module T = Typing.Typed_ast

let filename = "aliases.bl"
let parse = parse_exn ~filename
let type_program source = type_program_exn ~filename source

let rejects name substring source =
  name >:: fun _ ->
  assert_program_type_error ~filename ~expected:[ substring ]
    ~forbidden:[ "Internal" ] source

let test_parser _ =
  let program = parse "export type Callback = (i32) -> i32;" in
  match program with
  | Prog
      ( [],
        [ { elt = { declaration = TypeAlias alias; export_loc = Some _ }; _ } ]
      ) ->
      assert_equal "Callback" alias.elt.aname.elt;
      assert_equal None alias.elt.refinement;
      assert_equal ("aliases.bl", (1, 13), (1, 21)) alias.elt.aname.loc;
      assert_equal ("aliases.bl", (1, 24), (1, 36)) alias.elt.target.loc;
      assert_equal
        (AliasType
           (TRef (RFun ([ TInt (TSigned Ti32) ], RetVal (TInt (TSigned Ti32))))))
        alias.elt.target.elt;
      assert_equal ([], [], [], []) (partition_declarations program);
      assert_bool "printer preserves the exported declaration"
        (Core.String.is_prefix (show_prog program)
           ~prefix:"Program{\nexport type Callback = ")
  | _ -> assert_failure "alias declaration or export metadata was lost"

let test_refinement _ =
  let program = parse "export type Natural = { value: i32 | value >= 0 };" in
  match program with
  | Prog
      ( [],
        [ { elt = { declaration = TypeAlias alias; export_loc = Some _ }; _ } ]
      ) ->
      assert_equal "Natural" alias.elt.aname.elt;
      assert_equal (AliasType (TInt (TSigned Ti32))) alias.elt.target.elt;
      assert_equal (filename, (1, 32), (1, 35)) alias.elt.target.loc;
      let refinement = Option.get alias.elt.refinement in
      let { binder; predicate } = refinement.elt in
      assert_equal (filename, (1, 23), (1, 50)) refinement.loc;
      assert_equal "value" binder.elt;
      assert_equal (filename, (1, 25), (1, 30)) binder.loc;
      assert_equal (filename, (1, 38), (1, 48)) predicate.loc;
      Test_support.assert_diagnostic
        [
          "export type Natural = { value: ";
          show_binop Gte;
          "Id(value)";
          "Int(0)";
        ]
        (show_prog program)
  | _ -> assert_failure "expected an exported refinement"

let test_refinement_predicates _ =
  ignore (parse "type Masked = { n: i32 | not ((n | 1) == 3) };");
  let program =
    parse
      {|type Natural = { v: i64 | v >= 0 };
type Positive = { n: Natural | 0 < n };
type Even = { x: i64 | x >= 0 and x % 2 == 0 };|}
  in
  let (Prog (_, declarations)) = program in
  match List.map (fun d -> d.elt.declaration) declarations with
  | [ TypeAlias _; TypeAlias positive; TypeAlias even ] -> (
      (match positive.elt.target.elt with
      | AliasType (TRef (RClass name)) ->
          assert_equal "Natural" (show_qualified_name name)
      | _ -> assert_failure "expected a named base type");
      let refinement = Option.get even.elt.refinement in
      match refinement.elt.predicate.elt with
      | Bop
          ( And,
            { elt = Bop (Gte, _, _); _ },
            { elt = Bop (Eqeq, { elt = Bop (Mod, _, _); _ }, _); _ } ) ->
          ()
      | _ -> assert_failure "wrong predicate precedence")
  | _ -> assert_failure "expected three refinement declarations"

let test_composition _ =
  let program = parse "type T = A or B and not c.C xor D;" in
  let (Prog (_, decls)) = program in
  (match (List.hd decls).elt.declaration with
  | TypeAlias alias -> (
      match alias.elt.target.elt with
      | AliasBinary
          ( TypeOr,
            _,
            {
              elt =
                AliasBinary
                  ( TypeAnd,
                    _,
                    {
                      elt =
                        AliasBinary
                          ( TypeXor,
                            {
                              elt =
                                AliasNot
                                  { elt = AliasType (TRef (RClass name)); _ };
                              _;
                            },
                            _ );
                      _;
                    } );
              _;
            } ) ->
          assert_equal "c.C" (show_qualified_name name);
          assert_equal (filename, (1, 25), (1, 28)) name.loc
      | _ -> assert_failure "unexpected composition precedence")
  | _ -> assert_failure "expected alias");
  Test_support.assert_diagnostic
    [ "type Copy = TRef(RClass(A));" ]
    (show_prog (parse "type Copy = A;"));
  let grouped = parse "type T = not ((A or B) and (C));" in
  Test_support.assert_diagnostic [ "not ((A or B) and C)" ] (show_prog grouped);
  List.iter assert_parse_error
    [
      "type T = A and;";
      "type T = not;";
      "type T = (A or B;";
      "type T = A xor or B;";
    ]

let test_refinement_errors _ =
  List.iter assert_parse_error
    [
      "type Bad = { v: i32 | w >= 0 };";
      "type Bad = { v: i32 | true };";
      "type Bad = { v: i32 | check(v, other) };";
      "type Bad = { v: i32 | check(1) };";
      "type Bad = { v: i32 v >= 0 };";
      "type Bad = { v: i32 | };";
      "type Bad = { v: i32 | v >= 0 }";
    ];
  let source = "type Bad = { x: i32 | x > 0 and y < 8 };" in
  match Parsing.Parse.parse_prog_diagnostic (Lexing.from_string source) with
  | Error diagnostic ->
      assert_equal ("", (1, 33), (1, 34)) diagnostic.loc;
      assert_equal "Parser Error: Expected refinement variable 'x', found 'y'."
        diagnostic.message
  | Ok _ -> assert_failure "unexpected variable in the second comparison"

let test_inherited_predicates _ =
  let source =
    {|type Positive = { n: Count | n > 0 };
type Count = Natural;
type Natural = { v: Number | v >= 0 };
type Number = i64;|}
  in
  ignore (type_program source);
  let _, aliases, _ = Typing.Type_aliases.expand (parse source) in
  let base, predicates = Hashtbl.find aliases "Positive" in
  assert_equal (TInt (TSigned Ti64)) base;
  assert_equal
    [ ("Positive", "n"); ("Natural", "v") ]
    (List.map
       (fun (r : T.refinement) ->
         match r.predicate.elt with
         | Predicate (binder, _) -> (r.alias, binder)
         | _ -> assert_failure "expected a predicate")
       predicates);
  assert_equal [ 1; 3 ]
    (List.map
       (fun (r : T.refinement) ->
         let _, (line, _), _ = r.predicate.loc in
         line)
       predicates)

let test_resolved_composition _ =
  let _, aliases, _ =
    Typing.Type_aliases.expand
      (parse
         {|
    type Small = { s: Both | s < 100 };
    type Both = P and not Odd;
    type P = Positive;
    type Positive = { p: Natural | p > 0 };
    type Natural = { n: i32 | n >= 0 };
    type Odd = { x: i32 | x % 2 != 0 };|})
  in
  let base, clauses = Hashtbl.find aliases "Small" in
  assert_equal (TInt (TSigned Ti32)) base;
  match clauses with
  | [
   { alias = "Small"; _ };
   {
     alias = "Both";
     predicate =
       {
         elt =
           Combine
             ( TypeAnd,
               {
                 elt =
                   Reference
                     [ { alias = "Positive"; _ }; { alias = "Natural"; _ } ];
                 _;
               },
               {
                 elt = Negate { elt = Reference [ { alias = "Odd"; _ } ]; _ };
                 _;
               } );
         _;
       };
   };
  ] ->
      ()
  | _ ->
      assert_failure "composition lost a named operand or inherited predicate"

let test_signature _ =
  let program =
    parse
      {|type Natural = { n: i32 | n >= 0 };
    type Positive = { p: Natural | p > 0 };
    type Alias = Positive;
    fun prev(value: Alias) => Natural;
    fun prev(n: Positive) => Natural { return n - 1; }|}
  in
  let _, _, signatures = Typing.Type_aliases.expand program in
  let signature = Hashtbl.find signatures "prev" in
  let names (r : T.refined_type option) =
    List.map (fun (p : T.refinement) -> p.alias) (Option.get r).predicates
  in
  assert_equal [ "Positive"; "Natural" ]
    (names (List.assoc "n" signature.inputs));
  assert_equal [ "Natural" ] (names signature.output)

let test_parser_boundaries _ =
  List.iter assert_parse_error
    [
      "type Bad = i32";
      "type Bad = void;";
      "type Bad<T> = T;";
      "type Bad = distinct i64;";
      "fun main() { type Local = i32; }";
      "let type = 42;";
    ];
  ignore
    (parse "type Nested = Box<Box<i32>>; type Returning = () -> (i32) -> i32;")

let test_transparency _ =
  let body =
    {|const seed: Number = 40;
fun apply(callback: Callback, value: Number) => Number { return callback(value); }
fun main() => i32 {
  let values: Pair = [seed, 2];
  return values[0] + values[1];
}|}
  in
  let aliases =
    type_program
      ("type Pair = [Number; 2]; type Callback = (Number) -> Number; type \
        Number = i32;" ^ body)
  in
  let expanded =
    type_program
      "const seed: i32 = 40; fun apply(callback: (i32) -> i32, value: i32) => \
       i32 { return callback(value); } fun main() => i32 { let values: [i32; \
       2] = [seed, 2]; return values[0] + values[1]; }"
  in
  assert_equal ~printer:Typing.Pprint_typed_ast.show_typed_program expanded
    aliases;
  let lower program =
    let counter = Desugaring.Desugar_util.counter in
    let previous = !counter in
    Fun.protect
      ~finally:(fun () -> counter := previous)
      (fun () -> get_ok (Desugaring.Desugar.desugar_prog program))
  in
  assert_equal ~printer:Desugaring.Pprint_desugared_ast.show_desugared_program
    (lower expanded) (lower aliases)

let test_generics_and_interfaces _ =
  match
    type_program
      {|type Small = i32;
type IntBox = Box<Small>;
type View = Value<Small>;
interface Value<T> { let value: T; }
class Box<T> impl Value<T> { let value: T; }
class Other impl View { let value: Small; }
fun identity<T>(value: T) => T { return value; }
fun read<T impl View>(value: T) => Small { return value.value; }
fun main() => i32 {
  let box: Box<i32> = new IntBox { value = 40 };
  let same: IntBox = identity(box);
  let view: View = same;
  let other = new Other { value = 2 };
  let result = read(view) + read(other);
  free box, other;
  return result;
}|}
  with
  | T.Prog (_, _, classes, _, _, interfaces) ->
      assert_equal 2 (List.length classes);
      assert_equal 1 (List.length interfaces)

let test_annotations_and_shadowing _ =
  ignore
    (type_program
       {|type T = i32;
type Callback = (T) -> T;
type Thing = Box;
class Box { let value: T; }
fun identity<T>(value: T) => T { return value; }
fun main() => i32 {
  let T = 40;
  let box: Thing = new Thing { value = T };
  let f: Callback = fn[box](x: T) -> T { let y: T = identity(x); return box.value + y; };
  let result = f(2);
  free f, box;
  return result;
}|})

let suite =
  "Type aliases"
  >::: [
         "parser and ranges" >:: test_parser;
         "composition precedence, grouping and ranges" >:: test_composition;
         "refinement syntax and ranges" >:: test_refinement;
         "refinement bases and precedence" >:: test_refinement_predicates;
         "refinement diagnostics" >:: test_refinement_errors;
         "inherited predicates through aliases" >:: test_inherited_predicates;
         rejects "non-boolean predicate" "must have type bool"
           "type Invalid = { v: i32 | v + 1 };";
         rejects "invalid predicate operands" "non-bool arguments"
           "type Invalid = { v: i32 | v and true };";
         rejects "non-integer base" "integer base type"
           "type Invalid = { v: bool | v };";
         rejects "refinement cycle" "Cyclic type alias"
           "type A = { v: B | v > 0 }; type B = A;";
         rejects "nested constraint cannot be erased" "Refinement types"
           "type Natural = { v: i32 | v >= 0 }; type Pair = (Natural, i32);";
         accepts ~filename "mutable refined local"
           "type N = { v: i32 | v >= 0 }; fun main() { let x: N = 1; x += 2; }";
         rejects "refined constant stays immutable" "constant binding"
           "type N = { v: i32 | v >= 0 }; fun main() { const x: N = 1; x = 2; }";
         rejects "mutable global" "local integer"
           "type N = { v: i32 | v >= 0 }; let x: N = 1;";
         rejects "module constant" "local integer"
           "type N = { v: i32 | v >= 0 }; const x: N = 1;";
         "resolve composed and inherited aliases" >:: test_resolved_composition;
         rejects "composition cycle" "Cyclic type alias"
           "type A = not B; type B = C or A; type C = { n: i32 | n > 0 };";
         rejects "different widths" "Expected i32, found i64"
           "type A = { x: i32 | x > 0 }; type B = { y: i64 | y > 0 }; type C = \
            A or B;";
         rejects "different signedness" "Expected i32, found u32"
           "type A = { x: i32 | x > 0 }; type B = { y: u32 | y > 0 }; type C = \
            A xor B;";
         rejects "plain alias operand" "named integer refinement"
           "type I = i32; type C = not I;";
         rejects "plain base operand" "named integer refinement"
           "type A = { x: i32 | x > 0 }; type C = A and i32;";
         rejects "unknown refinement" "found Missing" "type C = not Missing;";
         "refined signature" >:: test_signature;
         rejects "incompatible composite prototypes" "Mismatched refinements"
           "type A = { v: i32 | v >= 0 }; type B = { v: i32 | v < 5 }; type C \
            = A and B; type D = A or B; fun f(n: C); fun f(n: D) {}";
         rejects "parameter mismatch" "Mismatched refinements"
           "type N = { v: i32 | v >= 0 }; fun f(n: i32); fun f(n: N) {}";
         rejects "result mismatch" "Mismatched refinements"
           "type N = { v: i32 | v >= 0 }; fun f() => N; fun f() => i32 {return \
            -1;}";
         rejects "external signature" "Blink host function"
           "type N = { v: i32 | v >= 0 }; @C fun f(n: N);";
         rejects "generic signature" "non-generic"
           "type N = { v: i32 | v >= 0 }; fun f<T>(n: N, x: T) {}";
         rejects "duplicate parameter name" "distinct parameter names"
           "type N = { v: i32 | v >= 0 }; fun f(n: N, n: i32) {}";
         rejects "refined function value" "only be called directly"
           "type N = { v: i32 | v >= 0 }; fun f(n: N) {} fun main() { const \
            callback = f; }";
         rejects "main input" "main cannot require"
           "type N = { v: i32 | v >= 0 }; fun main(n: N) {}";
         rejects "cast" "local integer"
           "type N = { v: i32 | v >= 0 }; fun main() { const x = 1 as N; }";
         rejects "GPU local" "host-only"
           "enable cuda; type N = { v: i32 | v >= 0 }; @global fun f() { const \
            x: N = 0; }";
         "parser boundaries" >:: test_parser_boundaries;
         "typed and lowered transparency" >:: test_transparency;
         "nominal generics and interface bounds"
         >:: test_generics_and_interfaces;
         "nested annotations and parameter shadowing"
         >:: test_annotations_and_shadowing;
         rejects "direct cycle" "Cyclic type alias: A -> A" "type A = A;";
         rejects "nested cycle" "A -> B -> A"
           "type A = [B; 2]; type B = (A) -> i32;";
         rejects "cycle through generic argument" "Cyclic type alias"
           "class Box<T> { let value: T; } type A = Box<A>;";
         rejects "unknown unused alias" "class undefined"
           "type Unused = Missing;";
         rejects "unknown nested type" "class undefined"
           "type Unused = (i32) -> [Missing; 2];";
         rejects "free parameter" "class undefined"
           "type Unused = T; fun identity<T>(value: T) => T { return value; }";
         rejects "duplicate alias" "Duplicate type alias"
           "type A = i32; type A = i64;";
         rejects "class collision" "Duplicate declaration"
           "class A {} type A = i32;";
         rejects "function collision" "Duplicate declaration"
           "type A = i32; fun A() {}";
         rejects "global collision" "Duplicate declaration"
           "let A = 0; type A = i32;";
         rejects "alias application" "does not accept type arguments"
           "type A = i32; fun f(value: A<i32>) {}";
         rejects "missing generic arguments" "requires type arguments"
           "class Box<T> {} type A = Box;";
         rejects "extra generic arguments" "expects 1 type arguments"
           "class Box<T> {} type A = Box<i32, i64>;";
         rejects "invalid unused bound" "does not satisfy interface constraint"
           "interface Value {} class Box<T impl Value> {} type Bad = Box<i32>;";
         rejects "construct scalar" "Object construction requires a class type"
           "type A = i32; fun main() { let value = new A {}; }";
         rejects "construct array" "Object construction requires a class type"
           "type A = [i32; 1]; fun main() { let value = new A {}; }";
         rejects "construct interface" "Cannot construct interface"
           "interface Value {} type A = Value; fun main() { let value = new A \
            {}; }";
         rejects "implement scalar"
           "Expected a concrete interface implementation type"
           "type A = i32; class Box impl A {}";
         rejects "scalar bound" "constraint must be an interface"
           "type A = i32; fun f<T impl A>(value: T) {}";
         rejects "literal range" "256"
           "type Byte = u8; fun main() { let value: Byte = 256; }";
         rejects "function cast stays prohibited"
           "Cannot cast functions/lambdas"
           "type Callback = (i32) -> i32; fun f(x: i32) => i32 { return x; } \
            fun main() { let value = f as Callback; }";
         rejects "function field stays prohibited"
           "Lambdas not allowed at class field level"
           "type Callback = (i32) -> i32; class Box { let callback: Callback; }";
         rejects "aggregate global stays prohibited"
           "Globals currently support only"
           "type Values = [i32; 1]; let values: Values = [42];";
       ]

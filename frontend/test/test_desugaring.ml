open OUnit2
open Typing.Typed_ast
module Desugar = Desugaring.Desugar
module DA = Desugaring.Desugared_ast
module Printer = Desugaring.Pprint_desugared_ast

let int_ty = TInt (TSigned Ti32)
let int value = Int (Z.of_int value, TSigned Ti32)
let optimization_level = Util.Optimization_level.O0

let function_program body =
  Prog
    ( optimization_level,
      [
        {
          annotations = [];
          execution_space = Util.Gpu.Host;
          frtyp = RetVoid;
          fname = "test";
          args = [];
          body;
          inline = false;
        };
      ],
      [],
      [],
      [],
      [] )

let desugar_exn program =
  match Desugar.desugar_prog program with
  | Ok program -> program
  | Error error ->
      assert_failure
        (Printf.sprintf "desugaring failed: %s"
           (Core.Error.to_string_hum error))

let only_function_body = function
  | DA.Prog (_, [ fn ], [], [], [], []) -> fn.body
  | program ->
      assert_failure
        (Printf.sprintf "expected one function and no declarations:\n%s"
           (Printer.show_desugared_program program))

let test_compound_assignment _ =
  let lhs = Id ("x", int_ty) in
  let program = function_program [ Assn (lhs, PluEq, int 1, int_ty) ] in
  match desugar_exn program |> only_function_body with
  | [ DA.Assn (DA.Id ("x", _), DA.Bop (DA.Add, DA.Id ("x", _), _, _), _) ] -> ()
  | body ->
      assert_failure
        (Printf.sprintf "compound assignment was not lowered:\n%s"
           (Printer.show_block body))

let test_projected_call _ =
  let arg_types = [ int_ty ] in
  let call =
    SCall
      ( Proj
          ( Id ("box", TRef (RClass "Box")),
            "set",
            "Box",
            TRef (RFun (arg_types, RetVoid)) ),
        [ int 2 ],
        arg_types,
        RetVoid )
  in
  match desugar_exn (function_program [ call ]) |> only_function_body with
  | [ DA.SCall (name, [ DA.Id ("box", _); DA.Int ("2", _) ]) ] ->
      assert_bool "method name should be mangled" (name <> "set")
  | body ->
      assert_failure
        (Printf.sprintf "projected call was not lowered:\n%s"
           (Printer.show_block body))

let test_for_loop _ =
  let loop =
    For
      ( "i",
        int 0,
        int 4,
        false,
        int 1,
        int_ty,
        [ Assn (Id ("total", int_ty), PluEq, Id ("i", int_ty), int_ty) ] )
  in
  match desugar_exn (function_program [ loop ]) |> only_function_body with
  | [
   DA.Decl ("%step", _, _, true); DA.Decl ("i", _, _, false); DA.If (_, _, _);
  ] ->
      ()
  | body ->
      assert_failure
        (Printf.sprintf "for loop was not lowered:\n%s"
           (Printer.show_block body))

let test_array_foreach _ =
  let array_ty = TRef (RArray (int_ty, 2)) in
  let collection = Array ([ int 3; int 5 ], array_ty, false) in
  let loop = ForEach ("item", collection, array_ty, []) in
  match desugar_exn (function_program [ loop ]) |> only_function_body with
  | [ DA.Decl _; DA.Decl _; DA.While (_, [ DA.Decl _; DA.Assn _ ]) ] -> ()
  | body ->
      assert_failure
        (Printf.sprintf "array foreach was not lowered:\n%s"
           (Printer.show_block body))

let test_class_method_extraction _ =
  let field = { fieldName = "value"; ftyp = int_ty; init = int 7 } in
  let method_ =
    {
      annotations = [];
      execution_space = Util.Gpu.Host;
      frtyp = RetVal int_ty;
      fname = "get";
      args = [];
      body = [ Ret (Some (Id ("value", int_ty))) ];
      inline = false;
    }
  in
  let class_ =
    {
      annotations = [];
      cname = "Box";
      impls = [];
      fields = [ field ];
      methods = [ method_ ];
    }
  in
  match desugar_exn (Prog (optimization_level, [], [ class_ ], [], [], [])) with
  | DA.Prog
      ( _,
        [ { fname; args = [ (DA.TRef (DA.RClass "Box"), "this") ]; _ } ],
        [
          {
            cname = "Box";
            fields = [ { fieldName = "value"; _ } ];
            impls = [];
            _;
          };
        ],
        [],
        [],
        [] ) ->
      assert_bool "method name should be mangled" (fname <> "get")
  | program ->
      assert_failure
        (Printf.sprintf "class was not split into struct and method:\n%s"
           (Printer.show_desugared_program program))

let parse_and_type_exn source =
  let ast =
    match Parsing.Parse.parse_prog (Lexing.from_string source) with
    | Ok ast -> ast
    | Error error ->
        assert_failure
          (Printf.sprintf "test fixture did not parse: %s"
             (Core.Error.to_string_hum error))
  in
  match Typing.Type.type_prog ast with
  | Ok program -> program
  | Error error ->
      assert_failure
        (Printf.sprintf "test fixture did not type-check: %s"
           (Core.Error.to_string_hum error))

let test_concrete_method_call_targets _ =
  let source =
    {|class Box {
  let value: i32 = 0;
  fun set(first: i32, second: i32) => void { value = first + second; }
  fun add(amount: i32) => i32 { value += amount; return value; }
}
fun main() => i32 {
  let box = new Box {}; box.set(10, 20); box.add(10); return box.add(2);
}|}
  in
  let (DA.Prog (_, functions, _, _, _, _)) =
    parse_and_type_exn source |> desugar_exn
  in
  let main = List.find (fun (fn : DA.fdecl) -> fn.fname = "main") functions in
  let void_method =
    List.find (fun (fn : DA.fdecl) -> fn.frtyp = DA.RetVoid) functions
  in
  let value_method =
    List.find
      (fun (fn : DA.fdecl) -> fn.fname <> "main" && fn.frtyp <> DA.RetVoid)
      functions
  in
  match main.body with
  | [
   DA.Decl _;
   DA.SCall (void_name, [ DA.Id ("box", _); _; _ ]);
   DA.SCall (discarded_name, [ DA.Id ("box", _); _ ]);
   DA.Ret (Some (DA.Call (expression_name, [ DA.Id ("box", _); _ ], _)));
  ] ->
      assert_equal ~msg:"void statement targets the extracted definition"
        void_method.fname void_name;
      assert_equal ~msg:"discarded-result statement targets the definition"
        value_method.fname discarded_name;
      assert_equal ~msg:"expression and statement use the same method target"
        expression_name discarded_name
  | body ->
      assert_failure
        (Printf.sprintf "unexpected concrete method lowering:\n%s"
           (Printer.show_block body))

let test_while_condition_setup source _ =
  let (DA.Prog (_, functions, _, _, _, _)) =
    parse_and_type_exn source |> desugar_exn
  in
  let check = List.find (fun (fn : DA.fdecl) -> fn.fname = "check") functions in
  match check.body with
  | [ DA.Decl ("value", _, _, _); DA.While (DA.Bool true, loop_body); DA.Ret _ ]
    ->
      let rec split_setup setup = function
        | DA.If (DA.Uop (DA.Not, _, DA.TBool), [ DA.Break ], []) :: body ->
            (List.rev setup, body)
        | statement :: rest -> split_setup (statement :: setup) rest
        | [] -> assert_failure "condition must be checked before the loop body"
      in
      let setup, body = split_setup [] loop_body in
      assert_bool "condition bindings are created inside the loop"
        (List.exists (function DA.Decl _ -> true | _ -> false) setup);
      assert_bool "original body follows the condition guard"
        (match body with [ DA.Assn _ ] -> true | _ -> false)
  | body ->
      assert_failure
        (Printf.sprintf "condition setup escaped its loop:\n%s"
           (Printer.show_block body))

let interface_while_source =
  {|interface Test { fun below(value: i32) => bool; }
fun check(test: Test) => i32 {
  let value = 0; while test.below(value) { value += 1; } return value;
}|}

let lambda_while_source =
  {|fun evaluate(test: () -> bool) => bool { return test(); }
fun check() => i32 {
  let value = 0;
  while evaluate(fn[value]() -> bool { return value < 3; }) { value += 1; }
  return value;
}|}

let test_optimization_level_propagation _ =
  let source = "fun main() => i32 { return 0; }" in
  let ast =
    match Parsing.Parse.parse_prog (Lexing.from_string source) with
    | Ok ast -> ast
    | Error error ->
        assert_failure
          (Printf.sprintf "test fixture did not parse: %s"
             (Core.Error.to_string_hum error))
  in
  let requested = Util.Optimization_level.O3 in
  let typed =
    match Typing.Type.type_prog ~optimization_level:requested ast with
    | Ok (Typing.Typed_ast.Prog (actual, _, _, _, _, _) as typed) ->
        assert_equal ~msg:"type checker optimization level" requested actual;
        typed
    | Error error ->
        assert_failure
          (Printf.sprintf "test fixture did not type-check: %s"
             (Core.Error.to_string_hum error))
  in
  match desugar_exn typed with
  | DA.Prog (actual, _, _, _, _, _) ->
      assert_equal ~msg:"desugarer optimization level" requested actual

let test_inline_propagation _ =
  let source =
    "inline fun increment(value: i32) => i32 { return value + 1; }"
  in
  match parse_and_type_exn source |> desugar_exn with
  | DA.Prog (_, [ fn ], [], [], [], []) ->
      assert_bool "desugaring should preserve inline functions" fn.inline
  | program ->
      assert_failure
        (Printf.sprintf "unexpected inline program:\n%s"
           (Printer.show_desugared_program program))

let test_lambda_lifting _ =
  let source =
    "fun main() => i32 {\n\
    \  let scale = 4;\n\
    \  let apply: (i32) -> i32 = fn[scale](value) {\n\
    \    return value * scale;\n\
    \  };\n\
    \  let result = apply(3);\n\
    \  free apply;\n\
    \  return result;\n\
     }"
  in
  match parse_and_type_exn source |> desugar_exn with
  | DA.Prog (_, functions, classes, [], [], []) ->
      assert_bool "lambda should produce a lifted function"
        (List.length functions > 1);
      assert_bool "lambda should produce closure structs"
        (List.length classes >= 2);
      List.iter
        (fun (class_ : DA.cdecl) ->
          assert_equal
            ~msg:"generated closure and environment structs have no impls" []
            class_.impls)
        classes
  | program ->
      assert_failure
        (Printf.sprintf "unexpected lambda lowering:\n%s"
           (Printer.show_desugared_program program))

let rec exp_contains_lambda (exp : DA.exp) =
  match exp with
  | DA.Lambda _ -> true
  | DA.Call (_, args, _) | DA.Array (args, _, _) | DA.Tuple (args, _) ->
      List.exists exp_contains_lambda args
  | DA.ObjInit (_, fields) ->
      List.exists (fun (_, exp) -> exp_contains_lambda exp) fields
  | DA.Bop (_, lhs, rhs, _) ->
      exp_contains_lambda lhs || exp_contains_lambda rhs
  | DA.Conditional (condition, (then_block, then_exp), (else_block, else_exp), _)
    ->
      exp_contains_lambda condition
      || List.exists stmt_contains_lambda then_block
      || exp_contains_lambda then_exp
      || List.exists stmt_contains_lambda else_block
      || exp_contains_lambda else_exp
  | DA.Uop (_, exp, _)
  | DA.Cast (exp, _)
  | DA.Proj (exp, _, _)
  | DA.TupleProj (exp, _, _)
  | DA.InterfaceProj (exp, _, _) ->
      exp_contains_lambda exp
  | DA.Index (collection, index, _) ->
      exp_contains_lambda collection || exp_contains_lambda index
  | DA.InterfaceCall (receiver, _, args, _) ->
      exp_contains_lambda receiver || List.exists exp_contains_lambda args
  | DA.InterfaceCast (value, _, _) -> exp_contains_lambda value
  | DA.Bool _ | DA.Int _ | DA.Char _ | DA.Float _ | DA.Str _ | DA.Id _
  | DA.Null _ | DA.Gpu_builtin _ ->
      false

and stmt_contains_lambda (stmt : DA.stmt) =
  match stmt with
  | DA.Assn (lhs, rhs, _) -> exp_contains_lambda lhs || exp_contains_lambda rhs
  | DA.Decl (_, _, Util.Gpu.Initialized init, _) -> exp_contains_lambda init
  | DA.Ret (Some exp) -> exp_contains_lambda exp
  | DA.Ret None -> false
  | DA.InterfaceSCall (receiver, _, args, _) ->
      exp_contains_lambda receiver || List.exists exp_contains_lambda args
  | DA.GpuLaunch (_, _, (grid, _), (block, _), arguments) ->
      exp_contains_lambda grid || exp_contains_lambda block
      || List.exists (fun (exp, _, _) -> exp_contains_lambda exp) arguments
  | DA.SCall (_, args) | DA.Free args -> List.exists exp_contains_lambda args
  | DA.If (cond, then_block, else_block) ->
      exp_contains_lambda cond
      || List.exists stmt_contains_lambda then_block
      || List.exists stmt_contains_lambda else_block
  | DA.While (cond, body) ->
      exp_contains_lambda cond || List.exists stmt_contains_lambda body
  | DA.Break | DA.Continue | DA.Decl (_, _, Util.Gpu.Block_shared, _) -> false

let test_nested_lambda_lifting _ =
  let source =
    {|
fun main() => i32 {
    let x: i32 = 10;
    let outer: (i32) -> i32 = fn [x](y) {
        let inner: (i32) -> i32 = fn [x, y](z) {
            return x + y + z;
        };
        return inner(3);
    };
    return outer(2);
}
|}
  in
  match parse_and_type_exn source |> desugar_exn with
  | DA.Prog (_, functions, classes, [], [], []) ->
      let lifted_functions =
        List.filter
          (fun (fn : DA.fdecl) ->
            Core.String.is_prefix fn.fname ~prefix:"Lifted")
          functions
      in
      let environment_structs =
        List.filter
          (fun (class_ : DA.cdecl) ->
            Core.String.is_prefix class_.cname ~prefix:"Env")
          classes
      in
      assert_equal ~msg:"both lambdas should be lifted" 2
        (List.length lifted_functions);
      assert_equal ~msg:"both closures should have environments" 2
        (List.length environment_structs);
      assert_bool "no lambda expressions should remain"
        (not
           (List.exists
              (fun (fn : DA.fdecl) -> List.exists stmt_contains_lambda fn.body)
              functions))
  | program ->
      assert_failure
        (Printf.sprintf "unexpected nested lambda lowering:\n%s"
           (Printer.show_desugared_program program))

let test_function_reassignment_projects_current_closure _ =
  let source =
    {|
fun add(left: i32, right: i32) => i32 {
    return left + right;
}
fun main() => i32 {
    let f: (i32) -> i32 = fn(value) { return add(1, value); };
    if true { f = fn(value) { return add(2, value); }; }
    let result = f(40);
    free f;
    return result;
}
|}
  in
  match parse_and_type_exn source |> desugar_exn with
  | DA.Prog (_, functions, _, [], [], []) ->
      let main =
        match
          List.find_opt
            (fun (fn : DA.fdecl) -> Core.String.equal fn.fname "main")
            functions
        with
        | Some fn -> fn
        | None -> assert_failure "expected a lowered main function"
      in
      let rec check_after_branch = function
        | DA.If _
          :: DA.Decl
               ( call_fptr,
                 _,
                 Util.Gpu.Initialized (DA.Proj (DA.Id ("f", _), "lambdaptr", _)),
                 true )
          :: DA.Decl
               ( call_env,
                 _,
                 Util.Gpu.Initialized (DA.Proj (DA.Id ("f", _), "envptr", _)),
                 true )
          :: DA.Decl
               ( "result",
                 _,
                 Util.Gpu.Initialized
                   (DA.Call
                      ( callee,
                        DA.Id (call_env_arg, _) :: [ DA.Int ("40", _) ],
                        _ )),
                 false )
          :: DA.Decl
               ( free_env,
                 _,
                 Util.Gpu.Initialized (DA.Proj (DA.Id ("f", _), "envptr", _)),
                 true )
          :: DA.Free [ DA.Id (free_env_arg, _); DA.Id ("f", _) ]
          :: _
          when Core.String.equal callee call_fptr
               && Core.String.equal call_env_arg call_env
               && Core.String.equal free_env_arg free_env ->
            ()
        | _ :: rest -> check_after_branch rest
        | [] ->
            assert_failure
              (Printf.sprintf
                 "call and free should project from the current closure after \
                  the branch:\n\
                  %s"
                 (Printer.show_block main.body))
      in
      check_after_branch main.body
  | program ->
      assert_failure
        (Printf.sprintf "unexpected function reassignment lowering:\n%s"
           (Printer.show_desugared_program program))

let test_free_preserves_source_order _ =
  let source =
    {|class Item {}
class Holder { let item: Item = new Item {}; }
fun main() => i32 {
  let holder = new Holder { item = new Item {} };
  let captured = 42;
  let callback: (i32) -> i32 = fn[captured](value) { return captured + value; };
  free holder.item, callback, holder;
  return 0;
}|}
  in
  let (DA.Prog (_, functions, _, _, _, _)) =
    parse_and_type_exn source |> desugar_exn
  in
  let main = List.find (fun (fn : DA.fdecl) -> fn.fname = "main") functions in
  let rec check_free = function
    | DA.Decl
        ( env,
          _,
          Util.Gpu.Initialized (DA.Proj (DA.Id ("callback", _), "envptr", _)),
          true )
      :: DA.Free
           [
             DA.Proj (DA.Id ("holder", _), "item", _);
             DA.Id (free_env, _);
             DA.Id ("callback", _);
             DA.Id ("holder", _);
           ]
      :: _
      when env = free_env ->
        ()
    | _ :: rest -> check_free rest
    | [] ->
        assert_failure
          ("free must preserve source order, with the closure environment \
            before its closure:\n"
          ^ Printer.show_block main.body)
  in
  check_free main.body

let test_conditional_preserves_branch_local_preludes _ =
  let source =
    {|
fun add(left: i32, right: i32) => i32 { return left + right; }
fun main() => i32 {
    let selected: (i32) -> i32 = true ? fn(value) { return add(2, value); } : fn(value) { return add(3, value); };
    let result = selected(40);
    free selected;
    return result;
}
|}
  in
  match parse_and_type_exn source |> desugar_exn with
  | DA.Prog (_, functions, _, [], [], []) -> (
      let main =
        match
          List.find_opt
            (fun (fn : DA.fdecl) -> Core.String.equal fn.fname "main")
            functions
        with
        | Some fn -> fn
        | None -> assert_failure "expected a lowered main function"
      in
      let conditional =
        List.find_map
          (function
            | DA.Decl
                (_, _, Util.Gpu.Initialized (DA.Conditional _ as conditional), _)
              ->
                Some conditional
            | _ -> None)
          main.body
      in
      match conditional with
      | Some (DA.Conditional (_, (then_prelude, _), (else_prelude, _), _)) ->
          assert_bool "true branch setup should remain branch-local"
            (then_prelude <> []);
          assert_bool "false branch setup should remain branch-local"
            (else_prelude <> [])
      | _ ->
          assert_failure
            (Printf.sprintf
               "expected a conditional with separate branch preludes:\n%s"
               (Printer.show_block main.body)))
  | program ->
      assert_failure
        (Printf.sprintf "unexpected conditional lowering:\n%s"
           (Printer.show_desugared_program program))

let test_global_lowering _ =
  let source =
    {|const base: i32 = 40;
let count = base + 2;
let message = "hello";
const alias = original;
const original = "shared";
fun main() => i32 { count += 1; return count; }|}
  in
  match desugar_exn (parse_and_type_exn source) with
  | DA.Prog (_, [ fn ], [], [], globals, []) -> (
      let find name = List.find (fun (id, _, _, _) -> id = name) globals in
      assert_equal
        ( "base",
          DA.TInt (DA.TSigned DA.Ti32),
          Util.Gpu.Initialized (DA.Int ("40", DA.TSigned DA.Ti32)),
          true )
        (find "base");
      assert_equal
        ( "count",
          DA.TInt (DA.TSigned DA.Ti32),
          Util.Gpu.Initialized (DA.Int ("42", DA.TSigned DA.Ti32)),
          false )
        (find "count");
      assert_equal
        ( "message",
          DA.TRef DA.RString,
          Util.Gpu.Initialized (DA.Str "hello"),
          false )
        (find "message");
      assert_equal
        ( "alias",
          DA.TRef DA.RString,
          Util.Gpu.Initialized (DA.Id ("original", DA.TRef DA.RString)),
          true )
        (find "alias");
      match fn.body with
      | [
       DA.Assn (DA.Id ("count", _), DA.Bop (DA.Add, DA.Id ("count", _), _, _), _);
       DA.Ret (Some (DA.Id ("count", _)));
      ] ->
          ()
      | _ ->
          assert_failure "global reads and writes should lower as identifiers")
  | _ -> assert_failure "expected lowered globals beside functions"

let test_generic_function_lowering _ =
  let source =
    "fun identity<T>(value: T) => T { return value; } fun main() => i32 { let \
     a = identity(20); let f: (i32) -> i32 = identity; return a + f(22); }"
  in
  let ast =
    match Parsing.Parse.parse_prog (Lexing.from_string source) with
    | Ok ast -> ast
    | Error e -> assert_failure (Core.Error.to_string_hum e)
  in
  let typed =
    match Typing.Type.type_prog ast with
    | Ok typed -> typed
    | Error e -> assert_failure (Core.Error.to_string_hum e)
  in
  let (DA.Prog (_, fns, classes, _, _, _)) = desugar_exn typed in
  let instances =
    List.filter
      (fun (fn : DA.fdecl) -> Core.String.is_prefix fn.fname ~prefix:"_BLG")
      fns
  in
  assert_equal 1 (List.length instances);
  assert_bool "function value uses existing closure representation"
    (classes <> []);
  let fn = List.hd instances in
  assert_equal [ (DA.TInt (DA.TSigned DA.Ti32), "value") ] fn.args;
  assert_equal (DA.RetVal (DA.TInt (DA.TSigned DA.Ti32))) fn.frtyp

let suite =
  "Desugaring"
  >::: [
         "generic function lowering" >:: test_generic_function_lowering;
         "global lowering" >:: test_global_lowering;
         "compound assignment" >:: test_compound_assignment;
         "projected call" >:: test_projected_call;
         "concrete expression and statement method targets"
         >:: test_concrete_method_call_targets;
         "interface while condition setup remains inside the loop"
         >:: test_while_condition_setup interface_while_source;
         "lambda while condition setup remains inside the loop"
         >:: test_while_condition_setup lambda_while_source;
         "for loop" >:: test_for_loop;
         "array foreach" >:: test_array_foreach;
         "class method extraction" >:: test_class_method_extraction;
         "optimization level propagation"
         >:: test_optimization_level_propagation;
         "inline propagation" >:: test_inline_propagation;
         "lambda lifting" >:: test_lambda_lifting;
         "nested lambda lifting" >:: test_nested_lambda_lifting;
         "function reassignment projects current closure"
         >:: test_function_reassignment_projects_current_closure;
         "free preserves source order and closure cleanup"
         >:: test_free_preserves_source_order;
         "conditional preserves branch-local preludes"
         >:: test_conditional_preserves_branch_local_preludes;
       ]

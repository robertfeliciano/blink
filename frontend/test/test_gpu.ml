open OUnit2
module T = Typing.Typed_ast
module D = Desugaring.Desugared_ast
module Gpu = Util.Gpu

let type_source source =
  let lexbuf = Lexing.from_string source in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = "gpu.bl" };
  match Parsing.Parse.parse_prog lexbuf with
  | Ok program -> Typing.Type.type_prog program
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let type_ok source =
  match type_source source with
  | Ok program -> program
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let rejects (name, source, expected) =
  name >:: fun _ ->
  match type_source source with
  | Ok _ -> assert_failure "Expected a type error"
  | Error error ->
      let diagnostic = Core.Error.to_string_hum error in
      let contains substring = Core.String.is_substring diagnostic ~substring in
      assert_bool diagnostic (contains "gpu.bl:1:" && contains expected)

let builtin_cases =
  List.concat_map
    (fun (name, coordinate) ->
      List.map
        (fun (axis_name, axis) ->
          (name ^ "." ^ axis_name, Gpu.Component (coordinate, axis), "u32"))
        [ ("x", Gpu.X); ("y", Gpu.Y); ("z", Gpu.Z) ])
    Gpu.
      [
        ("threadIdx", Thread_index);
        ("blockIdx", Block_index);
        ("blockDim", Block_dimensions);
        ("gridDim", Grid_dimensions);
      ]
  @ [ ("warpSize", Gpu.Warp_size, "i32") ]

let builtin_test (spelling, builtin, type_name) =
  spelling >:: fun _ ->
  let expected_ty =
    if type_name = "u32" then T.(TInt (TUnsigned Tu32))
    else T.(TInt (TSigned Ti32))
  in
  let source =
    Printf.sprintf
      "@global fun entry() { let value = %s; }\n\
       @device fun helper() => %s { return %s; }"
      spelling type_name spelling
  in
  match type_ok source with
  | T.Prog
      ( _,
        [
          {
            execution_space = Gpu.Global _;
            body = [ T.Decl (_, ty, read, _) ];
            _;
          };
          {
            execution_space = Gpu.Device _;
            body = [ T.Ret (Some returned) ];
            _;
          };
        ],
        _,
        _,
        _,
        _ ) ->
      assert_equal expected_ty ty;
      assert_equal (T.Gpu_builtin builtin) read;
      assert_equal read returned
  | _ -> assert_failure "Expected typed GPU definitions with built-in reads"

let test_device_lowering _ =
  let source =
    {|@device fun helper() => u32 { return gridDim.z; }
@global fun entry() { let count = helper(); }
fun main() { entry<<<1, 1>>>(); }|}
  in
  match
    Desugaring.Desugar.desugar_prog ~gpu_backends:Gpu.Cuda (type_ok source)
  with
  | Ok (D.Prog (_, [ helper; kernel ], [], [], [], [])) ->
      assert_equal "helper" helper.fname;
      assert_equal [ "device" ] helper.annotations;
      assert_equal
        D.
          [
            Ret
              (Some
                 (Gpu_builtin
                    (Gpu.Component (Grid_dimensions, Z), TInt (TUnsigned Tu32))));
          ]
        helper.body;
      assert_equal "entry" kernel.fname;
      assert_equal [ "global" ] kernel.annotations
  | Ok _ -> assert_failure "Expected only the lowered device helper and kernel"
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let test_host_lowering _ =
  let source =
    {|@global fun entry(active: bool) {}
fun main() {
  let side: i64 = 2;
  entry<<<(side, 4), 8>>>(true);
}|}
  in
  match
    Desugaring.Desugar.desugar_prog ~gpu_backends:Gpu.Cuda ~host:true
      (type_ok source)
  with
  | Ok (D.Prog (_, [ main ], [], [], [], []) as lowered) -> (
      assert_equal "main" main.fname;
      match List.rev main.body with
      | D.(
          GpuLaunch
            ( "entry",
              location,
              ( Id (grid_input, _),
                [
                  Checked_axis (TSigned Ti64, axis);
                  Fixed_axis "4";
                  Default_axis;
                ] ),
              ( Id (block_input, _),
                [ Fixed_axis "8"; Default_axis; Default_axis ] ),
              [ (Id (argument_input, TBool), TBool) ] )
          :: Decl (argument, TBool, Bool true, true)
          :: Decl (block, _, Int ("8", _), true)
          :: Decl (grid, _, Tuple _, true)
          :: _) ->
          assert_equal [ grid; block; argument ]
            [ grid_input; block_input; argument_input ];
          assert_bool location
            (Core.String.is_prefix location ~prefix:"gpu.bl[4.3-");
          assert_equal "gpu.bl[4.12-4.16]" axis
      | _ ->
          assert_failure
            (Desugaring.Pprint_desugared_ast.show_desugared_program lowered))
  | Ok _ -> assert_failure "Expected only the lowered host entry point"
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let launch_source body =
  "@global fun kernel(limit: u32) {} fun main() { " ^ body ^ " }"

let launches source =
  let (T.Prog (_, functions, _, _, _, _)) = type_ok source in
  let main = List.find (fun (fn : T.fdecl) -> fn.fname = "main") functions in
  List.filter_map
    (function T.SLaunch launch -> Some launch | _ -> None)
    main.body

let test_launch_arguments_and_geometry _ =
  let fixed size = T.Fixed_axis (Z.of_int size) in
  match
    launches
      (launch_source
         {|let blocks = 16;
           kernel<<<blocks, (4, 8, 2)>>>(42);
           kernel<<<4294967295, (blocks, 8)>>>(1);|})
  with
  | [ first; second ] -> (
      assert_equal "kernel" first.kernel;
      assert_equal T.[ TInt (TUnsigned Tu32) ] first.argument_types;
      assert_equal T.[ Int (Z.of_int 42, TUnsigned Tu32) ] first.arguments;
      (match (first.grid.input, first.grid.axes) with
      | T.(
          ( Id ("blocks", TInt (TSigned Ti32)),
            (Checked_axis (TSigned Ti32, loc), Default_axis, Default_axis) )) ->
          let filename, (line, _), _ = loc in
          assert_equal ("gpu.bl", 2) (filename, line)
      | _ -> assert_failure "Expected a checked scalar and two default axes");
      assert_equal (fixed 4, fixed 8, fixed 2) first.block.axes;
      assert_equal
        T.(Fixed_axis (Z.of_string "4294967295"), Default_axis, Default_axis)
        second.grid.axes;
      match second.block.axes with
      | T.(Checked_axis (TSigned Ti32, _), Fixed_axis size, Default_axis) ->
          assert_equal (Z.of_int 8) size
      | _ -> assert_failure "Expected mixed tuple axes and a default z axis")
  | _ -> assert_failure "Expected two typed launches"

let test_launch_tuple_expression _ =
  match
    launches
      {|@global fun kernel() {}
fun geometry(x: i32, y: u32) => (i32, u32) { return (x, y); }
fun main() {
  let threads: i64 = 32;
  kernel<<<geometry(4, 8), threads>>>();
}|}
  with
  | [ { grid; block; _ } ] -> (
      (match (grid.input, grid.axes) with
      | T.(
          ( Call (Id ("geometry", _), _, _, _),
            ( Checked_axis (TSigned Ti32, _),
              Checked_axis (TUnsigned Tu32, _),
              Default_axis ) )) ->
          ()
      | _ ->
          assert_failure
            "Expected one tuple-producing call with per-axis checks");
      match block.axes with
      | T.(Checked_axis (TSigned Ti64, _), Default_axis, Default_axis) -> ()
      | _ -> assert_failure "Expected the runtime check to preserve i64")
  | _ -> assert_failure "Expected one typed launch"

let launch_errors =
  [
    ( "host target",
      "fun f() {} fun main() { f<<<1, 1>>>(); }",
      "target must be a named @global kernel" );
    ( "device helper target",
      "@device fun f() {} fun main() { f<<<1, 1>>>(); }",
      "target must be a named @global kernel" );
    ( "shadowed kernel",
      launch_source "let kernel: () -> void = fn[]() {}; kernel<<<1, 1>>>();",
      "target must be a named @global kernel" );
    ( "launch from a kernel",
      "@global fun f() { f<<<1, 1>>>(); }",
      "only be launched from host code" );
    ( "launch from a device helper",
      "@global fun f() {} @device fun g() { f<<<1, 1>>>(); }",
      "only be launched from host code" );
    ( "void launch as a value",
      launch_source "let result = kernel<<<1, 1>>>(42);",
      "void kernel launch cannot be used as a value" );
    ( "missing kernel argument",
      launch_source "kernel<<<1, 1>>>();",
      "expected 1 but got 0" );
    ( "kernel argument type",
      launch_source "kernel<<<1, 1>>>(true);",
      "Expected u32" );
    ( "missing block size",
      launch_source "kernel<<<1>>>(42);",
      "exactly two configuration fields" );
    ( "extra configuration fields",
      launch_source "kernel<<<1, 1, 0, 0>>>(42);",
      "exactly two configuration fields" );
    ( "zero grid",
      launch_source "kernel<<<0, 1>>>(42);",
      "grid dimension must be a positive u32" );
    ( "negative block",
      launch_source "kernel<<<1, -1>>>(42);",
      "block dimension must be a positive u32" );
    ( "oversized grid",
      launch_source "kernel<<<4294967296, 1>>>(42);",
      "grid dimension must be a positive u32" );
    ( "folded zero axis",
      launch_source "kernel<<<(1, 2 - 2), 1>>>(42);",
      "grid dimension must be a positive u32" );
    ( "cast zero axis",
      launch_source "kernel<<<1, (256 as u8)>>>(42);",
      "block dimension must be a positive u32" );
    ( "float size",
      launch_source "kernel<<<1, 1.5>>>(42);",
      "block dimension must be an integer" );
    ( "boolean tuple axis",
      launch_source "let block = (1, true); kernel<<<1, block>>>(42);",
      "block dimension must be an integer" );
    ( "too many axes",
      launch_source "kernel<<<(1, 1, 1, 1), 1>>>(42);",
      "Tuples must contain two or three elements" );
  ]

let suite =
  "GPU frontend"
  >::: [
         "built-ins" >::: List.map builtin_test builtin_cases;
         "launch arguments and geometry" >:: test_launch_arguments_and_geometry;
         "launch with a tuple expression" >:: test_launch_tuple_expression;
         "launch diagnostics" >::: List.map rejects launch_errors;
         "device lowering preserves built-ins and roles"
         >:: test_device_lowering;
         "host lowering materializes launch operands" >:: test_host_lowering;
         ( "GPU definitions require a backend for lowering" >:: fun _ ->
           match
             Desugaring.Desugar.desugar_prog (type_ok "@global fun f() {}")
           with
           | Ok _ -> assert_failure "A GPU definition reached host lowering"
           | Error error ->
               let diagnostic = Core.Error.to_string_hum error in
               assert_bool diagnostic
                 (Core.String.is_substring diagnostic
                    ~substring:
                      "gpu.bl[1.2-1.8]: GPU annotations require --cuda or \
                       --hip.") );
         ( "forward helper calls and scalar control flow" >:: fun _ ->
           ignore
             (type_ok
                {|@global fun entry(limit: u32) {
    let idx = position();
    if idx < limit { touch(idx); }
}
@device fun touch(warpSize: u32) {
    while warpSize > 0 { warpSize -= 1; }
}
@device fun position() => u32 {
    return blockIdx.x * blockDim.x + threadIdx.x;
}|})
         );
         ( "kernel arrays may be indexed and passed to device helpers"
         >:: fun _ ->
           ignore
             (type_ok
                {|type Pair = [f32; 2];
@device fun read(values: Pair, i: u32) => f32 {
    let alias: Pair = values;
    return alias[i];
}
@global fun copy(src: Pair, dst: Pair) {
    dst[threadIdx.x] = read(src, threadIdx.x);
}
fun main() {
    let source: Pair = [2.0, 3.0];
    let target: Pair;
    copy<<<1, 2>>>(source, target);
}|})
         );
         "diagnostics"
         >::: List.map rejects
                [
                  ( "duplicate",
                    "@device @device fun f() {}",
                    "Duplicate or conflicting" );
                  ( "conflict",
                    "@device @global fun f() {}",
                    "Duplicate or conflicting" );
                  ("C interop", "@C @global fun f() {}", "combined with @C");
                  ("arguments", "@device() fun f() {}", "do not take arguments");
                  ("main", "@global fun main() {}", "main must run on the host");
                  ( "kernel return",
                    "@global fun f() => i32 { return 0; }",
                    "must return void" );
                  ( "generic",
                    "@device fun f<T>(v: T) {}",
                    "Generic GPU functions" );
                  ( "method",
                    "class Box { @device fun f() {} }",
                    "top-level function definition" );
                  ( "class",
                    "@global class Box {}",
                    "top-level function definition" );
                  ( "prototype",
                    "@device fun f();",
                    "top-level function definition" );
                  ( "separate prototype",
                    "fun f(); @device fun f() {}",
                    "separate prototype" );
                  ( "host component",
                    "fun f() => u32 { return threadIdx.x; }",
                    "only available" );
                  ( "host warpSize",
                    "fun f() => i32 { return warpSize; }",
                    "only available" );
                  ( "invalid axis",
                    "@device fun f() => u32 { return gridDim.w; }",
                    "has no component w" );
                  ( "whole vector",
                    "@global fun f() { let idx = threadIdx; }",
                    "requires a .x, .y, or .z component" );
                  ( "coordinate write",
                    "@global fun f() { threadIdx.x = 1; }",
                    "threadIdx.x is read-only" );
                  ( "compound write",
                    "@device fun f() { blockDim.z += 1; }",
                    "blockDim.z is read-only" );
                  ( "scalar write",
                    "@global fun f() { warpSize = 1; }",
                    "warpSize is read-only" );
                  ( "host calls device as expression",
                    "@device fun f() => i32 { return 0; } fun h() => i32 { \
                     return f(); }",
                    "Host code cannot call @device" );
                  ( "host calls device as statement",
                    "@device fun f() {} fun h() { f(); }",
                    "Host code cannot call @device" );
                  ( "device calls host",
                    "fun h() {} @device fun f() { h(); }",
                    "only call @device" );
                  ( "kernel calls C",
                    "@C fun h(); @global fun f() { h(); }",
                    "only call @device" );
                  ( "host calls kernel",
                    "@global fun f() {} fun h() { f(); }",
                    "require a GPU launch" );
                  ( "device calls kernel",
                    "@global fun f() {} @device fun h() { f(); }",
                    "require a GPU launch" );
                  ( "kernel calls kernel",
                    "@global fun f() { f(); }",
                    "require a GPU launch" );
                  ( "helper as value",
                    "@device fun f() {} fun h() { let callback = f; }",
                    "first-class values" );
                  ( "kernel as value",
                    "@global fun f() {} fun h() { let callback = f; }",
                    "first-class values" );
                  ( "captured helper",
                    "@device fun f() {} fun h() { let callback = fn[f]() -> \
                     void { f(); }; }",
                    "first-class values" );
                  ( "global read",
                    "let host = 42; @device fun f() => i32 { return host; }",
                    "Host globals" );
                  ( "array of references parameter",
                    "@global fun f(buffer: [string; 4]) {}",
                    "GPU arrays require" );
                  ( "nested array parameter",
                    "@device fun f(buffer: [[i32; 2]; 4]) {}",
                    "GPU arrays require" );
                  ( "wide array element parameter",
                    "@global fun f(buffer: [i128; 4]) {}",
                    "up to 64-bit integer" );
                  ( "launch array length mismatch",
                    "@global fun f(buffer: [i32; 4]) {} fun main() { let a: \
                     [i32; 2]; f<<<1, 1>>>(a); }",
                    "Expected i32_x_4 but got i32_x_2" );
                  ( "array default",
                    "@global fun f() { let buffer: [i32; 4]; }",
                    "only scalar values" );
                  ( "array value",
                    "@global fun f() { let buffer = new [1, 2]; }",
                    "only scalar values" );
                ];
       ]

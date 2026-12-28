open OUnit2
module T = Typing.Typed_ast
module D = Desugaring.Desugared_ast
module Gpu = Util.Gpu

let type_source ?cuda_enabled source =
  let lexbuf = Lexing.from_string source in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = "gpu.bl" };
  match Parsing.Parse.parse_prog lexbuf with
  | Ok program -> Typing.Type.type_prog ?cuda_enabled program
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let type_ok ?cuda_enabled source =
  match type_source ?cuda_enabled source with
  | Ok program -> program
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let rejects (name, source, expected) =
  name >:: fun _ ->
  match type_source ~cuda_enabled:true source with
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
            body = [ T.Decl (_, ty, Gpu.Initialized read, _) ];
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
  match Desugaring.Desugar.desugar_prog ~cuda_enabled:true (type_ok source) with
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

let test_shared_lowering _ =
  let source =
    {|type Tile = [i32; 4];
@device fun read(value: Tile, i: u32) => i32 { return value[i]; }
@global fun entry(out: Tile) {
    shared tile: Tile;
    shared count: u32;
    count = threadIdx.x;
    tile[count] = 42;
    out[count] = read(tile, count);
}|}
  in
  match
    Desugaring.Desugar.desugar_prog ~cuda_enabled:true
      (type_ok ~cuda_enabled:true source)
  with
  | Ok (D.Prog (_, [ _; { body = first :: second :: _; _ } ], [], [], [], []))
    -> (
      match (first, second) with
      | ( D.Decl
            ( "tile",
              TRef (RArray (TInt (TSigned Ti32), 4)),
              Gpu.Block_shared,
              true ),
          D.Decl ("count", TInt (TUnsigned Tu32), Gpu.Block_shared, false) ) ->
          ()
      | _ -> assert_failure "Expected shared declarations without initializers")
  | Ok _ -> assert_failure "Expected lowered device definitions"
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let test_module_shared_lowering _ =
  let source =
    {|let count: i32 = 2;
shared tile: [u32; 4];
shared base: u32;
@global fun kernel() { base = 1; tile[threadIdx.x] = base; }
fun main() => i32 { return count; }|}
  in
  let typed = type_ok ~cuda_enabled:true source in
  let globals ~host =
    match Desugaring.Desugar.desugar_prog ~cuda_enabled:true ~host typed with
    | Ok (D.Prog (_, _, _, _, globals, _)) -> globals
    | Error error -> assert_failure (Core.Error.to_string_hum error)
  in
  (match globals ~host:false with
  | [
   ("tile", D.TRef (RArray (TInt (TUnsigned Tu32), 4)), Gpu.Block_shared, true);
   ("base", D.TInt (TUnsigned Tu32), Gpu.Block_shared, false);
  ] ->
      ()
  | _ -> assert_failure "Expected only shared declarations in the device image");
  match globals ~host:true with
  | [
   ("count", D.TInt (TSigned Ti32), Gpu.Initialized (D.Int ("2", _)), false);
  ] ->
      ()
  | _ -> assert_failure "Expected only ordinary globals in the host image"

let test_sync_lowering _ =
  let source =
    {|@device fun helper() { sync(); }
@global fun kernel() { helper(); sync(); }|}
  in
  let (T.Prog (_, functions, _, _, _, _) as typed) =
    type_ok ~cuda_enabled:true source
  in
  let barrier =
    T.(
      SCall
        (Id ("llvm.nvvm.barrier0", TRef (RFun ([], RetVoid))), [], [], RetVoid))
  in
  (match functions with
  | [ helper; kernel ] ->
      assert_equal [ barrier ] helper.body;
      assert_equal
        [
          T.(SCall (Id ("helper", TRef (RFun ([], RetVoid))), [], [], RetVoid));
          barrier;
        ]
        kernel.body
  | _ -> assert_failure "Expected typed device helper and kernel");
  match Desugaring.Desugar.desugar_prog ~cuda_enabled:true typed with
  | Ok
      (D.Prog
         ( _,
           [
             { body = [ D.SCall ("llvm.nvvm.barrier0", []) ]; _ };
             {
               body =
                 [ D.SCall ("helper", []); D.SCall ("llvm.nvvm.barrier0", []) ];
               _;
             };
           ],
           [],
           [],
           [],
           [] )) ->
      ()
  | Ok _ ->
      assert_failure "Expected ordinary barrier calls in the helper and kernel"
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
    Desugaring.Desugar.desugar_prog ~cuda_enabled:true ~host:true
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
              [ (Id (argument_input, TBool), TBool, None) ] )
          :: Decl (argument, TBool, Gpu.Initialized (Bool true), true)
          :: Decl (block, _, Gpu.Initialized (Int ("8", _)), true)
          :: Decl (grid, _, Gpu.Initialized (Tuple _), true)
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

let test_transfer_lowering _ =
  let source =
    {|type Buffer = [f32; 4];
fun main() {
    let a: Buffer;
    let b: Buffer;
    let c: Buffer;
    work<<<1, 1>>>(a, 4, b, c);
}
@global(out=[result, scratch], in=[source, scratch])
fun work(result: Buffer, size: u32, scratch: Buffer, source: Buffer) {}|}
  in
  match
    Desugaring.Desugar.desugar_prog ~cuda_enabled:true ~host:true
      (type_ok source)
  with
  | Ok (D.Prog (_, [ main ], [], [], [], [])) -> (
      match List.rev main.body with
      | D.GpuLaunch ("work", _, _, _, args) :: _ ->
          assert_equal
            Gpu.[ Some Download; None; Some Upload_and_download; Some Upload ]
            (List.map (fun (_, _, direction) -> direction) args)
      | _ -> assert_failure "Expected lowered launch")
  | Ok _ -> assert_failure "Expected lowered host definitions"
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let test_class_layout_lowering _ =
  let source =
    {|class Cell { let value = 0; let ready: bool = true; }
class HostOnly { let label = "host"; }
@device fun read(cell: Cell) => i32 { return cell.value; }
@global fun kernel(cell: Cell) { cell.value = read(cell); }|}
  in
  match Desugaring.Desugar.desugar_prog ~cuda_enabled:true (type_ok source) with
  | Ok
      (D.Prog
         (_, [ _; _ ], [ { cname = "Cell"; fields; impls = []; _ } ], [], [], []))
    ->
      assert_equal
        D.[ ("value", TInt (TSigned Ti32), None); ("ready", TBool, None) ]
        (List.map
           (fun (field : D.field) -> (field.fieldName, field.ftyp, field.init))
           fields)
  | Ok _ -> assert_failure "Expected only the device class layout and functions"
  | Error error -> assert_failure (Core.Error.to_string_hum error)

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
    ( "host array launch without transfer lists",
      "@global fun f(buffer: [i32; 4]) {} fun main() { let buffer: [i32; 4]; \
       f<<<1, 1>>>(buffer); }",
      "Host array arguments require explicit in or out transfer lists on \
       @global" );
    ( "missing block size",
      launch_source "kernel<<<1>>>(42);",
      "exactly two configuration fields" );
    ( "extra configuration fields",
      launch_source "kernel<<<1, 1, 0, 0>>>(42);",
      "exactly two configuration fields" );
    ( "zero grid",
      launch_source "kernel<<<0, 1>>>(42);",
      "grid dimension must be a positive u32" );
    ( "zero character grid",
      launch_source {|kernel<<<'\0', 1>>>(42);|},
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
         "shared storage lowers as an uninitialized variable"
         >:: test_shared_lowering;
         "shared module declarations belong to the device image"
         >:: test_module_shared_lowering;
         "sync lowers to an ordinary call in kernels and helpers"
         >:: test_sync_lowering;
         ( "a user-defined sync remains an ordinary function" >:: fun _ ->
           ignore
             (type_ok
                "fun sync() => i32 { return 42; } fun main() => i32 { return \
                 sync(); }") );
         "transfer lists lower in signature order" >:: test_transfer_lowering;
         "GPU classes lower as field layouts" >:: test_class_layout_lowering;
         ( "CUDA directive enables shared storage in direct typing" >:: fun _ ->
           ignore (type_ok "enable cuda;\nshared tile: [u32; 4];") );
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
                      "gpu.bl[1.2-1.8]: GPU annotations require 'enable cuda;'.")
         );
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
@global(in=[src], out=[dst])
fun copy(src: Pair, dst: Pair) {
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
                  ( "shared declaration on host",
                    "fun main() { shared value: i32; }",
                    "Shared storage is only available in @device and @global" );
                  ( "host assignment to module shared storage",
                    "shared value: i32; fun main() { value = 1; }",
                    "Shared storage is only available in @device and @global" );
                  ( "host lambda capture of module shared storage",
                    "shared value: i32; fun main() { let read = fn[value]() -> \
                     i32 { return value; }; }",
                    "Shared storage is only available in @device and @global" );
                  ( "host initializer reads a shared variable",
                    "shared value: i32; const copy = value;",
                    "Global initializer cannot read shared variable value" );
                  ( "sync on host",
                    "fun main() { sync(); }",
                    "sync() is only available in @device and @global functions"
                  );
                  ( "sync with an argument",
                    "@global fun kernel() { sync(1); }",
                    "invalid number of arguments supplied: expected 0 but got 1"
                  );
                  ( "sync as a typed expression",
                    "@global fun kernel() { let value: i32 = sync(); }",
                    "assigning void function return type to variable" );
                  ( "unsupported shared element",
                    "@global fun f() { shared tile: [string; 4]; }",
                    "Shared storage requires a supported scalar" );
                  ( "wide shared scalar",
                    "@global fun f() { shared value: i128; }",
                    "Shared storage requires a supported scalar" );
                  ( "shared array cannot be rebound",
                    "@global fun f(other: [i32; 4]) { shared tile: [i32; 4]; \
                     tile = other; }",
                    "constant binding" );
                  ( "shared declaration stays in its lexical block",
                    "@global fun f() { if true { shared lane: u32; lane = 0; } \
                     let outside = lane; }",
                    "variable lane is not defined" );
                  ( "unknown transfer parameter",
                    "@global(in=[unknown]) fun f(data: [u32; 4]) {}",
                    "Unknown kernel parameter unknown" );
                  ( "scalar transfer parameter",
                    "@global(out=[count]) fun f(count: u32) {}",
                    "Transfer lists require array or class parameters" );
                  ( "GPU class buffer requires explicit transfer lists",
                    "class Box { let value = 0; } @global fun f(box: Box) {} \
                     fun main() { let box = new Box {}; f<<<1, 1>>>(box); }",
                    "Host class arguments require explicit in or out transfer \
                     lists" );
                  ( "GPU class with an inferred reference field",
                    "class Box { let label = \"host\"; } @global(in=[box]) fun \
                     f(box: Box) {}",
                    "GPU class field label must be a boolean" );
                  ( "GPU class with a wide integer field",
                    "class Box { let value: i128; } @device fun f(box: Box) {}",
                    "GPU class field value must be a boolean" );
                  ( "GPU class cannot be converted to a host interface",
                    "interface View { fun read() => i32; } class Box impl View \
                     { fun read() => i32 { return 42; } } @device fun f(box: \
                     Box) { let view = box as View; }",
                    "GPU functions cannot use interface values" );
                  ( "GPU interface parameter",
                    "interface View { fun read() => i32; } @global fun f(view: \
                     View) {}",
                    "GPU parameters require concrete classes" );
                  ( "GPU code cannot replace a class link",
                    "class Node { let next: Node = null; } @global fun f(a: \
                     Node, b: Node) { a.next = b; }",
                    "GPU code cannot reassign a reference field" );
                  ( "GPU code cannot replace an array link",
                    "class Node { let next: Node = null; } @global fun \
                     f(nodes: [Node; 4], value: Node) { nodes[0] = value; }",
                    "GPU code cannot replace an array's reference" );
                  ( "omitted transfer parameter",
                    "@global(in=[source]) fun f(source: [u32; 4], result: \
                     [u32; 4]) {}",
                    "Array parameter result must be in an in or out transfer \
                     list" );
                  ( "duplicate transfer parameter",
                    "@global(in=[data, data]) fun f(data: [u32; 4]) {}",
                    "Duplicate parameter data in in transfer list" );
                  ( "duplicate transfer list",
                    "@global(out=[], out=[data]) fun f(data: [u32; 4]) {}",
                    "Duplicate out transfer list" );
                  ( "unknown transfer list",
                    "@global(other=[data]) fun f(data: [u32; 4]) {}",
                    "Expected an in or out transfer list" );
                  ( "transfer list on a host function",
                    "@other(in=[data]) fun f(data: [u32; 4]) {}",
                    "Transfer lists require a @global kernel" );
                  ( "array of references parameter",
                    "@global fun f(buffer: [string; 4]) {}",
                    "GPU array element must be a boolean" );
                  ( "wide array element parameter",
                    "@global fun f(buffer: [i128; 4]) {}",
                    "integer up to 64 bits" );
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

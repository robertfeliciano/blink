open OUnit2
module T = Typing.Typed_ast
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

let suite =
  "GPU frontend"
  >::: [
         "built-ins" >::: List.map builtin_test builtin_cases;
         ( "GPU definitions stop before lowering" >:: fun _ ->
           match
             Desugaring.Desugar.desugar_prog (type_ok "@global fun f() {}")
           with
           | Ok _ -> assert_failure "A GPU definition reached host lowering"
           | Error error ->
               let diagnostic = Core.Error.to_string_hum error in
               assert_bool diagnostic
                 (Core.String.is_substring diagnostic
                    ~substring:"gpu.bl[1.2-1.8]: Use -check-only") );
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
                  ( "array parameter",
                    "@global fun f(buffer: [i32; 4]) {}",
                    "only scalar values" );
                  ( "array default",
                    "@global fun f() { let buffer: [i32; 4]; }",
                    "only scalar values" );
                  ( "array value",
                    "@global fun f() { let buffer = new [1, 2]; }",
                    "only scalar values" );
                ];
       ]

open OUnit2
open Module_test_support
open Test_support
open Native_test_support

let wrapper = executable_path "../../../../compile"

let example_source name =
  Core.In_channel.read_all
    (executable_path ("../../../../examples/modules/" ^ name))

let gpu_example = executable_path "fixtures/cuda/kernels.bl"
let cuda_launch_stub = executable_path "fixtures/cuda_launch_stub.c"
let stdlib_source = executable_path "../../../../runtime/stdlib/io.bl"

let command ?(options = []) filename =
  compiler_command
    ~options:("-module-root" :: Sys.getcwd () :: options)
    filename

let cuda_arch_options = [ "--cuda-arch"; "sm_53" ]

let cuda_command ?(options = []) filename =
  command ~options:(cuda_arch_options @ options) filename

let native ?(options = []) ?(expected_exit = 42) name files =
  at_both_levels name (fun optimization context ->
      in_temp_dir ~prefix:"blink-module-native" context (fun () ->
          write_sources (Sys.getcwd ()) files;
          assert_success_silently "module compilation"
            (command ~options:(optimization :: options) "main.bl");
          compile_and_run ~expected_exit))

let negative ?(options = []) ?(also = []) name files expected =
  name >:: fun context ->
  in_temp_dir ~prefix:"blink-module-errors" context (fun () ->
      write_sources (Sys.getcwd ()) files;
      assert_compiler_error ~expected:(expected :: also)
        (command ~options "main.bl"))

let check_gpu_frontend expected =
  assert_success_silently "GPU frontend check"
    (command ~options:[ "-check-only"; "-print-typed-ast" ] "main.bl");
  let stdout = Core.In_channel.read_all "command.stdout" in
  List.iter (fun substring -> assert_contains ~substring stdout) expected;
  assert_missing_outputs compiler_outputs

let gpu_launch_tests =
  let invalid_launch name source expected =
    negative ~options:[ "-check-only" ] ~also:[ "main.bl:3:" ] name
      [ ("main.bl", "enable cuda;\n" ^ source) ]
      expected
  in
  "GPU launch validation"
  >::: [
         ( "check-only validates the kernel example" >:: fun context ->
           in_temp_dir ~prefix:"blink-gpu-launch" context (fun () ->
               write_sources (Sys.getcwd ())
                 [ ("main.bl", Core.In_channel.read_all gpu_example) ];
               check_gpu_frontend
                 [
                   "SLaunch(";
                   "inspect_threads, grid=Id(blocks, i32) -> (checked i32, 1, \
                    1)";
                   "block=Id(threads, i32) -> (checked i32, 1, 1)";
                   "Int(4096, u32) : u32";
                 ]) );
         invalid_launch "host function as a launch target"
           "fun host() {}\nfun main() { host<<<1, 1>>>(); }"
           "GPU launch target must be a named @global kernel";
         ( "bare array kernel emits a device entry point" >:: fun context ->
           in_temp_dir ~prefix:"blink-gpu-image" context (fun () ->
               write_sources (Sys.getcwd ())
                 [
                   ( "main.bl",
                     "enable cuda;\n\
                      @global fun kernel(data: [u32; 4]) { data[0] = 42; }" );
                 ];
               assert_success_silently "compile bare array kernel"
                 (cuda_command "main.bl");
               assert_contains ~substring:".visible .entry"
                 (Core.In_channel.read_all "new_output.ptx");
               assert_missing_outputs [ "new_output.ll" ]) );
       ]

let gpu_target_tests =
  let kernel = "@global fun kernel() {}" in
  let files = [ ("main.bl", kernel) ] in
  let cuda_files = [ ("main.bl", "enable cuda;\n" ^ kernel) ] in
  "GPU target selection"
  >::: [
         negative
           ~options:[ "--cuda-arch"; "sm_999" ]
           "invalid CUDA architecture prevents device and host output"
           [
             ( "main.bl",
               "enable cuda;\n\
                @global fun kernel() {} fun main() { kernel<<<1, 1>>>(); }" );
           ]
           "Unsupported GPU architecture sm_999";
         negative ~options:[ "--cuda-arch"; "" ] "empty CUDA architecture"
           cuda_files "--cuda-arch requires a GPU architecture";
         negative ~options:[ "--cuda-arch"; "sm_86" ]
           "CUDA architecture requires CUDA" files
           "--cuda-arch requires 'enable cuda;'";
         negative "kernel compilation requires the CUDA directive" files
           "main.bl[1.2-1.8]: GPU annotations require 'enable cuda;'.";
         negative ~options:[ "--cuda" ] "CUDA flag is no longer accepted"
           cuda_files "unknown flag";
         negative "unknown enable target"
           [ ("main.bl", "enable vulkan;") ]
           "main.bl[1.8-1.14]: Unknown enable target 'vulkan'.";
         negative "enable directive in a function"
           [ ("main.bl", "fun main() { enable cuda; }") ]
           "Parser Error";
         negative "enable directive after a declaration"
           [ ("main.bl", "fun main() {}\nenable cuda;") ]
           "Parser Error";
         negative ~options:cuda_arch_options
           "device exponentiation requires a library"
           [
             ( "main.bl",
               "enable cuda;\n\
                @global fun kernel(base: f32, power: f32) { let value = base \
                ** power; }" );
           ]
           "Floating-point exponentiation in GPU code requires device math \
            libraries";
         negative ~options:cuda_arch_options "unsupported wide GPU integer"
           [
             ( "main.bl",
               "enable cuda;\n\
                @global fun kernel(value: i128) { let quotient = value / 2; }"
             );
           ]
           "128-bit integers are not supported in GPU code generation";
         negative ~options:[ "-check-only" ]
           "checking an imported device helper requires the CUDA directive"
           [
             ("main.bl", "import helpers; fun main() {}");
             ("helpers.bl", "export @device fun helper() {}");
           ]
           "helpers.bl[1.9-1.15]: GPU annotations require 'enable cuda;'.";
       ]

let cuda_arch_detection_tests =
  let driver_dir = Filename.dirname (executable_path "libcuda.so.1") in
  let library_path =
    match Sys.getenv_opt "LD_LIBRARY_PATH" with
    | Some path when path <> "" -> driver_dir ^ ":" ^ path
    | _ -> driver_dir
  in
  let compile ?(options = []) mode filename =
    Printf.sprintf "LD_LIBRARY_PATH=%s BLINK_TEST_CUDA_DEVICE=%s %s"
      (Filename.quote library_path)
      (Filename.quote mode)
      (command ~options filename)
  in
  let with_cuda_source context f =
    in_temp_dir ~prefix:"blink-cuda-arch" context (fun () ->
        write_sources (Sys.getcwd ())
          [
            ( "main.bl",
              {|enable cuda;
@global fun kernel() {}
fun main() { kernel<<<1, 1>>>(); }|}
            );
          ];
        f ())
  in
  let check_target arch =
    let check filename =
      assert_contains ~substring:(".target " ^ arch)
        (Core.In_channel.read_all filename)
    in
    check "new_output.ptx";
    check "new_output.ll"
  in
  let rejects name mode expected =
    name >:: fun context ->
    with_cuda_source context (fun () ->
        assert_compiler_error ~expected:[ expected ] (compile mode "main.bl"))
  in
  "CUDA architecture detection"
  >::: [
         ( "targets the first visible device" >:: fun context ->
           with_cuda_source context (fun () ->
               assert_success_silently "detect CUDA architecture"
                 (compile "visible" "main.bl");
               check_target "sm_87") );
         ( "explicit architecture bypasses detection" >:: fun context ->
           with_cuda_source context (fun () ->
               assert_success_silently
                 "compile for a specific CUDA architecture"
                 (compile ~options:[ "--cuda-arch"; "sm_86" ] "forbidden"
                    "main.bl");
               check_target "sm_86") );
         ( "check-only bypasses detection" >:: fun context ->
           with_cuda_source context (fun () ->
               assert_success_silently "type-check a CUDA program"
                 (compile ~options:[ "-check-only" ] "forbidden" "main.bl");
               assert_missing_outputs compiler_outputs) );
         ( "host-only compilation bypasses detection" >:: fun context ->
           with_cuda_source context (fun () ->
               write_sources (Sys.getcwd ())
                 [
                   ("host.bl", "enable cuda;\nfun main() => i32 { return 42; }");
                 ];
               assert_success_silently "compile host-only source"
                 (compile "forbidden" "host.bl");
               assert_missing_outputs [ "new_output.ptx" ];
               compile_and_run ~expected_exit:42) );
         rejects "offline compilation requires an explicit architecture"
           "absent" "no visible CUDA device. Pass --cuda-arch";
         rejects "reports a detected architecture unsupported by LLVM"
           "unsupported" "Unsupported GPU architecture sm_997";
       ]

let gpu_image_tests =
  let device_files =
    [
      ( "helpers.bl",
        {|export @device fun position() => u32 {
    return threadIdx.x + threadIdx.y + threadIdx.z
         + blockIdx.x + blockIdx.y + blockIdx.z
         + blockDim.x + blockDim.y + blockDim.z
         + gridDim.x + gridDim.y + gridDim.z + (warpSize as u32);
}|}
      );
      ( "kernels.bl",
        {|enable cuda;
import position from helpers;
export @global fun inspect(limit: u32) {
    if position() >= limit { return; }
}|}
      );
    ]
  in
  let host_file =
    ( "main.bl",
      {|import inspect from kernels;
fun main() => i32 { inspect<<<(2, 3, 4), (4, 8, 2)>>>(64); return 42; }|}
    )
  in
  let inspect_ptx ~arch ~check_builtins =
    let ptx = Core.In_channel.read_all "new_output.ptx" in
    List.iter
      (fun substring -> assert_contains ~substring ptx)
      [ ".target " ^ arch; ".visible .entry _BLM1_7kernels_7inspect(" ];
    assert_bool "PTX contains no host main"
      (not (Core.String.is_substring ptx ~substring:"main("));
    if check_builtins then (
      assert_contains ~substring:"_BLM1_7helpers_8position" ptx;
      List.iter
        (fun register ->
          List.iter
            (fun axis -> assert_contains ~substring:(register ^ "." ^ axis) ptx)
            [ "x"; "y"; "z" ])
        [ "%tid"; "%ctaid"; "%ntid"; "%nctaid" ])
  in
  let emits name ~source_has_main ~arch ~optimization =
    name >:: fun context ->
    in_temp_dir ~prefix:"blink-gpu-image" context (fun () ->
        let source, files =
          if source_has_main then ("main.bl", host_file :: device_files)
          else ("kernels.bl", device_files)
        in
        write_sources (Sys.getcwd ()) files;
        assert_success_silently "compile CUDA image"
          (command ~options:[ "--cuda-arch"; arch; optimization ] source);
        assert_missing_outputs [ "new_output.o" ];
        if source_has_main then
          let ir = Core.In_channel.read_all "new_output.ll" in
          List.iter
            (fun substring -> assert_contains ~substring ir)
            [
              "define i32 @main(";
              "call void @blink_cuda_launch(";
              ".target " ^ arch;
            ]
        else assert_missing_outputs [ "new_output.ll" ];
        inspect_ptx ~arch ~check_builtins:(optimization = "-O0"))
  in
  "CUDA device images"
  >::: [
         emits "standalone PTX" ~source_has_main:false ~arch:"sm_53"
           ~optimization:"-O0";
         emits "PTX embedded in host IR" ~source_has_main:true ~arch:"sm_86"
           ~optimization:"-O2";
       ]

let cuda_host_launch_tests =
  let compile ~optimization files =
    write_sources (Sys.getcwd ()) files;
    assert_success_silently "compile CUDA host and device code"
      (cuda_command ~options:[ optimization ] "main.bl");
    assert_nonempty_file "new_output.ptx";
    link_native ~inputs:[ cuda_launch_stub ] ()
  in
  let launches optimization =
    "launch packs scalar arguments " ^ optimization >:: fun context ->
    in_temp_dir ~prefix:"blink-cuda-launch" context (fun () ->
        compile ~optimization
          [
            ( "kernels.bl",
              {|enable cuda;
export @global fun inspect(active: bool, a: i8, b: u16, c: i32, count: u64, x: f32, y: f64) {}
export @global fun noop() {}|}
            );
            ( "main.bl",
              {|import inspect, noop from kernels;
@C fun expect_step(step: i32);
fun grid() => (i64, u32) { expect_step(1); return (4294967295, 4); }
fun block() => (u8, i64, u128) { expect_step(2); return (4, 8, 2); }
fun active() => bool { expect_step(3); return true; }
fun count() => u64 { expect_step(4); return 4294967299; }
fun main() => i32 {
    inspect<<<grid(), block()>>>(active(), -8, 65530, -42, count(), 1.25, -2.5);
    expect_step(6);
    noop<<<1, 1>>>();
    expect_step(8);
    return 42;
}|}
            );
          ];
        Unix.mkdir "run" 0o700;
        assert_exit_code 42 "cd run && timeout 10 ../program")
  in
  let rejects optimization (name, declaration, config, diagnostic) =
    name ^ " " ^ optimization >:: fun context ->
    in_temp_dir ~prefix:"blink-cuda-geometry" context (fun () ->
        let source =
          Printf.sprintf
            {|enable cuda;
@global fun inspect() {}
fun main() => i32 {
  let bad: %s;
  inspect<<<%s>>>();
  return 42;
}|}
            declaration config
        in
        compile ~optimization [ ("main.bl", source) ];
        assert_exit_code 1 "timeout 10 ./program 2> launch.stderr";
        assert_contains ~substring:diagnostic
          (Core.In_channel.read_all "launch.stderr"))
  in
  "CUDA host launches"
  >::: List.concat_map
         (fun optimization ->
           launches optimization
           :: List.map (rejects optimization)
                [
                  ("zero grid", "i32 = 0", "bad, 1", "main.bl[5.13-5.16] grid.x");
                  ( "negative signed grid before truncation",
                    "i64 = -4294967295",
                    "bad, 1",
                    "main.bl[5.13-5.16] grid.x" );
                  ( "oversized unsigned block axis before truncation",
                    "u128 = 18446744073709551617",
                    "1, (1, bad)",
                    "main.bl[5.20-5.23] block.y" );
                ])
         optimization_levels

let cuda_buffer_launch_tests =
  let example = executable_path "../../../../examples/cu/vector_add.bl" in
  let selective = executable_path "fixtures/cuda_array_driver/transfers.bl" in
  let class_example = executable_path "fixtures/cuda/class_buffer.bl" in
  let graph_example = executable_path "fixtures/cuda/class_graph.bl" in
  let runtime = executable_path "../../../../runtime/cuda_launch.c" in
  let driver = executable_path "fixtures/cuda_array_driver/driver.c" in
  let compile ?(store = "st.global.f32") optimization source =
    let name = Filename.basename source in
    write_sources (Sys.getcwd ()) [ (name, Core.In_channel.read_all source) ];
    assert_success_silently "compile CUDA buffer kernel"
      (cuda_command ~options:[ optimization ] name);
    assert_contains ~substring:store (Core.In_channel.read_all "new_output.ptx");
    link_native ~inputs:[ "-I" ^ Filename.dirname driver; runtime; driver ] ()
  in
  "CUDA buffer transfers"
  >::: List.concat_map
         (fun optimization ->
           [
             ( "class graph " ^ optimization >:: fun context ->
               in_temp_dir ~prefix:"blink-cuda-graph" context (fun () ->
                   compile ~store:"st.global" optimization graph_example;
                   assert_exit_code 0 "timeout 10 ./program") );
             ( "classes " ^ optimization >:: fun context ->
               in_temp_dir ~prefix:"blink-cuda-classes" context (fun () ->
                   compile ~store:"st.global" optimization class_example;
                   assert_bool "host initializers stay out of the device image"
                     (not
                        (Core.String.is_substring
                           (Core.In_channel.read_all "new_output.ptx")
                           ~substring:"default_value"));
                   assert_exit_code 0 "timeout 10 ./program") );
             ( "annotated " ^ optimization >:: fun context ->
               in_temp_dir ~prefix:"blink-cuda-transfers" context (fun () ->
                   compile optimization selective;
                   assert_exit_code 0 "timeout 10 ./program") );
             ( "vector addition " ^ optimization >:: fun context ->
               in_temp_dir ~prefix:"blink-cuda-arrays" context (fun () ->
                   compile optimization example;
                   assert_exit_code 0 "timeout 10 ./program > program.stdout";
                   assert_equal "Blink CUDA vector addition passed\n"
                     (Core.In_channel.read_all "program.stdout");
                   List.iter
                     (fun (stage, operation) ->
                       assert_exit_code 1
                         ("BLINK_CUDA_FAIL=" ^ stage
                        ^ " timeout 10 ./program > program.stdout 2> \
                           program.stderr");
                       assert_equal ""
                         (Core.In_channel.read_all "program.stdout");
                       let diagnostic =
                         Core.In_channel.read_all "program.stderr"
                       in
                       assert_contains ~substring:"vector_add.bl[" diagnostic;
                       assert_contains ~substring:(operation ^ " failed")
                         diagnostic)
                     [
                       ("upload", "cuMemcpyHtoD");
                       ("synchronize", "cuCtxSynchronize");
                       ("download", "cuMemcpyDtoH");
                     ]) );
           ])
         optimization_levels

let cuda_shared_memory_test =
  let example = executable_path "fixtures/cuda/shared_memory.bl" in
  "CUDA scalar and array shared storage" >:: fun context ->
  in_temp_dir ~prefix:"blink-cuda-shared" context (fun () ->
      write_sources (Sys.getcwd ())
        [ ("shared_memory.bl", Core.In_channel.read_all example) ];
      assert_success_silently "compile CUDA shared storage"
        (cuda_command ~options:[ "-O0" ] "shared_memory.bl");
      let ptx = Core.In_channel.read_all "new_output.ptx" in
      List.iter
        (fun substring -> assert_contains ~substring ptx)
        [
          ".shared .align 4 .b8";
          "_$_tile[16];";
          ".shared .align 4 .u32";
          "_$_first;";
          "st.shared.u32";
          "cvta.shared.u64";
        ];
      assert_contains ~substring:"call void @blink_cuda_launch_buffers"
        (Core.In_channel.read_all "new_output.ll"))

let cuda_module_shared_tests =
  let read_fixture filename =
    Core.In_channel.read_all (executable_path ("fixtures/cuda/" ^ filename))
  in
  let shared_state = read_fixture "shared_state.bl" in
  let compiles optimization =
    "module and helper use one shared symbol " ^ optimization >:: fun context ->
    in_temp_dir ~prefix:"blink-cuda-module-shared" context (fun () ->
        write_sources (Sys.getcwd ())
          [
            ("shared_state.bl", shared_state);
            ("main.bl", read_fixture "module_shared.bl");
          ];
        assert_success_silently "compile module-scoped CUDA shared storage"
          (cuda_command ~options:[ optimization ] "main.bl");
        let ptx = Core.In_channel.read_all "new_output.ptx" in
        let declarations =
          Core.String.split_lines ptx
          |> List.filter (fun line ->
              Core.String.is_substring line ~substring:".shared .align"
              && Core.String.is_substring line
                   ~substring:"shared_state_4tile[256]")
        in
        assert_equal ~printer:string_of_int 1 (List.length declarations);
        assert_contains ~substring:"st.shared.u32" ptx;
        assert_contains ~substring:"bar.sync" ptx)
  in
  "CUDA module shared storage"
  >::: [
         compiles "-O0";
         compiles "-O2";
         negative ~options:[ "-check-only" ] ~also:[ "main.bl:2:" ]
           "host reading an imported shared array"
           [
             ("shared_state.bl", shared_state);
             ( "main.bl",
               "import tile, from shared_state;\n\
                fun main() => u32 { return tile[0]; }" );
           ]
           "Shared storage is only available in @device and @global functions";
         negative ~options:[ "-check-only" ]
           ~also:[ "Type Error: Error at"; "main.bl:1:" ]
           "rejects module shared storage without the CUDA directive"
           [ ("main.bl", "shared tile: [u32; 4];") ]
           "Shared storage requires 'enable cuda;'.";
         negative ~options:[ "-check-only" ]
           ~also:[ "Type Error: Error at"; "main.bl:1:" ]
           "rejects function shared storage without the CUDA directive"
           [ ("main.bl", "@global fun kernel() { shared tile: [u32; 4]; }") ]
           "Shared storage requires 'enable cuda;'.";
       ]

let cuda_block_sync_tests =
  let example = executable_path "../../../../examples/cu/block_sync.bl" in
  let assert_barrier () =
    let ptx = Core.In_channel.read_all "new_output.ptx" in
    assert_contains ~substring:"bar.sync0;"
      (Core.String.filter ptx ~f:(fun c -> not (Core.Char.is_whitespace c)))
  in
  let emits optimization =
    "emits barrier " ^ optimization >:: fun context ->
    in_temp_dir ~prefix:"blink-cuda-sync" context (fun () ->
        write_sources (Sys.getcwd ())
          [ ("block_sync.bl", Core.In_channel.read_all example) ];
        assert_success_silently "compile CUDA block synchronization"
          (cuda_command ~options:[ optimization ] "block_sync.bl");
        assert_barrier ())
  in
  "GPU block synchronization"
  >::: [
         emits "-O0";
         emits "-O2";
         ( "emits barrier in a device helper" >:: fun context ->
           in_temp_dir ~prefix:"blink-cuda-sync-helper" context (fun () ->
               write_sources (Sys.getcwd ())
                 [
                   ( "main.bl",
                     "enable cuda;\n\
                      @device fun wait() { sync(); }\n\
                      @global fun kernel() { wait(); }" );
                 ];
               assert_success_silently "compile CUDA helper with a barrier"
                 (cuda_command "main.bl");
               assert_barrier ()) );
         negative ~options:[ "-check-only" ] ~also:[ "main.bl:1:" ]
           "reports a host sync call at its source"
           [ ("main.bl", "fun main() { sync(); }") ]
           "sync() is only available in @device and @global functions";
         negative ~options:[ "-check-only" ]
           ~also:[ "Type Error: Error at"; "main.bl:3:9:" ]
           "type checking rejects sync without the CUDA directive"
           [
             ( "main.bl",
               {|@global fun kernel() {
    if blockIdx.x == 0 {
        sync();
    }
}|}
             );
           ]
           "sync() requires 'enable cuda;'.";
       ]

let refined_local value =
  [
    ( "main.bl",
      Printf.sprintf
        {|type Natural = { v: i32 | v >= 0 };
fun main() => i32 {
    const x: Natural = %s;
    return x;
}|}
        value );
  ]

let contract_program ~refined =
  let ty, contract, check =
    if refined then
      ("Natural", "requires {valid(x)} ensures {result==x+1}", "assert y==42;")
    else ("i32", "", "")
  in
  [
    ("helpers.bl", "export pure fun valid(n:i32)=>bool{return n<100;}");
    ( "model.bl",
      Printf.sprintf
        {|import valid from helpers;
type Natural = {n:i32 | n>=0};
export fun inc(x:%s)=>%s %s {
    x += 1;
    return x;
}|}
        ty ty contract );
    ( "main.bl",
      Printf.sprintf
        {|import model as m;
fun main()=>i32 {
    const y=m.inc(41);
    %s
    return y;
}|}
        check );
  ]

let pure_program ~refined =
  let modifier, alias, ty =
    if refined then ("pure ", "type Digit = {v:char | d.isDigit(v)};", "Digit")
    else ("", "", "char")
  in
  [
    ( "digits.bl",
      Printf.sprintf
        {|%sfun inRange(c:char) => bool;
export %sfun isDigit(c:char) => bool {return inRange(c);}
%sfun inRange(c:char) => bool {return c >= '0' and c <= '9';}|}
        modifier modifier modifier );
    ( "main.bl",
      Printf.sprintf
        {|import digits as d;
import isDigit from digits;
%s
fun checked(c:char) => i32 {
    if isDigit(c) {
        const digit:%s = c;
        return 42;
    }
    return 0;
}
fun main() => i32 {return checked('7');}|}
        alias ty );
  ]

let imported_composition n =
  [
    ( "model.bl",
      {|type Positive = { p: i32 | p > 0 };
type Even = { e: i32 | e % 2 == 0 };
export type PositiveEven = Positive and Even;|}
    );
    ( "main.bl",
      Printf.sprintf
        {|import model as m;
type Small = { x: m.PositiveEven | x <= 100 };
fun halve(n: Small) => i32 { return n / 2; }
fun main() => i32 { return halve(%d); }|}
        n );
  ]

let imported_function arg =
  [
    ( "model.bl",
      {|export type Natural = { n: i32 | n >= 0 };
type Positive = { p: Natural | p > 0 };
export fun prev(n: Positive) => Natural { return n - 1; }|}
    );
    ( "main.bl",
      Printf.sprintf
        {|import prev, Natural from model;
fun main() => i32 {
    const answer: Natural = prev(%d);
    return answer;
}|}
        arg );
  ]

let invalid_result =
  [
    ( "main.bl",
      {|type Natural = { n: i32 | n >= 0 };
fun prev(n: Natural) => Natural {
    return n - 1;
}
fun main() => i32 { return 0; }|}
    );
  ]

let invalid_write =
  [
    ("model.bl", "export type Natural = { n: i32 | n >= 0 };");
    ( "main.bl",
      {|import Natural from model;
fun update<T>(item:T) {
    let n: Natural = 1;
    n -= 1;
    n -= 1;
}
fun main() { update(42); }|}
    );
  ]

let refinement_tests =
  let local_copy name body expected =
    negative ~options:[ "-check-only" ] name
      [
        ( "main.bl",
          "type Natural = { v: i32 | v >= 0 }; fun main() { " ^ body ^ " }" );
      ]
      expected
  in
  "refinements"
  >::: [
         negative ~options:[ "-check-only" ]
           ~also:[ "main.bl:2:"; "model.bl[2." ]
           "precondition connects call and contract across modules"
           [
             ("model.bl", {|export fun take(x:i32)
requires {x>0} {}|});
             ("main.bl", {|import take from model;
fun main(){take(0);}|});
           ]
           "Precondition of model.take failed";
         negative
           ~also:[ "main.bl:3:"; "main.bl[2."; "x =" ]
           "normal compilation rejects a broken guarantee before lowering"
           [
             ("main.bl", {|fun f(x:i32)=>i32
ensures {result==x}
{return 0;}|});
           ]
           "Postcondition of main.f failed";
         negative ~options:[ "-check-only" ] ~also:[ "main.bl:1:"; "n =" ]
           "assertion reports a counterexample"
           [ ("main.bl", "fun f(n:i32){assert n>0;}") ]
           "Assertion failed";
         ( "check-only verifies contracts without output" >:: fun context ->
           in_temp_dir ~prefix:"blink-contract" context (fun () ->
               write_sources (Sys.getcwd ()) (contract_program ~refined:true);
               assert_success_silently "check contract"
                 (command ~options:[ "-check-only" ] "main.bl");
               assert_missing_outputs compiler_outputs) );
         negative ~options:[ "-check-only" ] ~also:[ "main.bl:3:" ]
           "reject non-digit with a pure predicate"
           [
             ( "main.bl",
               {|type Digit = {v:char | isDigit(v)};
pure fun isDigit(c:char) => bool {return c >= '0' and c <= '9';}
fun main() {const x:Digit = 'a';}|}
             );
           ]
           "Failed predicate of 'main.Digit'";
         negative ~options:[ "-check-only" ]
           ~also:[ "enabled = false"; "n = 0"; "main.bl:4:" ]
           "show both sorts in a counterexample for a saved guard"
           [
             ( "main.bl",
               {|type Positive = { v: i32 | v > 0 };
fun f(n: i32, enabled: bool) {
    const ok = enabled or n != 0;
    if not ok { const bad: Positive = n; }
}|}
             );
           ]
           "Verification Error";
         negative ~options:[ "-check-only" ]
           ~also:
             [
               "main.bl:4:34";
               "model.bl[3.28-3.45]";
               "Argument 'n' of main.halve";
             ]
           "locate the failed inherited composition across modules"
           (imported_composition 83) "Failed predicate of 'model.PositiveEven'";
         negative ~options:[ "-check-only" ] ~also:[ "main.bl:3:16" ]
           "point at incompatible composition operand"
           [
             ( "main.bl",
               {|type A = { x: i32 | x > 0 };
type B = { y: u32 | y > 0 };
type C = A and B;|}
             );
           ]
           "Expected i32, found u32";
         negative ~options:[ "-check-only" ]
           ~also:[ "main.bl:3:34"; "model.Positive"; "model.bl[2." ]
           "reject bad imported argument" (imported_function 0)
           "Argument 'n' of model.prev";
         negative ~options:[ "-check-only" ]
           ~also:[ "main.bl:3:12"; "n = 0"; "main.Natural" ]
           "verify unused function results" invalid_result
           "Return value of main.prev";
         negative ~options:[ "-check-only" ]
           ~also:
             [
               "main.bl:3:24"; "Value -1"; "main.Natural"; "main.bl[1.27-1.33]";
             ]
           "check-only rejects a negative natural" (refined_local "-1")
           "Verification Error";
         local_copy "a narrowing cast discards the source predicate"
           "const seed: Natural = 255; const x: Natural = seed as i8;"
           "Value -1 does not satisfy refinement";
         negative ~options:[ "-check-only" ]
           ~also:
             [
               "main.bl:5:23";
               "main.Positive";
               "Counterexample: n = 0";
               "main.bl[2.";
             ]
           "zero copied from an imported natural fails a positive check"
           [
             ("model.bl", "export type Natural = { n: i32 | n >= 0 };");
             ( "main.bl",
               {|import Natural from model;
type Positive = { x: i32 | x > 0 };
fun main() {
  const n: Natural = 0;
  const p: Positive = n;
}|}
             );
           ]
           "does not satisfy refinement";
         negative ~options:[ "-check-only" ]
           ~also:[ "main.bl:5:5"; "model.Natural"; "model.bl[1."; "n = 0" ]
           "check-only locates a write in a generic body" invalid_write
           "Verification Error";
         ( "proofs leave generated IR unchanged" >:: fun context ->
           in_temp_dir ~prefix:"blink-erasure" context (fun () ->
               let compile program ~refined =
                 write_sources (Sys.getcwd ()) (program ~refined);
                 assert_success_silently "compile for IR comparison"
                   (command "main.bl");
                 Core.In_channel.read_all "new_output.ll"
               in
               List.iter
                 (fun program ->
                   let plain = compile program ~refined:false in
                   assert_equal ~msg:"proofs must erase completely" plain
                     (compile program ~refined:true))
                 [ pure_program; contract_program ]) );
         negative ~options:[ "-check-only" ]
           ~also:
             [
               "main.bl:7:";
               "Counterexample: a = 10, b = 20, c = 0.";
               "main.bl[2.";
             ]
           "arithmetic counterexample preserves both initializers"
           [
             ( "main.bl",
               {|type Small = { v: i32 | v >= 0 and v <= 100 };
type Positive = { n: i32 | n > 0 };
fun main() {
    const a: Small = 10;
    const b: Small = 20;
    const c = b - a * 2;
    const d: Positive = c * 2;
}|}
             );
           ]
           "Expression does not satisfy refinement 'main.Positive'";
         negative ~also:[ "main.bl:4:"; "n = 0" ]
           "ordinary compilation reports a possible zero at the division"
           [
             ( "main.bl",
               {|type Natural = { n: i32 | n >= 0 };
fun main() {
    const n: Natural = 0;
    const q = 42 / n;
    const x: Natural = q;
}|}
             );
           ]
           "Divisor may be zero";
         local_copy "an iterator hides the outer refinement"
           "const n: Natural = 42; for n in -1..2 { const x: Natural = n; }"
           "does not satisfy refinement";
         local_copy "captured variables are mutable within a lambda"
           "const n = 42; let f = fn[n]() -> i32 { n = -1; const x: Natural = \
            n; return x; };"
           "Verification Error";
         negative ~options:[ "-check-only" ]
           "base type checked before verification" (refined_local "true")
           "Type Error";
         negative ~options:[ "-check-only" ]
           "unsupported predicates fail closed"
           [
             ( "main.bl",
               "type T = { x: i32 | (x & 1) == 0 }; fun main() { const y: T = \
                0; }" );
           ]
           "Unsupported integer expression";
         negative ~options:[ "-check-only" ]
           ~also:[ "model.Natural"; "model.bl[1." ]
           "generic body checks an inherited predicate through an import"
           [
             ( "model.bl",
               {|type Natural = { n: i32 | n >= 0 };
export type Small = { v: Natural | v < 10 };|}
             );
             ( "main.bl",
               {|import Small from model;
type Count = Small;
fun f<T>(x: T) { const n: Count = -1; }
fun main() { f(42); }|}
             );
           ]
           "main.Count";
       ]

let matrix_example = executable_path "../../../../examples/matrix.bl"

let matrix_allocations context =
  in_temp_dir ~prefix:"blink-matrix" context (fun () ->
      Core.Out_channel.write_all "main.bl"
        ~data:(Core.In_channel.read_all matrix_example);
      assert_success_silently "matrix example"
        (command
           ~options:[ "-O0"; "-stdlib-root"; Filename.dirname stdlib_source ]
           "main.bl");
      (* Two unique arrays and three matrix objects use malloc. Only the result
         buffer needs calloc. Every allocation must be released exactly once. *)
      Core.Out_channel.write_all "observe.c"
        ~data:
          {|#include <stdio.h>
#include <stdlib.h>
void *__real_malloc(size_t);
void *__real_calloc(size_t, size_t);
void __real_free(void *);
static int allocations, buffers, releases;
void *__wrap_malloc(size_t size) { ++allocations; return __real_malloc(size); }
void *__wrap_calloc(size_t n, size_t size) { ++buffers; return __real_calloc(n, size); }
void __wrap_free(void *p) { ++releases; __real_free(p); }
__attribute__((destructor)) static void report(void) {
    printf("%d %d %d", allocations, buffers, releases);
}
|};
      link_native
        ~inputs:[ "observe.c"; "-Wl,--wrap=malloc,--wrap=calloc,--wrap=free" ]
        ();
      assert_exit_code 42 "timeout 10 ./program > counts";
      assert_equal ~printer:Fun.id "5 1 6" (Core.In_channel.read_all "counts"))

let suite =
  "module native integration"
  >::: List.concat
         [
           [
             negative ~options:[ "-check-only" ]
               ~also:[ "main.bl:6:10"; "main.bl[5.8-5.14]" ]
               "a consuming call invalidates the caller's owner"
               [
                 ( "main.bl",
                   {|class Item { let value = 42; }
fun take(x: Unique<Item>) {}
fun main() => i32 {
  let x = unique Item {};
  take(move x);
  return x.value;
}|}
                 );
               ]
               "Use of moved owner x";
             refinement_tests;
             gpu_launch_tests;
             gpu_target_tests;
             cuda_arch_detection_tests;
             gpu_image_tests;
             cuda_host_launch_tests;
             cuda_buffer_launch_tests;
             cuda_shared_memory_test;
             cuda_module_shared_tests;
             cuda_block_sync_tests;
             ( "CUDA array transfer size preserves the full array length"
             >:: fun context ->
               skip_if (Sys.word_size < 64)
                 "Large array types require a 64-bit host";
               in_temp_dir ~prefix:"blink-cuda-array-size" context (fun () ->
                   write_sources (Sys.getcwd ())
                     [
                       ( "main.bl",
                         {|enable cuda;
type Buffer = [u8; 4294967297];
@C fun buffer() => Buffer;
@global(in=[data]) fun use(data: Buffer) {}
fun main() { use<<<1, 1>>>(buffer()); }|}
                       );
                     ];
                   assert_success_silently
                     "compile a kernel with a large buffer"
                     (cuda_command "main.bl");
                   assert_contains ~substring:"i64 4294967297"
                     (Core.In_channel.read_all "new_output.ll")) );
             ( "check-only GPU module graph" >:: fun context ->
               in_temp_dir ~prefix:"blink-gpu-frontend" context (fun () ->
                   write_sources (Sys.getcwd ())
                     [
                       ("cuda_config.bl", "enable cuda;\nenable cuda;");
                       ( "helpers.bl",
                         {|import cuda_config;
export @device fun position() => u32 {
    return blockIdx.x * blockDim.x + threadIdx.x;
}
export @device fun touch(value: u32) {}
export @device fun warpSize() => i32 { return 7; }|}
                       );
                       ( "main.bl",
                         {|import helpers as gridDim;
import touch, warpSize from helpers;
export @global fun inspect(limit: u32) {
    let tid = gridDim.position();
    let named = warpSize();
    if tid < limit { touch(tid); }
}
fun main() => i32 { return 0; }|}
                       );
                     ];
                   check_gpu_frontend
                     [ "@global"; "@device"; "Gpu_builtin(threadIdx.x, u32)" ])
             );
             negative ~options:[ "-check-only" ] ~also:[ "main.bl:1:" ]
               "host call to imported device helper"
               [
                 ("helpers.bl", "export @device fun f() {} ");
                 ("main.bl", "import helpers; fun main() { helpers.f(); }");
               ]
               "Host code cannot call @device";
             negative ~options:[ "-check-only" ] ~also:[ "main.bl:1:" ]
               "host GPU builtin is resolved for a type diagnostic"
               [ ("main.bl", "fun main() => u32 { return threadIdx.x; }") ]
               "only available in @device and @global";
             negative ~options:[ "-check-only" ] ~also:[ "main.bl:1:" ]
               "GPU annotation arguments are diagnosed before resolution"
               [ ("main.bl", "@device(unknown) fun f() {}") ]
               "GPU annotations do not take arguments";
             negative
               ~options:[ "-check-only"; "-print-desugared-ast" ]
               "check-only cannot print the desugared AST"
               [ ("main.bl", "fun main() => i32 { return 42; }") ]
               "-print-desugared-ast requires code generation";
           ];
           native "signed quotient and remainder agree with verification"
             [
               ( "main.bl",
                 {|type Answer = { v: i32 | v == 42 };
fun main() => i32 {
    const x = -7;
    const y = -3;
    const q = x / y;
    const r = x % y;
    const result: Answer = q * 20 - r * 2;
    return result;
}|}
               );
             ];
           native "contract with imported pure predicate"
             (contract_program ~refined:true);
           native "imported pure guard proves a qualified predicate"
             (pure_program ~refined:true);
           native "composed refinement across modules" (imported_composition 84);
           native "refined function across modules" (imported_function 43);
           native "guarded countdown keeps its saved value"
             [
               ( "main.bl",
                 {|type Natural = { v: i32 | v >= 0 };
type Zero = { v: i32 | v == 0 };
fun main() => i32 {
    let count: Natural = 42;
    const saved = count;
    while count > 0 { count -= 1; }
    const done: Zero = count;
    return saved + done;
}|}
               );
             ];
           native "refined compound assignments use ordinary arithmetic"
             [
               ( "main.bl",
                 {|type Natural = { v: i32 | v >= 0 };
fun main() => i32 {
    let n: Natural = 100;
    n %= 60;
    n += 4;
    n -= 2;
    n *= 2;
    n /= 2;
    return n;
}|}
               );
             ];
           native "prove a subtype through an imported alias and two binders"
             [
               ( "model.bl",
                 {|type Positive = { p: i32 | p > 0 };
export type Small = { s: Positive | s <= 100 };|}
               );
               ( "main.bl",
                 {|import model;
type Count = model.Small;
type Natural = { n: i32 | n >= 0 };
fun main() => i32 {
    const count: Count = 42;
    const n: Natural = count;
    const answer: Count = n;
    return answer;
}|}
               );
             ];
           native "imported owners preserve the defining module's generic class"
             [
               ( "model.bl",
                 {|export class Box<T> { let value: T; }
export type Owned = Unique<Box<i32>>;
export fun make() => Owned { return unique Box<i32> { value = 41 }; }
export fun read<T>(box: Unique<Box<T>>) => T { return box.value; }|}
               );
               ( "main.bl",
                 {|import model as m;
fun bump(value: m.Owned) => Unique<m.Box<i32>> {
  value.value += 1;
  return move value;
}
fun main() => i32 {
  let a: m.Owned = m.make();
  let b = bump(move a);
  return m.read(move b);
}|}
               );
             ];
           native "tuple aliases generic inference and module-owned elements"
             [
               ( "model.bl",
                 {|export interface Value { let value: i32; }
export class Box impl Value { let value: i32; }
export type Entry = (Box, i32);
export fun make() => Entry { return (new Box { value = 40 }, 2); }
export fun first<T,U>(entry: (T,U)) => T { return entry[0]; }
export fun read(entry: (Value, i32)) => i32 { return entry[0].value + entry[1]; }
|}
               );
               ( "main.bl",
                 {|import Entry, make, first, read, from model;
import model as m;
fun main() => i32 {
  let entry: Entry = make();
  let (box, extra): (m.Box, i32) = entry;
  if first(entry) != box { return 1; }
  let result = read((box, extra));
  free box;
  return result;
}|}
               );
             ];
           native "tuple closure elements cross module boundary"
             [
               ( "helper.bl",
                 {|export type Bundle = ((i32) -> i32, i32);
export fun make(base: i32) => Bundle {
  return (fn[base](value) { return base + value; }, 2);
}|}
               );
               ( "main.bl",
                 {|import helper;
fun main() => i32 {
  let (callback, value): helper.Bundle = helper.make(40);
  let result = callback(value);
  free callback;
  return result;
}|}
               );
             ];
           native
             "scalar and callable aliases preserve defaults and heap arrays"
             [
               ( "main.bl",
                 {|type Number = i32;
type Byte = u8;
type Real = f32;
type Text = string;
type Flag = bool;
type Numbers = [Byte; 2];
type Callback = (Number) -> Number;
type Factory = () -> Callback;
type Notify = () -> void;
@C fun strlen(value: Text) => u64;
const base: Byte = 40;
const fraction: Real = 0.5;
const text: Text = "aliases";
let total: Number;
let enabled: Flag = true;
fun add(value: Number) => Number { return value + 2; }
fun factory() => Callback { return add; }
fun values() => Numbers { return new [base, 2]; }
fun main() => i32 {
  let defaults: Numbers;
  let zero: Real;
  let empty: Text;
  let flag: Flag;
  if defaults[0] != 0 or zero != 0.0 or strlen(empty) != 0 or flag { return 1; }
  if fraction != 0.5 or strlen(text) != 7 or not enabled { return 2; }
  let maker: Factory = factory;
  let callback: Callback = maker();
  let numbers: Numbers = values();
  let notify: Notify = fn[]() { total += 1; };
  notify();
  if total != 1 { return 3; }
  let result = callback(numbers[0]);
  free numbers, notify, callback, maker;
  return result;
}|}
               );
             ];
           native
             "aliases share representations and specializations across modules"
             [
               ( "types.bl",
                 {|type Number = i32;
export type Callback = (Number) -> Number;
export type IntBox = Box<Number>;
export type View = Value<Number>;
export type Pair = [Number; 2];
export type CInt = Number;
@C fun abs(value: CInt) => CInt;
export interface Value<T> { let value: T; }
class Box<T> impl Value<T> { let value: T; }
export fun make(value: Number) => IntBox { return new IntBox { value = abs(value) }; }
export fun identity<T>(value: T) => T { return value; }|}
               );
               ( "other.bl",
                 {|import IntBox from types;
import types as t;
@C fun abs(value: i32) => i32;
export fun apply(box: IntBox, f: t.Callback) => i32 { return f(abs(box.value)); }
export fun read<T impl t.View>(value: T) => i32 { return value.value; }|}
               );
               ( "main.bl",
                 {|import Callback, IntBox, Pair, CInt, make, identity from types;
import types as t;
import apply, read from other;
const base: CInt = 40;
fun main() => i32 {
  let box: IntBox = identity(make(-base));
  let same: t.IntBox = box;
  let view: t.View = same;
  let pair: Pair = [read(view), 2];
  let f: Callback = fn[pair](x: CInt) -> CInt { return x + pair[1]; };
  let result = apply(box, f);
  free f, box;
  return result;
}|}
               );
             ];
           [
             negative "alias cycles carry declaration locations"
               [
                 ( "helper.bl",
                   "export type First = Second; type Second = First;" );
                 ("main.bl", "import helper; fun main() => i32 { return 0; }");
               ]
               ~also:[ "Cyclic type alias"; "First"; "Second" ]
               "helper.bl:1:";
           ];
           native "named imports share global storage and function identities"
             [
               ( "state.bl",
                 {|export let count = 40;
export const step = 2;
export fun read() => i32 { return count; }|}
               );
               ( "other.bl",
                 {|import count, step from state;
export fun bump() { count += step; }|}
               );
               ( "main.bl",
                 {|import count, step, read, from state;
import state as storage;
import bump from other;
const increment = step;
fun main() => i32 {
  bump();
  if count != storage.count { return 1; }
  count -= increment;
  storage.count += increment;
  let getter: () -> i32 = read;
  let closure: () -> i32 = fn[]() { return count; };
  if getter() != closure() { return 2; }
  return getter();
}|}
               );
             ];
           native "named generic nominal imports and constrained inference"
             [
               ( "contracts.bl",
                 {|export interface Value<T> { let item: T; fun get() => T; }
export fun read<T impl Value<U>, U>(value: T, fallback: U) => U { return value.get(); }|}
               );
               ( "boxes.bl",
                 {|import Value from contracts;
fun secret() => i32 { return 40; }
export class Box<T> impl Value<T> {
  let item: T;
  fun get() => T { return item; }
  fun base() => i32 { return secret(); }
}
export fun wrap<T>(item: T) => Box<T> { return new Box<T> { item = item }; }|}
               );
               ( "main.bl",
                 {|import Value, read from contracts;
import Box, wrap, from boxes;
import boxes as qualified;
fun secret() => i32 { return 0; }
fun main() => i32 {
  let box: Box<i32> = wrap(2);
  let same: qualified.Box<i32> = box;
  let view: Value<i32> = same;
  let other = new Box<i32> { item = 0 };
  let result = box.base() + read(view, 0) + other.get();
  free box, other;
  return result;
}|}
               );
             ];
           native "named imports allow lexical shadowing and keep C symbols"
             [
               ( "helper.bl",
                 {|export @C fun abs(value: i32) => i32;
export fun answer() => i32 { return 42; }|}
               );
               ( "main.bl",
                 {|import answer, abs from helper;
class Box { let answer: i32 = 42; fun get() => i32 { return answer; } }
fun read(answer: i32) => i32 { return abs(-answer); }
fun main() => i32 {
  let box = new Box {};
  if box.get() != answer() { return 1; }
  free box;
  let answer = answer();
  let f: (i32) -> i32 = fn[answer](value) { return answer + value; };
  let g: (i32) -> i32 = fn[](answer) { return answer; };
  for answer in [0] { if answer != 0 { return 2; } }
  return read(f(g(0)));
}|}
               );
             ];
           [
             negative "unused private named import reports its source"
               [
                 ("helper.bl", "const hidden = 42;");
                 ( "main.bl",
                   "\n\
                    import hidden from helper; fun main() => i32 { return 0; }"
                 );
               ]
               ~also:[ "main.bl[2.8-2.14]" ] "is private";
             negative "named constant remains read only"
               [
                 ("helper.bl", "export const count = 42;");
                 ( "main.bl",
                   "import count from helper; fun main() => i32 { count += 1; \
                    return count; }" );
               ]
               "constant";
           ];
           native "generic interfaces share specializations across importers"
             [
               ( "contracts.bl",
                 {|export interface Value<T> { let item: T; fun get() => T; }
export fun read<T>(x: Value<T>) => T { return x.get(); }|}
               );
               ( "boxes.bl",
                 {|import contracts as c;
export class Box<T> impl c.Value<T> {
  let padding: bool = false; let item: T;
  fun get() => T { return item; }
}
export fun wrap<T>(x: T) => c.Value<T> { return new Box<T> { item = x }; }|}
               );
               ( "other.bl",
                 {|import contracts;
export fun add(x: contracts.Value<i32>) { x.item += 2; }|}
               );
               ( "main.bl",
                 {|import contracts as c; import boxes as b; import other;
fun main() => i32 {
  let concrete = new b.Box<i32> { item = 20 };
  let view = b.wrap(20);
  other.add(view);
  let result = c.read(concrete) + c.read(view);
  free concrete, view;
  return result;
}|}
               );
             ];
           [
             negative "conflicting imported interface specializations"
               [
                 ("contracts.bl", "export interface I<T> {}");
                 ( "main.bl",
                   "import contracts as c; class C impl c.I<i32>, c.I<bool> {} \
                    fun main() => i32 { return 0; }" );
               ]
               "Conflicting specializations";
           ];
           native "imported generic classes share specialization identities"
             [
               ( "boxes.bl",
                 {|fun secret() => i32 { return 40; }
export class Box<Element> { let item: Element; fun base() => i32 { return secret(); } }
export fun wrap<T>(x: T) => Box<T> { return new Box<T> { item = x }; }
export fun read<T>(box: Box<T>) => T { return box.item; }
|}
               );
               ( "main.bl",
                 {|import boxes as b;
class Element {}
fun secret() => i32 { return 1; }
fun main() => i32 {
  let first: b.Box<i32> = b.wrap(2);
  let nested = new b.Box<b.Box<i32>> { item = first };
  let result = b.read(nested).base() + b.read(first);
  free nested, first;
  return result;
}|}
               );
             ];
           native "imported interface fields, globals, and generic values"
             [
               ( "contracts.bl",
                 "export interface Counter { let count: i32; const label: \
                  string; } export const seed: i32 = 40; export fun \
                  identity<T>(value: T) => T { return value; }" );
               ( "storage.bl",
                 {|import contracts;
export class Storage impl contracts.Counter {
  const label = "shared";
  let padding: bool = false;
  let count = contracts.seed;
}
export fun make() => contracts.Counter { return new Storage {}; }
|}
               );
               ( "main.bl",
                 {|import contracts; import storage;
@C fun strcmp(left: string, right: string) => i32;
fun main() => i32 {
  let item = storage.make();
  let alias = contracts.identity(item);
  let callback: (contracts.Counter) -> contracts.Counter = contracts.identity;
  callback(alias).count += 2;
  if strcmp(item.label, "shared") != 0 { return 1; }
  let result = item.count;
  free callback, item;
  return result;
}|}
               );
             ];
           native "imported generic interfaces and global methods"
             [
               ( "contracts.bl",
                 "export const base: i32 = 40; export interface I { fun \
                  value() => i32; } export fun identity<T>(value: T) => T { \
                  return value; }" );
               ( "main.bl",
                 {|import contracts;
class C impl contracts.I {
  fun value() => i32 { return contracts.base + 2; }
}
fun main() => i32 {
  let item: contracts.I = new C {};
  let echoed = contracts.identity(item);
  let result = echoed.value();
  free echoed;
  return result;
}|}
               );
             ];
           native "exported interface runtime dispatch"
             [
               ( "contracts.bl",
                 "export interface I { fun value() => i32; } export fun \
                  read(item: I) => i32 { return item.value(); }" );
               ( "first.bl",
                 "import contracts; export class C impl contracts.I { fun \
                  value() => i32 { return 20; } } export fun make() => \
                  contracts.I { return new C {}; }" );
               ( "second.bl",
                 "import contracts; export class C impl contracts.I { fun \
                  value() => i32 { return 22; } } export fun make() => \
                  contracts.I { return new C {}; }" );
               ( "main.bl",
                 "import contracts; import first; import second; fun main() => \
                  i32 { let a: contracts.I = first.make(); let b: contracts.I \
                  = second.make(); let result = contracts.read(a) + \
                  contracts.read(b); free a, b; return result; }" );
             ];
           native "generic imports private helpers and callbacks"
             [
               ( "helper.bl",
                 "fun secret() => i32 { return 42; } export fun \
                  identity<T>(value: T) => T { return value; } export fun \
                  answer<T>(value: T) => i32 { return secret(); }" );
               ( "main.bl",
                 "import helper; fun secret() => i32 { return 1; } fun \
                  apply<T>(f: (T) -> T, value: T) => T { return f(value); } \
                  fun main() => i32 { let f: (i32) -> i32 = helper.identity; \
                  let result = apply(f, helper.answer(0)); free f; return \
                  result; }" );
             ];
           native "generic shared import specialization"
             [
               ( "common.bl",
                 "export fun identity<T>(value: T) => T { return value; }" );
               ( "left.bl",
                 "import common; export fun answer() => i32 { return \
                  common.identity(20); }" );
               ( "right.bl",
                 "import common; export fun answer() => i32 { return \
                  common.identity(22); }" );
               ( "main.bl",
                 "import left; import right; fun main() => i32 { return \
                  left.answer() + right.answer(); }" );
             ];
           native "generic imported nominal argument types"
             [
               ( "helper.bl",
                 "export class Box { let value: i32; } export fun \
                  identity<T>(value: T) => T { return value; }" );
               ( "main.bl",
                 "import helper; fun main() => i32 { let box = new helper.Box \
                  { value = 42 }; let result = helper.identity(box).value; \
                  free box; return result; }" );
             ];
           [
             negative "generic specialization diagnostics"
               [
                 ( "helper.bl",
                   "export fun twice<T>(value: T) => T { return value + value; \
                    }" );
                 ( "main.bl",
                   "import helper; fun main() { helper.twice(\"hello\"); }" );
               ]
               "While specializing"
               ~also:[ "helper.bl"; "main.bl"; "helper.twice<string>" ];
           ];
           [
             ( "generic shared instance IR" >:: fun context ->
               in_temp_dir ~prefix:"blink-generic-ir" context (fun () ->
                   write_sources (Sys.getcwd ())
                     [
                       ( "helper.bl",
                         "export fun identity<T>(value: T) => T { return \
                          value; }" );
                       ( "left.bl",
                         "import helper; export fun answer() => i32 { return \
                          helper.identity(20); }" );
                       ( "right.bl",
                         "import helper; export fun answer() => i32 { return \
                          helper.identity(22); }" );
                       ( "main.bl",
                         "import left; import right; fun main() => i32 { \
                          return left.answer() + right.answer(); }" );
                     ];
                   assert_success_silently "generic compilation"
                     (command ~options:[ "-O0" ] "main.bl");
                   let ir = Core.In_channel.read_all "new_output.ll" in
                   let definitions =
                     String.split_on_char '\n' ir
                     |> List.filter (fun line ->
                         Core.String.is_prefix line ~prefix:"define"
                         && Core.String.is_substring line ~substring:"_BLG")
                   in
                   assert_equal 1 (List.length definitions);
                   compile_and_run ~expected_exit:42) );
           ];
           native "global imported string identity"
             [
               ("state.bl", "export const message = \"shared\";");
               ( "main.bl",
                 {|import state;
const alias = state.message;
let copy = alias;
fun main() => i32 {
  if alias != state.message or copy != state.message { return 1; }
  return 42;
}|}
               );
             ];
           native "global imported tuple values"
             [
               ( "state.bl",
                 {|export const base = (20, "shared"); export let current = base;|}
               );
               ( "main.bl",
                 {|import state;
const copy = state.base;
fun main() => i32 {
  if copy[1] != state.base[1] or state.current[0] != 20 { return 1; }
  state.current = (22, copy[1]);
  return state.current[0] + state.base[0];
}|}
               );
             ];
           native "global diamond shared storage"
             [
               ( "state.bl",
                 "export let count = 40; export const increment = 1; export \
                  fun bump() => void { count += increment; }" );
               ( "left.bl",
                 "import state; export fun update() => void { state.bump(); }"
               );
               ( "right.bl",
                 "import state; export fun read() => i32 { return state.count; \
                  }" );
               ( "main.bl",
                 "import left; import right; import state as storage; fun \
                  main() => i32 { left.update(); storage.count += \
                  storage.increment; return right.read(); }" );
             ];
           native "global module isolation and constant imports"
             [
               ("left.bl", "export let value = 20; export const seed: i32 = 20;");
               ("right.bl", "export let value = 21;");
               ( "main.bl",
                 "import left; import right; const seed = left.seed; fun \
                  main() => i32 { left.value += 1; if right.value != 21 { \
                  return 1; } right.value = seed + 1; return left.value + \
                  right.value; }" );
             ];
           native "global imported strings and lambdas"
             [
               ( "state.bl",
                 "export let message = \"hello\"; export let count = 20; \
                  export fun bump() => void { count += 2; }" );
               ( "main.bl",
                 {|import state;
@C fun strcmp(left: string, right: string) => i32;
fun main() => i32 {
  let direct: () -> i32 = fn[]() { return state.count; };
  let snapshot: () -> i32 = fn[state.count]() { return state.count; };
  state.bump();
  if strcmp(state.message, "hello") != 0 { return 1; }
  state.message = "world";
  if strcmp(state.message, "world") != 0 { return 2; }
  let result = direct() + snapshot();
  free direct;
  free snapshot;
  return result;
}|}
               );
             ];
           [
             negative
               ~also:[ "main.bl:1:"; "first"; "second" ]
               "global cycle diagnostic"
               [
                 ( "main.bl",
                   "const first = second; const second = first; fun main() => \
                    i32 { return 0; }" );
               ]
               "Cyclic global initializer dependency";
             negative "global imported constant assignment"
               [
                 ("state.bl", "export const count = 42;");
                 ( "main.bl",
                   "import state; fun main() => i32 { state.count += 1; return \
                    state.count; }" );
               ]
               "const";
             negative "global imported private value"
               [
                 ("state.bl", "let secret = 42;");
                 ( "main.bl",
                   "import state; fun main() => i32 { return state.secret; }" );
               ]
               "private";
             negative "global mutable initializer through import"
               [
                 ("state.bl", "export let count = 42;");
                 ( "main.bl",
                   "import state; let copy = state.count; fun main() => i32 { \
                    return copy; }" );
               ]
               "mutable global";
           ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "module example"
             [
               ("main.bl", example_source "main.bl");
               ("helper.bl", example_source "helper.bl");
               ("geometry.bl", example_source "geometry.bl");
               ("state.bl", example_source "state.bl");
             ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "matrix determinant and pivot parity"
             [
               ( "main.bl",
                 {|import std.matrix;

fun determinant(m: &matrix.Matrix) => f64 { return m.det(); }

fun main() => i32 {
    let empty = matrix.ident(0);
    if empty.det() != 1.0 { return 1; }
    let scalar = matrix.from(unique [-2.5], 1, 1);
    if scalar.det() != -2.5 { return 2; }
    let singular = matrix.from(unique [1.0, 2.0, 2.0, 4.0], 2, 2);
    if singular.det() != 0.0 { return 3; }
    let odd = matrix.from(unique [0.0, 3.0, 2.0, 1.0], 2, 2);
    if determinant(&odd) != -6.0 or odd.data[0] != 0.0 { return 4; }
    let even = matrix.from(unique [0.0, 2.0, 1.0, 1.0, 1.0, 0.0, 2.0, 8.0, 1.0], 3, 3);
    let d = even.det();
    if not (d > 3.999999999999 and d < 4.000000000001) { return 5; }
    let inv = even.inverse();
    let check = d * inv.det();
    if not (check > 0.999999999999 and check < 1.000000000001) { return 6; }
    return 42;
}
|}
               );
             ];
           native ~expected_exit:1
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "rectangular determinant"
             [
               ( "main.bl",
                 {|import std.matrix;
fun main() => i32 {
    let a = matrix.ones(2, 3);
    let invalid = a.det();
    return 0;
}
|}
               );
             ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "matrix inverse with partial pivoting"
             [
               ( "main.bl",
                 {|import std.matrix;

fun near(a: f64, b: f64) => bool {
    let delta = a - b;
    return delta > -0.000000000001 and delta < 0.000000000001;
}

fun main() => i32 {
    // Both pivot steps require a swap, including the stored part of L.
    let values = unique [0.0, 2.0, 1.0, 1.0, 1.0, 0.0, 2.0, 8.0, 1.0];
    let a = matrix.from(move values, 3, 3);
    let inv: Unique<matrix.Matrix> = a.inverse();
    if inv.rows != 3 or inv.cols != 3 { return 1; }
    let left = inv @ a;
    let right = a @ inv;
    let identity = matrix.ident(3);
    for k in 0..9 {
        if not near(left.data[k], identity.data[k]) { return 2; }
        if not near(right.data[k], identity.data[k]) { return 3; }
    }
    let b = matrix.from(unique [4.0, 7.0, 2.0, 6.0], 2, 2);
    let inverse = b.inverse();
    let expected = [0.6, -0.7, -0.2, 0.4];
    for i in 0..4 {
        if not near(inverse.data[i], expected[i]) { return 4; }
    }
    let scalar = matrix.from(unique [-0.25], 1, 1);
    let reciprocal = scalar.inverse();
    if reciprocal.data[0] != -4.0 or scalar.data[0] != -0.25 { return 5; }
    let empty = matrix.ident(0);
    let emptyInverse = empty.inverse();
    if emptyInverse.rows != 0 or emptyInverse.cols != 0 { return 6; }
    return 42;
}
|}
               );
             ];
           List.concat_map
             (fun (name, init) ->
               native ~expected_exit:1
                 ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
                 name
                 [
                   ( "main.bl",
                     Printf.sprintf
                       {|import std.matrix;
fun main() => i32 {
    let a = %s;
    let invalid = a.inverse();
    return 0;
}
|}
                       init );
                 ])
             [
               ( "singular inverse",
                 "matrix.from(unique [1.0, 2.0, 2.0, 4.0], 2, 2)" );
               ("rectangular inverse", "matrix.ones(2, 3)");
             ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "matrix ones and identity"
             [
               ( "main.bl",
                 {|import std.matrix;
fun main() => i32 {
    let a: Unique<matrix.Matrix> = matrix.ones(2, 3);
    if a.rows != 2 or a.cols != 3 { return 1; }
    for i in 0..6 {
        if a.data[i] != 1.0 { return 2; }
    }

    let identity: Unique<matrix.Matrix> = matrix.ident(a.cols);
    if identity.rows != 3 or identity.cols != 3 { return 3; }
    let expected = [1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0];
    for j in 0..9 {
        if identity.data[j] != expected[j] { return 4; }
    }
    a.data[4] = 42.0;
    let product = a @ identity;
    for k in 0..6 {
        if product.data[k] != a.data[k] { return 5; }
    }

    let empty = matrix.ones(2, 0);
    let zero = matrix.ident(0);
    if empty.rows != 2 or empty.cols != 0 or zero.rows != 0 or zero.cols != 0 {
        return 6;
    }
    return product.data[4] as i32;
}
|}
               );
             ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "matrix from copies flat arrays"
             [
               ( "main.bl",
                 {|import std.matrix;
fun main() => i32 {
    let values = [1, 2, 3, 4, 5, 6];
    let a = matrix.from(values, 2, 3);
    values[0] = 99;
    let b = matrix.from([1.5, 2.0, 3.0], 3, 1);
    let integers = unique [7, 8];
    let converted = matrix.from(move integers, 1, 2);
    if converted.data[1] != 8.0 { return 3; }
    let result = a @ b;
    if result.data[0] != 14.5 or result.data[1] != 34.0 { return 1; }
    let empty: [f64; 0] = [];
    let m = matrix.from(empty, 0, 3);
    if m.rows != 0 or m.cols != 3 { return 2; }
    return 42;
}
|}
               );
             ];
           List.concat_map
             (fun length ->
               native ~expected_exit:1
                 ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
                 ("wrong matrix buffer length " ^ string_of_int length)
                 [
                   ( "main.bl",
                     Printf.sprintf
                       {|import std.matrix;
fun main() => i32 {
    let values: Unique<[f64; %d]> = unique [];
    let invalid = matrix.from(move values, 2, 2);
    return 0;
}
|}
                       length );
                 ])
             [ 3; 5 ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "matrix operator and direct dot"
             [
               ( "main.bl",
                 {|import Matrix, zeros from std.matrix;

let calls = 0;
fun operand(value: i32) => i32 {
    calls += 1;
    return value;
}

fun main() => i32 {
    let a = zeros(2, 3);
    let b = zeros(3, 2);
    for i in 0..6 {
        a.data[i] = (i + 1) as f64;
        b.data[i] = (i + 7) as f64;
    }
    let inputs = unique [move a, move b];
    let product: Unique<Matrix> = inputs[operand(0)] @ inputs[operand(1)];
    if calls != 2 or product.rows != 2 or product.cols != 2 { return 1; }
    let direct = inputs[0].dot(inputs[1]);
    let expected = [58.0, 64.0, 139.0, 154.0];
    for j in 0..4 {
        if product.data[j] != expected[j] or direct.data[j] != expected[j] {
            return 2;
        }
    }
    let left = zeros(2, 0);
    let right = zeros(0, 3);
    let empty = left @ right;
    if empty.rows != 2 or empty.cols != 3 or empty.data[5] != 0.0 { return 3; }
    return 42;
}
|}
               );
             ];
           native ~expected_exit:1
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "incompatible matrix dimensions"
             [
               ( "main.bl",
                 {|import std.matrix;
fun main() => i32 {
    let a = matrix.zeros(2, 3);
    let invalid = a @ a;
    return 0;
}
|}
               );
             ];
           [
             negative
               ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
               "matrix consumes the unique input"
               [
                 ( "main.bl",
                   {|import std.matrix;
fun main() => i32 {
    let values = unique [42.0];
    let a = matrix.from(move values, 1, 1);
    return values[0] as i32;
}
|}
                 );
               ]
               "Use of moved owner values";
             negative
               ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
               "matrix buffer cannot be replaced"
               [
                 ( "main.bl",
                   {|import std.matrix;
fun main() => i32 {
    let a = matrix.zeros(1, 1);
    a.data = unique [];
    return 0;
}
|}
                 );
               ]
               "Attempting to assign to constant field data";
             negative
               ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
               "dot receiver stays borrowed during argument evaluation"
               [
                 ( "main.bl",
                   {|import std.matrix;
fun consume(a: Unique<matrix.Matrix>) => i32 { return 0; }
fun main() => i32 {
    let a = matrix.zeros(1, 1);
    let others = unique [matrix.zeros(1, 1)];
    let result = a @ others[consume(move a)];
    return 0;
}
|}
                 );
               ]
               "Conflicting access to a";
             "matrix allocation and cleanup" >:: matrix_allocations;
             negative "unrelated dot method"
               [
                 ( "main.bl",
                   {|class Matrix {
    fun dot(other: Matrix) => i32 { return 42; }
}
fun main() => i32 { return new Matrix {} @ new Matrix {}; }
|}
                 );
               ]
               "Operator @ requires std.matrix.Matrix operands.";
           ];
           native
             ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
             "stdlib math"
             [
               ( "main.bl",
                 {|import std.math;

const full_turn: f64 = math.tau;

fun near(actual: f64, expected: f64) => bool {
    let difference = actual - expected;
    return difference > -0.000000000001 and difference < 0.000000000001;
}

fun main() => i32 {
    let quarter_pi: f64 = math.quarter_pi;
    let half_pi: f64 = math.half_pi;
    let two_pi: f64 = full_turn;
    let diagonal: f64 = math.sqrt2 / 2.0;

    if (math.pi != 3.141592653589793
        or math.tau != 6.283185307179586
        or math.half_pi != 1.5707963267948966
        or math.quarter_pi != 0.7853981633974483
        or math.e != 2.718281828459045
        or math.sqrt2 != 1.4142135623730951
        or math.sqrt3 != 1.7320508075688772
        or math.ln2 != 0.6931471805599453
        or math.ln10 != 2.302585092994046) { return 13; }

    if (not near(math.sin(0.0), 0.0) or not near(math.cos(0.0), 1.0)
        or not near(math.tan(0.0), 0.0)) { return 1; }
    if (not near(math.sin(quarter_pi), diagonal)
        or not near(math.cos(quarter_pi), diagonal)
        or not near(math.tan(quarter_pi), 1.0)) { return 2; }
    if (not near(math.sin(-quarter_pi), -diagonal)
        or not near(math.cos(-quarter_pi), diagonal)
        or not near(math.tan(-quarter_pi), -1.0)) { return 3; }
    if (not near(math.sin(half_pi), 1.0)
        or not near(math.cos(half_pi), 0.0)) { return 4; }
    if (not near(math.sin(two_pi + quarter_pi), diagonal)
        or not near(math.cos(two_pi + quarter_pi), diagonal)
        or not near(math.tan(two_pi + quarter_pi), 1.0)) { return 5; }

    if (not near(math.asin(diagonal), quarter_pi)
        or not near(math.acos(diagonal), quarter_pi)
        or not near(math.atan(1.0), quarter_pi)
        or not near(math.atan2(1.0, -1.0), 3.0 * quarter_pi)
        or not near(math.atan2(-1.0, 1.0), -quarter_pi)) { return 6; }
    if (not near(math.asin(-1.0), -half_pi)
        or not near(math.acos(-1.0), 2.0 * half_pi)
        or not near(math.atan(-1.0), -quarter_pi)) { return 7; }

    let sinh_one: f64 = 1.1752011936438014;
    let cosh_one: f64 = 1.5430806348152437;
    let tanh_one: f64 = 0.7615941559557649;
    if (not near(math.sinh(1.0), sinh_one)
        or not near(math.cosh(1.0), cosh_one)
        or not near(math.tanh(1.0), tanh_one)
        or not near(math.sinh(-1.0), -sinh_one)
        or not near(math.cosh(-1.0), cosh_one)
        or not near(math.tanh(-1.0), -tanh_one)) { return 8; }
    if (not near(math.asinh(sinh_one), 1.0)
        or not near(math.acosh(cosh_one), 1.0)
        or not near(math.atanh(tanh_one), 1.0)
        or not near(math.asinh(-sinh_one), -1.0)
        or not near(math.atanh(-tanh_one), -1.0)) { return 9; }
    if (not near(math.sinh(0.0), 0.0)
        or not near(math.cosh(0.0), 1.0)
        or not near(math.tanh(0.0), 0.0)
        or not near(math.asinh(0.0), 0.0)
        or not near(math.acosh(1.0), 0.0)
        or not near(math.atanh(0.0), 0.0)) { return 10; }

    if (not near(math.sqrt(9.0), 3.0)
        or not near(math.cbrt(27.0), 3.0)
        or not near(math.cbrt(-8.0), -2.0)
        or not near(math.hypot(3.0, 4.0), 5.0)
        or not near(math.hypot(-3.0, 4.0), 5.0)
        or not near(math.sqrt(0.0), 0.0)
        or not near(math.cbrt(0.0), 0.0)
        or not near(math.hypot(0.0, 0.0), 0.0)) { return 11; }

    if (not near(math.ln(1.0), 0.0)
        or not near(math.ln(math.e), 1.0)
        or not near(math.ln(0.5), -math.ln2)
        or not near(math.ln(10.0), math.ln10)
        or not near(math.log(8.0, 2.0), 3.0)
        or not near(math.log(1000.0, 10.0), 3.0)
        or not near(math.log(0.125, 2.0), -3.0)
        or not near(math.log(4.0, 0.5), -2.0)) { return 12; }
    return 42;
}
|}
               );
             ];
           [
             negative
               ~options:[ "-stdlib-root"; Filename.dirname stdlib_source ]
               "stdlib math constant assignment"
               [
                 ( "main.bl",
                   "import std.math; fun main() => i32 { math.pi = 3.0; return \
                    0; }" );
               ]
               "Attempting to assign to a constant binding.";
           ];
           native "nested aliases diamond private helpers"
             [
               ( "common.bl",
                 "fun seed() => i32 { return 21; } export fun answer() => i32 \
                  { return seed(); }" );
               ( "app/left.bl",
                 "import common; export fun read() => i32 { return \
                  common.answer(); }" );
               ( "app/right.bl",
                 "import common as storage; export fun read() => i32 { return \
                  storage.answer(); }" );
               ( "main.bl",
                 "import app.left as a; import app.right as b; fun main() => \
                  i32 { return a.read() + b.read(); }" );
             ];
           native "same spelling functions classes methods"
             [
               ( "left.bl",
                 "export class Box { let value: i32 = 20; fun read() => i32 { \
                  return value; } } export fun get() => Box { return new Box \
                  {}; }" );
               ( "right.bl",
                 "export class Box { let value: i32 = 22; fun read() => i32 { \
                  return this.value; } } export fun get() => Box { return new \
                  Box {}; }" );
               ( "main.bl",
                 "import left; import right; fun main() => i32 { let a: \
                  left.Box = left.get(); let b: right.Box = right.get(); let \
                  result = a.read() + b.read(); free a, b; return result; }" );
             ];
           native "constructors field defaults"
             [
               ( "geometry.bl",
                 "fun seed() => i32 { return 42; } export class Box { let \
                  value: i32 = seed(); fun Box() => Box { return new Box {}; } \
                  fun read() => i32 { return value; } }" );
               ( "main.bl",
                 "import geometry as shapes; fun main() => i32 { let b: \
                  shapes.Box; let result = b.read(); free b; return result; }"
               );
             ];
           native "module function values statement calls and closures"
             [
               ( "math.bl",
                 "export fun add(a: i32, b: i32) => i32 { return a + b; } \
                  export fun noop() => void {} export class Calc { let base: \
                  i32 = 10; fun add(a: i32, b: i32) => i32 { return base + a + \
                  b; } }" );
               ( "main.bl",
                 "import math as m; fun add() => i32 { return 100; } fun \
                  main() => i32 { m.noop(); let add = 2; let finish: (i32) -> \
                  i32 = fn[add](value) { return m.add(add, value); }; let \
                  apply: (i32) -> i32 = fn[finish](value) { return \
                  finish(value); }; let b = new m.Calc {}; let method: (i32) \
                  -> i32 = fn[b](value) { return b.add(20, value); }; let \
                  result = true ? apply(method(10)) : 0; free finish, apply, \
                  method, b; return result; }" );
             ];
           native "qualified types arrays casts typed lambdas"
             [
               ("geometry.bl", "export class Box { let value: i32 = 42; }");
               ( "main.bl",
                 "import geometry as g; fun main() => i32 { let box = new \
                  g.Box {}; let boxes: [g.Box; 1] = [box]; let read = fn[](b: \
                  g.Box) -> i32 { return (b as g.Box).value; }; let result = \
                  read(boxes[0]); free read; free box; return result; }" );
             ];
           native "captured module functions and returned closures"
             [
               ( "helper.bl",
                 "fun answer() => i32 { return 42; } export fun make() => () \
                  -> i32 { return fn[answer]() { return answer(); }; }" );
               ( "main.bl",
                 "import helper; fun main() => i32 { let f = helper.make(); \
                  let result = f(); free f; return result; }" );
             ];
           native "class fields in captured this lambda"
             [
               ( "helper.bl",
                 "export class Box { let value: i32 = 42; fun read() => i32 { \
                  let f: () -> i32 = fn[this]() { return value; }; let result \
                  = f(); free f; return result; } }" );
               ( "main.bl",
                 "import helper; fun main() => i32 { let b = new helper.Box \
                  {}; let result = b.read(); free b; return result; }" );
             ];
           native "C duplicates and Blink names do not collide"
             [
               ( "left.bl",
                 "@C fun abs(value: i32) => i32; export fun answer() => i32 { \
                  return abs(-20); }" );
               ( "right.bl",
                 "export @C fun abs(other: i32) => i32; export fun answer() => \
                  i32 { return abs(-20); }" );
               ( "main.bl",
                 "import left; import right; fun abs() => i32 { return 2; } \
                  fun main() => i32 { return left.answer() + right.abs(-20) + \
                  abs(); }" );
             ];
         ]
       @ [
           ( "exact C name and single main" >:: fun context ->
             in_temp_dir ~prefix:"blink-module-symbols" context (fun () ->
                 write_sources (Sys.getcwd ())
                   [
                     ("left.bl", "export @C fun abs(value: i32) => i32;");
                     ("right.bl", "export @C fun abs(other: i32) => i32;");
                     ( "main.bl",
                       "import left; import right; fun main() => i32 { return \
                        left.abs(-42); }" );
                   ];
                 assert_success_silently "compile symbols" (command "main.bl");
                 let ir = Core.In_channel.read_all "new_output.ll" in
                 assert_contains ~substring:"declare i32 @abs(i32)" ir;
                 assert_bool "no LLVM-renamed duplicate C prototype"
                   (not (Core.String.is_substring ir ~substring:"@abs."));
                 assert_contains ~substring:"define i32 @main(" ir;
                 compile_and_run ~expected_exit:42) );
           ( "stdlib output and isolation" >:: fun context ->
             in_temp_dir ~prefix:"blink-module-stdlib" context (fun () ->
                 write_sources (Sys.getcwd ())
                   [
                     ("library/io.bl", Core.In_channel.read_all stdlib_source);
                     ("std/io.bl", "this project file must never be parsed");
                     ( "main.bl",
                       "import std.io; fun main() => i32 { io.println(\"hello \
                        modules\"); return 42; }" );
                   ];
                 let library = Filename.concat (Sys.getcwd ()) "library" in
                 assert_success_silently "stdlib compile"
                   (command ~options:[ "-stdlib-root"; library ] "main.bl");
                 assert_success "lower stdlib"
                   "llc --filetype=obj --relocation-model=pic new_output.ll -o \
                    program.o";
                 assert_success "link stdlib" "clang program.o -o program -lm";
                 assert_exit_code 42 "timeout 10 ./program > program.stdout";
                 assert_equal "hello modules\n"
                   (Core.In_channel.read_all "program.stdout")) );
           ( "wrapper roots from another working directory" >:: fun context ->
             in_temp_dir ~prefix:"blink-module-wrapper" context (fun () ->
                 let root = Filename.concat (Sys.getcwd ()) "project" in
                 write_sources (Sys.getcwd ())
                   [ ("tools/compile", Core.In_channel.read_all wrapper) ];
                 let wrapper =
                   Filename.concat (Sys.getcwd ()) "tools/compile"
                 in
                 Unix.chmod wrapper 0o700;
                 Unix.symlink compiler
                   (Filename.concat (Sys.getcwd ()) "tools/blink");
                 write_sources root
                   [
                     ( "main.bl",
                       "import helper; fun main() => i32 { return \
                        helper.answer(); }" );
                     ("helper.bl", "export fun answer() => i32 { return 42; }");
                     ("gpu.bl", "enable cuda;\nexport @global fun kernel() {}");
                     ( "launch.bl",
                       "import kernel from gpu;\n\
                        fun main() { kernel<<<1, 1>>>(); }" );
                     ( "host_only.bl",
                       "enable cuda;\nfun main() => i32 { return 42; }" );
                   ];
                 let invoke arguments =
                   String.concat " "
                     (List.map Filename.quote (wrapper :: arguments))
                 in
                 Core.Out_channel.write_all "new_output.ll"
                   ~data:"invalid stale host IR\n";
                 assert_success_silently "compile wrapper GPU output"
                   (invoke
                      [ Filename.concat root "gpu.bl"; "--cuda-arch"; "sm_86" ]);
                 assert_contains ~substring:".target sm_86"
                   (Core.In_channel.read_all "new_output.ptx");
                 assert_missing_outputs [ "new_output.ll"; "new_output.o" ];
                 let without_toolkit =
                   "CUDA_HOME="
                   ^ Filename.quote (Filename.concat root "missing-toolkit")
                   ^ " "
                 in
                 assert_exit_code 1
                   (without_toolkit
                   ^ invoke
                       (cuda_arch_options @ [ Filename.concat root "launch.bl" ])
                   ^ " > wrapper.stdout 2> wrapper.stderr");
                 assert_contains ~substring:"CUDA headers not found"
                   (Core.In_channel.read_all "wrapper.stderr");
                 assert_nonempty_file "new_output.ptx";
                 assert_nonempty_file "new_output.ll";
                 assert_missing_outputs [ "new_output.o" ];
                 assert_success_silently "compile wrapper"
                   (without_toolkit
                   ^ invoke
                       [
                         "-module-root";
                         root;
                         Filename.concat root "main.bl";
                         "-O2";
                       ]);
                 assert_missing_outputs [ "new_output.ptx" ];
                 assert_exit_code 42 "timeout 10 ./new_output.o";
                 assert_success_silently
                   "CUDA-enabled source with only host code"
                   (without_toolkit
                   ^ invoke [ Filename.concat root "host_only.bl" ]);
                 assert_missing_outputs [ "new_output.ptx" ];
                 assert_exit_code 42 "timeout 10 ./new_output.o";
                 (* Existing successful output must not be linked after a later failure. *)
                 write_sources root
                   [ ("helper.bl", "fun answer() => i32 { return 1; }") ];
                 assert_exit_code 1
                   (invoke
                      [ "-module-root"; root; Filename.concat root "main.bl" ]
                   ^ " > wrapper.stdout 2> wrapper.stderr");
                 assert_contains ~substring:"private"
                   (Core.In_channel.read_all "wrapper.stderr");
                 assert_bool "no successful build after error"
                   (not
                      (Core.String.is_substring
                         (Core.In_channel.read_all "wrapper.stdout")
                         ~substring:"Build completed"));
                 assert_exit_code 1
                   (invoke [ "-stdlib-root" ]
                  ^ " > wrapper.stdout 2> wrapper.stderr")) );
           ( "dependency edits and stable IR" >:: fun context ->
             in_temp_dir ~prefix:"blink-module-repeat" context (fun () ->
                 write_sources (Sys.getcwd ())
                   [
                     ("helper.bl", "export fun answer() => i32 { return 42; }");
                     ( "main.bl",
                       "import helper; fun main() => i32 { return \
                        helper.answer(); }" );
                   ];
                 assert_success_silently "first compile" (command "main.bl");
                 let first_ir = Core.In_channel.read_all "new_output.ll" in
                 assert_success_silently "same compile" (command "main.bl");
                 assert_equal first_ir
                   (Core.In_channel.read_all "new_output.ll");
                 write_sources (Sys.getcwd ())
                   [
                     ("helper.bl", "export fun answer() => i32 { return 43; }");
                   ];
                 assert_success_silently "edited dependency" (command "main.bl");
                 compile_and_run ~expected_exit:43) );
           "imported call arity"
           >::: [
                  negative "imported function"
                    [
                      ( "helper.bl",
                        "export fun target(left: i32, right: i32) => i32 { \
                         return left + right; }" );
                      ( "main.bl",
                        "import helper; fun main() => i32 { let result = \
                         helper.target(); return 0; }" );
                    ]
                    "invalid number of arguments";
                  negative "imported C prototype"
                    [
                      ( "helper.bl",
                        "export @C fun target(left: i32, right: i32) => void;"
                      );
                      ( "main.bl",
                        "import helper; fun main() => i32 { helper.target(1); \
                         return 0; }" );
                    ]
                    "invalid number of arguments";
                ];
           negative "private import"
             [
               ("helper.bl", "fun secret() => i32 { return 42; }");
               ( "main.bl",
                 "import helper; fun main() => i32 { return helper.secret(); }"
               );
             ]
             "private";
           negative "imported type error retains source"
             [
               ("helper.bl", "export fun answer() => i32 { return true; }");
               ( "main.bl",
                 "import helper; fun main() => i32 { return helper.answer(); }"
               );
             ]
             "helper.bl";
           negative "imported syntax error retains source"
             [
               ("helper.bl", "export fun answer( broken syntax");
               ( "main.bl",
                 "import helper; fun main() => i32 { return helper.answer(); }"
               );
             ]
             "helper.bl";
           negative "cycle error"
             [
               ( "helper.bl",
                 "import main; export fun answer() => i32 { return 42; }" );
               ( "main.bl",
                 "import helper; fun main() => i32 { return helper.answer(); }"
               );
             ]
             "cycle";
           negative "missing file"
             [ ("main.bl", "import missing; fun main() => i32 { return 0; }") ]
             "missing.bl";
           negative "missing stdlib configuration"
             [ ("main.bl", "import std.io; fun main() => i32 { return 0; }") ]
             "Standard-library root is not configured";
           negative "C signature error"
             [
               ("left.bl", "@C fun abs(value: i32) => i32;");
               ("right.bl", "@C fun abs(value: string) => i32;");
               ( "main.bl",
                 "import left; import right; fun main() => i32 { return 0; }" );
             ]
             "Conflicting @C signatures";
           negative "readable nominal error"
             [
               ("left.bl", "export class Box { let value: i32 = 0; }");
               ("right.bl", "export class Box { let value: i32 = 0; }");
               ( "main.bl",
                 "import left; import right; fun main() => i32 { let box: \
                  left.Box = new right.Box {}; return 0; }" );
             ]
             "left.Box";
         ]

let () = run_test_tt_main suite

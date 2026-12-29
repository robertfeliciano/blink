open OUnit2

let executable_path relative_path =
  let test_dir = Filename.dirname Sys.executable_name in
  let path = Filename.concat test_dir relative_path in
  if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
  else path

(* Resolve before the test changes into its temporary directory. *)
let compiler = executable_path "../src/blink.exe"

let compiler_command ?(options = []) filename =
  String.concat " "
    (List.map Filename.quote ((compiler :: options) @ [ filename ]))

let optimization_levels = [ "-O0"; "-O2" ]

let at_both_levels name test =
  List.map
    (fun optimization -> name ^ optimization >:: test optimization)
    optimization_levels

let assert_success label command =
  match Core_unix.system command with
  | Ok () -> ()
  | status ->
      assert_failure
        (Printf.sprintf "%s failed: %s\ncommand: %s" label
           (Core_unix.Exit_or_signal.to_string_hum status)
           command)

let assert_success_silently label command =
  let stdout_file = "command.stdout" in
  let stderr_file = "command.stderr" in
  let redirected =
    Printf.sprintf "%s > %s 2> %s" command
      (Filename.quote stdout_file)
      (Filename.quote stderr_file)
  in
  match Core_unix.system redirected with
  | Ok () -> ()
  | status ->
      let stdout = Core.In_channel.read_all stdout_file in
      let stderr = Core.In_channel.read_all stderr_file in
      assert_failure
        (Printf.sprintf "%s failed: %s\nstdout:\n%s\nstderr:\n%s\ncommand: %s"
           label
           (Core_unix.Exit_or_signal.to_string_hum status)
           stdout stderr command)

let assert_exit_code expected command =
  match (expected, Core_unix.system command) with
  | 0, Ok () -> ()
  | expected, Error (`Exit_non_zero actual) ->
      assert_equal ~printer:string_of_int ~msg:"native executable exit status"
        expected actual
  | _, status ->
      assert_failure
        (Printf.sprintf "executable terminated unexpectedly: %s"
           (Core_unix.Exit_or_signal.to_string_hum status))

let compiler_outputs = [ "new_output.ll"; "new_output.ptx" ]

let assert_missing_outputs files =
  List.iter
    (fun file ->
      assert_bool ("unexpected output " ^ file) (not (Sys.file_exists file)))
    files

let assert_compiler_error ~expected command =
  assert_exit_code 1 (command ^ " > compiler.stdout 2> compiler.stderr");
  Test_support.assert_diagnostic expected
    (Core.In_channel.read_all "compiler.stderr");
  assert_missing_outputs compiler_outputs

let assert_nonempty_file filename =
  match Core.In_channel.read_all filename with
  | "" -> assert_failure (filename ^ " was empty")
  | _ -> ()
  | exception Sys_error message -> assert_failure message

let link_native ?(inputs = []) () =
  assert_nonempty_file "new_output.ll";
  (* llc verifies the input module while generating the object, so native tests
     do not need a separate --filetype=null invocation. *)
  assert_success "LLVM verification and object generation"
    "llc --filetype=obj --relocation-model=pic new_output.ll -o program.o";
  assert_nonempty_file "program.o";
  let flags = String.concat " " (List.map Filename.quote inputs) in
  assert_success "native linking"
    (String.concat " " [ "clang program.o"; flags; "-o program -lm" ]);
  assert_nonempty_file "program"

let compile_and_run ~expected_exit =
  link_native ();
  assert_exit_code expected_exit "timeout 10 ./program"

let in_temp_dir ~prefix test_context callback =
  let temp_dir = bracket_tmpdir ~prefix test_context in
  with_bracket_chdir test_context temp_dir (fun _ -> callback ())

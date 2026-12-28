open OUnit2
open Test_support

let parse_module (id, text) : Modules.Module_model.source =
  let filename = String.concat "/" id ^ ".bl" in
  let program = Frontend_test_support.parse_exn ~filename text in
  { id; filename; program }

let resolve sources =
  let graph : Modules.Module_model.graph =
    { entry = [ "main" ]; dependency_order = List.map parse_module sources }
  in
  Modules.Module_resolver.resolve graph

let resolved sources =
  match resolve sources with
  | Ok program -> program
  | Error diagnostic -> assert_failure diagnostic.message

let assert_resolves sources = ignore (resolved sources)

let assert_resolution_error ~substring sources =
  match resolve sources with
  | Ok _ -> assert_failure "Expected name resolution to fail"
  | Error diagnostic -> assert_contains ~substring diagnostic.message

let assert_types sources =
  ignore
    (Frontend_test_support.get_ok (Typing.Type.type_prog (resolved sources)))

let write_sources root files =
  let rec mkdir directory =
    if not (Sys.file_exists directory) then (
      mkdir (Filename.dirname directory);
      Unix.mkdir directory 0o700)
  in
  List.iter
    (fun (relative, contents) ->
      let filename = Filename.concat root relative in
      mkdir (Filename.dirname filename);
      let channel = open_out_bin filename in
      Fun.protect
        ~finally:(fun () -> close_out_noerr channel)
        (fun () -> output_string channel contents))
    files

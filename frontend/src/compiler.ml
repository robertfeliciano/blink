open Core
open Parsing.Parse
open Typing.Type
open Desugaring.Desugar
open Typing.Pprint_typed_ast
open Desugaring.Pprint_desugared_ast
module DT = Desugaring.Desugared_ast
module Gpu = Util.Gpu

let ( >>= ) r f = match r with Ok v -> f v | Error _ as e -> e

let printer should_print specific_printer prog =
  if should_print then printf "%s\n" (specific_printer prog);
  Ok prog

let gpu_architectures backends ~cuda_arch ~hip_arch =
  let cuda, hip =
    match backends with
    | None -> (false, false)
    | Some Gpu.Cuda -> (true, false)
    | Some Hip -> (false, true)
    | Some Cuda_and_hip -> (true, true)
  in
  let select enabled arch flag default =
    match (enabled, arch) with
    | false, Some _ -> Error (Error.of_string (flag ^ "-arch requires " ^ flag))
    | false, None -> Ok ""
    | true, Some "" ->
        Error (Error.of_string (flag ^ "-arch requires a GPU architecture"))
    | true, _ -> Ok (Option.value arch ~default)
  in
  select cuda cuda_arch "--cuda" "sm_53" >>= fun cuda_arch ->
  select hip hip_arch "--hip" "gfx1100" >>= fun hip_arch ->
  Ok (cuda_arch, hip_arch)

let compile_program ?(print_ast = false) ?(print_tast = false)
    ?(print_dast = false) ?(check_only = false) ?(emit_exe = false)
    ?gpu_backends ?cuda_arch ?hip_arch
    ?(optimization_level = Util.Optimization_level.default) program =
  if check_only && print_dast then
    Error (Error.of_string "-print-desugared-ast requires code generation.")
  else
    gpu_architectures gpu_backends ~cuda_arch ~hip_arch
    >>= fun (cuda_arch, hip_arch) ->
    Ok program
    >>= printer print_ast Ast.show_prog
    >>= type_prog ~optimization_level
    >>= printer print_tast show_typed_program
    >>= fun typed ->
    if check_only then
      match gpu_compilation_error gpu_backends typed with
      | None -> Ok ()
      | Some message -> Error (Error.of_string message)
    else
      desugar_prog ?gpu_backends typed
      >>= printer print_dast show_desugared_program
      >>= fun lowered ->
      let gpu_program = has_gpu_functions typed in
      (if
         gpu_program && (not (String.is_empty cuda_arch)) && has_host_main typed
       then
         desugar_prog ?gpu_backends ~host:true typed
         >>= printer print_dast show_desugared_program
         >>= fun host -> Ok (Some host)
       else Ok None)
      >>= fun host ->
      Out_channel.flush stdout;
      try
        (match host with
        | Some host ->
            DT.convert_gpu_executable ~device:lowered ~host ~cuda:cuda_arch
              ~hip:hip_arch ~link:emit_exe
        | None when gpu_program -> DT.convert_gpu_ast lowered cuda_arch hip_arch
        | None when emit_exe -> DT.convert_native_executable lowered
        | None -> DT.convert_caml_ast lowered);
        Ok ()
      with Failure message -> Error (Error.of_string message)

(* Keep the existing lexbuf API. Imports without an origin/root are rejected by
   typing, rather than guessed relative to the process working directory. *)
let compile ?print_ast ?print_tast ?print_dast ?check_only ?emit_exe
    ?gpu_backends ?cuda_arch ?hip_arch ?optimization_level lexbuf =
  parse_prog lexbuf
  >>= compile_program ?print_ast ?print_tast ?print_dast ?check_only ?emit_exe
        ?gpu_backends ?cuda_arch ?hip_arch ?optimization_level
  |> function
  | Ok () -> ()
  | Error error -> eprintf "%s\n" (Error.to_string_hum error)

let compile_file ?module_root ?stdlib_root ?(print_ast = false) ?print_tast
    ?print_dast ?check_only ?emit_exe ?gpu_backends ?cuda_arch ?hip_arch
    ?optimization_level filename =
  let config : Modules.Module_model.config =
    {
      project_root =
        Option.value module_root ~default:(Filename.dirname filename);
      stdlib_root;
    }
  in
  let module_result = function
    | Ok value -> Ok value
    | Error (diagnostic : Modules.Module_model.diagnostic) ->
        Error
          (Error.of_string
             (Util.Range.string_of_range diagnostic.loc
             ^ ": " ^ diagnostic.message))
  in
  Modules.Module_loader.load config ~entry_filename:filename
  |> module_result
  >>= (fun graph ->
  (* Source AST output keeps original spellings and filenames, one tree per
       file in dependency order. Typed/desugared output shows internal names. *)
  if print_ast then
    List.iter graph.dependency_order ~f:(fun source ->
        printf "Module %s (%s)\n%s\n"
          (String.concat ~sep:"." source.id)
          source.filename
          (Ast.show_prog source.program));
  Modules.Module_resolver.resolve graph |> module_result)
  >>= compile_program ?print_tast ?print_dast ?check_only ?emit_exe
        ?gpu_backends ?cuda_arch ?hip_arch ?optimization_level
  |> function
  | Ok () -> Ok ()
  | Error error ->
      Error
        (Error.of_string
           (Modules.Module_symbols.display_names (Error.to_string_hum error)))

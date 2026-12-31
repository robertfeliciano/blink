open OUnit2

let get_ok = function
  | Ok value -> value
  | Error error -> assert_failure (Core.Error.to_string_hum error)

let parse ?(filename = "") source =
  let lexbuf = Lexing.from_string source in
  lexbuf.lex_curr_p <- { lexbuf.lex_curr_p with pos_fname = filename };
  Parsing.Parse.parse_prog lexbuf

let parse_exn ?filename source = get_ok (parse ?filename source)

let assert_parse_error source =
  match parse source with
  | Error _ -> ()
  | Ok program ->
      assert_failure
        (Printf.sprintf "expected parsing to fail, got:\n%s"
           (Ast.show_prog program))

let type_program_exn ?filename ?cuda_enabled ?optimization_level source =
  get_ok
    (Typing.Type.type_prog ?cuda_enabled ?optimization_level
       (parse_exn ?filename source))
  |> fst

let assert_program_type_checks source = ignore (type_program_exn source)

let accepts ~filename name source =
  name >:: fun _ -> ignore (type_program_exn ~filename source)

let check_error_message ~prefix = function
  | Ok program ->
      assert_failure
        (Printf.sprintf "expected checking to fail, got:\n%s"
           (Typing.Pprint_typed_ast.show_typed_program program))
  | Error error ->
      let message = Core.Error.to_string_hum error in
      assert_bool
        ("expected " ^ prefix ^ " got: " ^ message)
        (Core.String.is_prefix message ~prefix);
      message

let type_error_message ?cuda_enabled program =
  check_error_message ~prefix:"Type Error:"
    (Result.map fst (Typing.Type.type_prog ?cuda_enabled program))

let assert_program_type_error ?filename ?cuda_enabled ?(expected = [])
    ?(forbidden = []) source =
  let message = type_error_message ?cuda_enabled (parse_exn ?filename source) in
  let expected =
    match filename with
    | None -> expected
    | Some file -> (file ^ ":") :: expected
  in
  Test_support.assert_diagnostic ~forbidden expected message

open Typing.Typed_ast

let check_program
    (Prog (level, functions, classes, protos, globals, interfaces)) =
  let cleanup = Cleanup.collect classes in
  (* Field defaults and annotation arguments can contain lambda bodies. *)
  let expression e = snd (Analysis.evaluate cleanup [] [] e) in
  let annotations =
    List.map (fun (name, args) -> (name, Option.map (List.map expression) args))
  in
  let check_proto (p : proto) =
    { p with annotations = annotations p.annotations }
  in
  let check_function ?destructor (fn : fdecl) =
    try
      {
        fn with
        annotations = annotations fn.annotations;
        body = Analysis.plan ?destructor cleanup fn.args fn.frtyp fn.body;
      }
    with Analysis.Error msg ->
      raise (Analysis.Error (Typing.Type_util.with_origins fn.origins msg))
  in
  let check_class (c : cdecl) =
    let fields =
      List.map (fun (f : field) -> { f with init = expression f.init }) c.fields
    in
    {
      c with
      fields;
      annotations = annotations c.annotations;
      methods =
        List.map
          (fun (m : fdecl) ->
            if m.fname = Util.Constants.Methods.drop then
              check_function ~destructor:c.cname m
            else check_function m)
          c.methods;
    }
  in
  try
    let classes = List.map check_class classes in
    let functions = List.map check_function functions in
    let protos = List.map check_proto protos in
    let interfaces =
      List.map
        (fun (i : idecl) -> { i with protos = List.map check_proto i.protos })
        interfaces
    in
    let helpers = List.filter_map (Cleanup.helper cleanup) classes in
    Ok (Prog (level, functions @ helpers, classes, protos, globals, interfaces))
  with Analysis.Error msg ->
    Error (Core.Error.of_string ("Ownership Error: " ^ msg))

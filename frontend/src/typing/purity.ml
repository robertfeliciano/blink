open Ast
open Type_util

(* Check the source tree before constant folding can hide a disallowed
   operation. Ordinary typing still checks types, arity and return paths. *)
let scalar node = function
  | TInt _ | TBool -> ()
  | _ -> type_error node "Pure functions require integer, char or bool values."

let rec check_expression read call node =
  let check = check_expression read call in
  match node.elt with
  | Int _ | Char _ | Bool _ -> ()
  | Id name -> read { node with elt = name }
  | Uop ((Neg | Not), arg) -> check arg
  | Bop
      ( ( Add | Sub | Mul | Div | Mod | Eqeq | Neq | Lt | Lte | Gt | Gte | And
        | Or | Xor ),
        a,
        b ) ->
      check a;
      check b
  | Conditional (test, yes, no) ->
      check test;
      check yes;
      check no
  | Cast (arg, TInt _) -> check arg
  | Call (({ elt = Id name; _ } as callee), args) ->
      call { callee with elt = name };
      List.iter check args
  | _ -> type_error node "Unsupported expression in a pure function or proof."

let check_body visit aliases (fn : fdecl node) =
  let expression locals =
    let read site =
      if not (List.mem site.elt locals) then
        type_error site
          "Pure functions can read only parameters and local constants."
    in
    let call site =
      if List.mem site.elt locals then
        type_error site "Pure calls must be direct.";
      visit site
    in
    check_expression read call
  in
  let rec block locals = function
    | [] -> ()
    | stmt :: rest ->
        let check = expression locals in
        let next =
          match stmt.elt with
          | Decl (Ordinary (name, annotation, Some init, true)) ->
              (match annotation with
              | Some (TRef (RClass id))
                when Hashtbl.mem aliases (show_qualified_name id) ->
                  ()
              | Some ty -> scalar stmt ty
              | None -> ());
              check init;
              name :: locals
          | Decl _ ->
              type_error stmt
                "Pure functions require initialized const declarations."
          | Ret (Some value) ->
              check value;
              locals
          | If (test, yes, no) ->
              check test;
              block locals yes;
              block locals no;
              locals
          | Assn _ ->
              type_error stmt "Assignments are not allowed in pure functions."
          | _ ->
              type_error stmt
                "Only const, if and return statements are allowed in pure \
                 functions."
        in
        block next rest
  in
  block (List.map snd fn.elt.args) fn.elt.body

let headers declarations resolve =
  let header node annotations params args result =
    if
      params <> []
      || has_annotation "C" annotations
      || List.exists
           (fun (id, _) -> Option.is_some (Util.Gpu.annotation id.elt))
           annotations
    then
      type_error node "Pure functions must be non-generic Blink host functions.";
    if
      List.length (List.sort_uniq String.compare (List.map snd args))
      <> List.length args
    then type_error node "Pure functions require distinct parameter names.";
    let base ty =
      match resolve ty with
      | None ->
          type_error node "Pure function signatures cannot contain refinements."
      | Some ty ->
          scalar node ty;
          ty
    in
    let args = List.map (fun (ty, id) -> (base ty, id)) args in
    let ret =
      match result with
      | RetVal ty -> RetVal (base ty)
      | RetVoid -> type_error node "A pure function must return a value."
    in
    validate_and_convert_function_ty node Tctxt.empty args ret
  in
  List.fold_left
    (fun context item ->
      match item.elt.declaration with
      | Function fn when fn.elt.pure ->
          let f = fn.elt in
          let ty = header fn f.annotations f.type_params f.args f.frtyp in
          Tctxt.add_global context f.fname (ty, false)
      | Prototype pn when pn.elt.pure ->
          let p = pn.elt in
          ignore (header pn p.annotations p.type_params p.args p.frtyp);
          context
      | _ -> context)
    { Tctxt.empty with in_predicate = true }
    declarations

let validate prog aliases =
  let fns, classes, protos, _ = partition_declarations prog in
  let functions = Hashtbl.create 16 in
  List.iter
    (fun (fn : fdecl node) ->
      if fn.elt.pure then Hashtbl.replace functions fn.elt.fname fn)
    fns;
  List.iter
    (fun (pn : proto node) ->
      let p = pn.elt in
      if p.pure <> Hashtbl.mem functions p.fname then
        type_error pn "Pure prototypes and definitions must agree on purity.")
    protos;
  let method_error node = type_error node "Pure methods are not supported." in
  List.iter
    (fun cn ->
      List.iter
        (fun (fn : fdecl node) -> if fn.elt.pure then method_error fn)
        cn.elt.methods)
    classes;
  List.iter
    (fun i ->
      List.iter
        (fun (pn : proto node) -> if pn.elt.pure then method_error pn)
        i.elt.protos)
    (interface_declarations prog);
  (* Visit each definition once. An edge into the current stack closes a
     cycle, even in an unused function or an unreachable conditional arm. *)
  let finished = Hashtbl.create 16 in
  let rec visit stack site =
    let name = site.elt in
    if List.mem name stack then
      type_error site
        ("Recursive pure call: "
        ^ String.concat " -> " (List.rev (name :: stack))
        ^ ".");
    if not (Hashtbl.mem finished name) then
      match Hashtbl.find_opt functions name with
      | None ->
          type_error site
            "Pure functions can only call other pure functions directly."
      | Some fn ->
          check_body (visit (name :: stack)) aliases fn;
          Hashtbl.add finished name ()
  in
  List.iter
    (fun (fn : fdecl node) ->
      if fn.elt.pure then visit [] { fn with elt = fn.elt.fname })
    fns

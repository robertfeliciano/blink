open Ast
open Type_util

let type_refinement alias base refinement =
  let binder = refinement.elt.binder.elt in
  let ty =
    match base with
    | TInt t -> Typed_ast.TInt (Conversions.convert_int_ty t)
    | _ ->
        type_error alias.elt.target "Refinements require an integer base type."
  in
  let context = Tctxt.add_local Tctxt.empty binder (ty, true) in
  let predicate = refinement.elt.predicate in
  let expr, result = Type_stmt.type_exp context predicate None in
  if result <> Typed_ast.TBool then
    type_error predicate "A refinement predicate must have type bool.";
  Typed_ast.
    {
      alias = alias.elt.aname.elt;
      binder;
      predicate = { predicate with elt = expr };
    }

(* Expand after module resolution and parameter binding, but before nominal
   specialization. Resolve the base and predicates together, including through
   ordinary aliases, so a transparent synonym cannot discard a constraint. *)
let expand (Prog (directives, declarations)) =
  let aliases = Hashtbl.create 16 in
  List.iter
    (fun item ->
      match item.elt.declaration with
      | TypeAlias alias ->
          let name = alias.elt.aname in
          if Hashtbl.mem aliases name.elt then
            type_error name ("Duplicate type alias " ^ name.elt ^ ".");
          Hashtbl.add aliases name.elt alias
      | _ -> ())
    declarations;
  List.iter
    (fun item ->
      let name =
        match item.elt.declaration with
        | Function fn -> Some fn.elt.fname
        | Prototype pn -> Some pn.elt.fname
        | Class cn -> Some cn.elt.cname
        | Interface i -> Some i.elt.iname
        | Global gn -> Some (variable_name gn.elt)
        | TypeAlias _ -> None
      in
      Option.iter
        (fun name ->
          if Hashtbl.mem aliases name then
            type_error item ("Duplicate declaration " ^ name ^ "."))
        name)
    declarations;
  let complete = Hashtbl.create (Hashtbl.length aliases) in
  let rec ty stack = function
    | TUnique t -> TUnique (ty stack t)
    | TBorrow (k, t) -> TBorrow (k, ty stack t)
    | TTuple ts -> TTuple (List.map (ty stack) ts)
    | TRef (RClass name) -> (
        match named stack name with
        | base, [] -> base
        | _, _ ->
            type_error name "Refinement types require a local integer binding.")
    | TRef (RGeneric (name, args)) ->
        if Hashtbl.mem aliases (show_qualified_name name) then
          type_error name
            ("Type alias " ^ show_qualified_name name
           ^ " does not accept type arguments.");
        TRef (RGeneric (name, List.map (ty stack) args))
    | TRef (RArray (element, size)) -> TRef (RArray (ty stack element, size))
    | TRef (RFun (args, ret)) ->
        let ret =
          match ret with
          | RetVoid -> RetVoid
          | RetVal value -> RetVal (ty stack value)
        in
        TRef (RFun (List.map (ty stack) args, ret))
    | t -> t
  and named stack name =
    match Hashtbl.find_opt aliases (show_qualified_name name) with
    | Some alias -> resolve stack name alias
    | None -> (TRef (RClass name), [])
  and resolve stack use alias =
    let name = alias.elt.aname.elt in
    if List.mem name stack then
      type_error use
        ("Cyclic type alias: "
        ^ String.concat " -> " (List.rev (name :: stack))
        ^ ".");
    match Hashtbl.find_opt complete name with
    | Some t -> t
    | None ->
        let stack = name :: stack in
        let base, inherited =
          match alias.elt.target.elt with
          | TRef (RClass parent) -> named stack parent
          | target -> (ty stack target, [])
        in
        let predicates =
          match alias.elt.refinement with
          | None -> inherited
          | Some r -> type_refinement alias base r :: inherited
        in
        let expanded = (base, predicates) in
        Hashtbl.add complete name expanded;
        expanded
  in
  let expand = ty [] in
  (* Keep a direct refined annotation named until its initializer is typed.
     Nested uses still go through [expand] and cannot lose their checks. *)
  let local_ty = function
    | TRef (RClass name) as t -> (
        match named [] name with base, [] -> base | _, _ -> t)
    | t -> expand t
  in
  let map item =
    let declaration =
      match item.elt.declaration with
      | TypeAlias alias ->
          TypeAlias
            {
              alias with
              elt =
                {
                  alias.elt with
                  target =
                    {
                      alias.elt.target with
                      elt =
                        fst
                          (resolve [] (unqualified_name alias.elt.aname) alias);
                    };
                };
            }
      | Function fn -> Function (map_fdecl_types ~local_ty expand fn)
      | Prototype pn -> Prototype (map_proto_types expand pn)
      | Class cn -> Class (map_cdecl_types ~local_ty expand cn)
      | Interface i -> Interface (map_idecl_types expand i)
      | Global gn ->
          Global
            {
              gn with
              elt = map_variable_decl expand (map_exp_types expand) gn.elt;
            }
    in
    { item with elt = { item.elt with declaration } }
  in
  try (Prog (directives, List.map map declarations), complete)
  with InvalidObjectType loc ->
    type_error { elt = (); loc } "Object construction requires a class type."

open Ast
open Type_util

let type_refinement context alias base refinement =
  let binder = refinement.elt.binder.elt in
  let ty =
    match base with
    | TInt t -> Typed_ast.TInt (Conversions.convert_int_ty t)
    | _ ->
        type_error alias.elt.target "Refinements require an integer base type."
  in
  let context = Tctxt.add_local context binder (ty, true) in
  let predicate = refinement.elt.predicate in
  let expr, result = Type_stmt.type_exp context predicate None in
  if result <> Typed_ast.TBool then
    type_error predicate "A refinement predicate must have type bool.";
  Typed_ast.
    {
      alias = alias.elt.aname.elt;
      predicate = { predicate with elt = Predicate (binder, expr) };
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
  let pure_context = ref Tctxt.empty in
  let rec ty stack = function
    | TUnique t -> TUnique (ty stack t)
    | TBorrow (k, t) -> TBorrow (k, ty stack t)
    | TTuple ts -> TTuple (List.map (ty stack) ts)
    | TRef (RClass name) -> (
        match named stack name with
        | base, [] -> base
        | _, _ ->
            type_error name
              "Refinement types require a local integer binding or a direct \
               host function signature.")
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
  and compose stack target =
    let at elt = { target with elt } in
    match target.elt with
    | AliasType (TRef (RClass name)) -> (
        match named stack name with
        | TInt base, (_ :: _ as clauses) ->
            (base, at (Typed_ast.Reference clauses))
        | _ ->
            type_error name
              ("Expected a named integer refinement, found "
             ^ show_qualified_name name ^ "."))
    | AliasType _ -> type_error target "Expected a named integer refinement."
    | AliasNot operand ->
        let base, formula = compose stack operand in
        (base, at (Typed_ast.Negate formula))
    | AliasBinary (op, left, right) ->
        let base, lhs = compose stack left in
        let other, rhs = compose stack right in
        (if base <> other then
           let show ty =
             Pprint_typed_ast.show_int_ty (Conversions.convert_int_ty ty)
           in
           type_error right
             (Printf.sprintf
                "Refinements must share an integer base. Expected %s, found %s."
                (show base) (show other)));
        (base, at (Typed_ast.Combine (op, lhs, rhs)))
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
          | AliasType (TRef (RClass parent)) -> named stack parent
          | AliasType target -> (ty stack target, [])
          | AliasNot _ | AliasBinary _ ->
              let base, predicate = compose stack alias.elt.target in
              (TInt base, [ Typed_ast.{ alias = name; predicate } ])
        in
        let predicates =
          match alias.elt.refinement with
          | None -> inherited
          | Some r -> type_refinement !pure_context alias base r :: inherited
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
  (* Resolve direct signature slots before mapping the rest of the declaration.
     Ordinary type checking and lowering only need their integer bases. *)
  let signatures = Hashtbl.create 16 in
  let seen = Hashtbl.create 16 in
  let slot = function
    | TRef (RClass name) as t -> (
        match named [] name with
        | (TInt base as ty), (_ :: _ as predicates) ->
            ( ty,
              Some
                Typed_ast.
                  {
                    name = show_qualified_name name;
                    base = Conversions.convert_int_ty base;
                    predicates;
                  } )
        | _ -> (t, None))
    | t -> (t, None)
  in
  (* Register scalar headers before typing predicates, in any declaration
     order. Pure signatures cannot depend on predicates themselves. *)
  pure_context :=
    Purity.headers declarations (fun t ->
        match slot t with _, Some _ -> None | _, None -> Some (expand t));
  let type_contract node args ret c =
    let base ty =
      let ty = expand ty in
      (match ty with
      | TInt _ | TBool -> ()
      | _ -> type_error node "Contracts require integer, char or bool values.");
      Conversions.convert_ty ty
    in
    let context =
      List.fold_left
        (fun tc (ty, id) ->
          if id = "result" && c.ensures <> [] then
            type_error node
              "Parameter 'result' conflicts with the postcondition result.";
          Tctxt.add_local tc id (base ty, true))
        !pure_context args
    in
    let post =
      match ret with
      | RetVoid -> context
      | RetVal ty -> Tctxt.add_local context "result" (base ty, true)
    in
    {
      requires = List.map (Type_stmt.type_condition context) c.requires;
      ensures = List.map (Type_stmt.type_condition post) c.ensures;
    }
  in
  let signature node definition fname params annotations args ret pure contract
      =
    let args, inputs =
      List.split
        (List.map
           (fun (ty, id) ->
             let base, spec = slot ty in
             ((base, id), (id, spec)))
           args)
    in
    let ret, output =
      match ret with
      | RetVoid -> (RetVoid, None)
      | RetVal ty ->
          let base, spec = slot ty in
          (RetVal base, spec)
    in
    let predicates =
      Option.map (fun (r : Typed_ast.refined_type) -> r.predicates)
    in
    let refined_inputs = List.exists (fun (_, r) -> Option.is_some r) inputs in
    let shape =
      if refined_inputs || Option.is_some output then
        Some (List.map (fun (_, r) -> predicates r) inputs, predicates output)
      else None
    in
    let contracted = has_contract contract in
    let spec =
      if contracted || Option.is_some shape then (
        if pure then type_error node "Pure functions cannot declare contracts.";
        if contracted && fname = "main" && contract.requires <> [] then
          type_error node "main cannot have preconditions.";
        if
          params <> []
          || has_annotation "C" annotations
          || List.exists
               (fun (name, _) -> Option.is_some (Util.Gpu.annotation name.elt))
               annotations
        then
          type_error node
            "Refined signatures and contracts require a non-generic Blink host \
             function.";
        if
          List.length (List.sort_uniq String.compare (List.map fst inputs))
          <> List.length inputs
        then
          type_error node "Refined functions require distinct parameter names.";
        if fname = "main" && refined_inputs then
          type_error node "main cannot require refined arguments.";
        let contract =
          if contracted then type_contract node args ret contract
          else { requires = []; ensures = [] }
        in
        if definition || not (Hashtbl.mem signatures fname) then
          Hashtbl.replace signatures fname
            Typed_ast.{ inputs; output; contract };
        let expressions xs = List.map (fun n -> n.elt) xs in
        if contracted then
          Some
            ( List.map fst inputs,
              expressions contract.requires,
              expressions contract.ensures )
        else None)
      else None
    in
    (match Hashtbl.find_opt seen fname with
    | Some (_, prior) when prior <> spec ->
        type_error node
          ("Mismatched contracts in declarations of " ^ fname ^ ".")
    | Some (previous, _) when previous <> shape ->
        type_error node
          ("Mismatched refinements in declarations of " ^ fname ^ ".")
    | _ -> Hashtbl.replace seen fname (shape, spec));
    (args, ret)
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
                        AliasType
                          (fst
                             (resolve []
                                (unqualified_name alias.elt.aname)
                                alias));
                    };
                };
            }
      | Function fn ->
          let f = fn.elt in
          let args, frtyp =
            signature fn true f.fname f.type_params f.annotations f.args f.frtyp
              f.pure f.contract
          in
          Function
            (map_fdecl_types ~local_ty expand
               { fn with elt = { f with args; frtyp } })
      | Prototype pn ->
          let p = pn.elt in
          let args, frtyp =
            signature pn false p.fname p.type_params p.annotations p.args
              p.frtyp p.pure p.contract
          in
          Prototype
            (map_proto_types expand { pn with elt = { p with args; frtyp } })
      | Class cn ->
          List.iter
            (fun (fn : fdecl node) ->
              if has_contract fn.elt.contract then
                type_error fn "Methods cannot declare contracts.")
            cn.elt.methods;
          Class (map_cdecl_types ~local_ty expand cn)
      | Interface i ->
          List.iter
            (fun (pn : proto node) ->
              if has_contract pn.elt.contract then
                type_error pn "Methods cannot declare contracts.")
            i.elt.protos;
          Interface (map_idecl_types expand i)
      | Global gn ->
          Global
            {
              gn with
              elt = map_variable_decl expand (map_exp_types expand) gn.elt;
            }
    in
    { item with elt = { item.elt with declaration } }
  in
  try (Prog (directives, List.map map declarations), complete, signatures)
  with InvalidObjectType loc ->
    type_error { elt = (); loc } "Object construction requires a class type."

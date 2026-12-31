open Ast
(** Resolve files in their own lexical scope, then combine declarations. Module
    metadata stays in the frontend; subsequent phases receive resolved names. *)

open Module_model
module Names = Set.Make (String)

type kind =
  | Function_kind
  | Class_kind
  | Interface_kind
  | Global_kind
  | Alias_kind

type symbol = { identity : string; kind : kind; public : bool }
type import_binding = Module_alias of module_id | Imported_symbol of symbol

type scope = {
  source : source;
  declarations : (string, symbol) Hashtbl.t;
  imports : (string, import_binding) Hashtbl.t;
}

exception Resolution_error of diagnostic

let fail (node : 'a node) message =
  raise (Resolution_error { loc = node.loc; message })

let declaration_info = function
  | Function fn -> (fn.elt.fname, Function_kind, fn.elt.annotations)
  | Prototype pn -> (pn.elt.fname, Function_kind, pn.elt.annotations)
  | Class cn -> (cn.elt.cname, Class_kind, cn.elt.annotations)
  | Interface value -> (value.elt.iname, Interface_kind, [])
  | Global gn -> (variable_name gn.elt, Global_kind, [])
  | TypeAlias alias -> (alias.elt.aname.elt, Alias_kind, [])

let make_scope entry source =
  let declarations = Hashtbl.create 16 in
  let seen = Hashtbl.create 16 in
  let (Prog (_, items)) = source.program in
  List.iter
    (fun item ->
      let decl = item.elt.declaration in
      let name, kind, annotations = declaration_info decl in
      let is_external =
        match decl with
        | Prototype _ -> has_annotation "C" annotations
        | Function _
          when has_annotation "C" annotations
               && not
                    (List.exists
                       (fun (name, _) ->
                         Option.is_some (Util.Gpu.annotation name.elt))
                       annotations) ->
            fail item
              "@C is only supported on prototypes; define a Blink wrapper \
               instead."
        | _ -> false
      in
      if
        name = "main"
        && (source.id <> entry || kind <> Function_kind || is_external)
      then
        fail item "Only the entry module may declare the Blink function main.";
      let identity =
        if is_external || name = "main" then name
        else
          match Module_symbols.encode ~owner:source.id ~name with
          | Ok identity -> identity
          | Error diagnostic -> raise (Resolution_error diagnostic)
      in
      let public = Option.is_some item.elt.export_loc in
      (match Hashtbl.find_opt seen name with
      | None -> Hashtbl.add seen name [ decl ]
      | Some [ previous ] -> (
          (* Only one prototype + definition pair may share a local name. *)
          match (previous, decl) with
          | (Prototype p, Function _ | Function _, Prototype p)
            when not (has_annotation "C" p.elt.annotations) ->
              Hashtbl.replace seen name [ previous; decl ]
          | _ -> fail item ("Duplicate declaration " ^ name ^ "."))
      | Some _ -> fail item ("Duplicate declaration " ^ name ^ "."));
      let public =
        public
        ||
        match Hashtbl.find_opt declarations name with
        | Some previous -> previous.public
        | None -> false
      in
      Hashtbl.replace declarations name { identity; kind; public })
    items;
  { source; declarations; imports = Hashtbl.create 16 }

let module_alias scope name =
  match Hashtbl.find_opt scope.imports name with
  | Some (Module_alias owner) -> Some owner
  | _ -> None

let exported_symbol by_id node owner qualifier name =
  let target =
    match Hashtbl.find_opt by_id owner with
    | Some target -> target
    | None -> fail node ("Module was not loaded: " ^ String.concat "." owner)
  in
  match Hashtbl.find_opt target.declarations name with
  | None ->
      fail node
        ("Module " ^ String.concat "." owner ^ " has no member " ^ name ^ ".")
  | Some symbol when not symbol.public ->
      fail node
        ("Member " ^ qualifier ^ "." ^ name
       ^ " is private; add export to its declaration.")
  | Some symbol -> symbol

let register_imports by_id scope =
  let add node binding =
    let description = function
      | Module_alias _ -> "import alias"
      | Imported_symbol _ -> "named import"
    in
    if Hashtbl.mem scope.declarations node.elt then
      fail node ("Import " ^ node.elt ^ " conflicts with a declaration.");
    (match (Hashtbl.find_opt scope.imports node.elt, binding) with
    | Some (Module_alias _), Module_alias _
    | Some (Imported_symbol _), Imported_symbol _ ->
        fail node ("Duplicate " ^ description binding ^ " " ^ node.elt ^ ".")
    | Some previous, _ ->
        fail node
          ("Import " ^ node.elt ^ " conflicts with an existing "
         ^ description previous ^ ".")
    | None, _ -> ());
    Hashtbl.add scope.imports node.elt binding
  in
  List.iter
    (fun import ->
      let owner =
        List.map (fun part -> part.elt) (name_components import.elt.path)
      in
      match import.elt.selection with
      | Module_import alias ->
          add
            (Option.value alias ~default:import.elt.path.elt.name)
            (Module_alias owner)
      | Named_import names ->
          List.iter
            (fun name ->
              let symbol =
                exported_symbol by_id name owner (String.concat "." owner)
                  name.elt
              in
              add name (Imported_symbol symbol))
            names)
    (program_imports scope.source.program)

let resolve graph : (program, diagnostic) result =
  try
    let scopes = List.map (make_scope graph.entry) graph.dependency_order in
    let by_id = Hashtbl.create (List.length scopes) in
    List.iter (fun scope -> Hashtbl.add by_id scope.source.id scope) scopes;
    List.iter (register_imports by_id) scopes;
    let resolve_scope scope =
      let find_local_symbol name =
        match Hashtbl.find_opt scope.declarations name with
        | Some _ as symbol -> symbol
        | None -> (
            match Hashtbl.find_opt scope.imports name with
            | Some (Imported_symbol symbol) -> Some symbol
            | _ -> None)
      in
      let local_symbol node name =
        match find_local_symbol name with
        | Some symbol -> symbol
        | None ->
            fail node
              ("Unknown name " ^ name ^ " in module "
              ^ String.concat "." scope.source.id
              ^ ".")
      in
      let imported_symbol node alias name =
        let owner =
          match module_alias scope alias with
          | Some owner -> owner
          | None -> fail node ("Unknown module alias " ^ alias ^ ".")
        in
        exported_symbol by_id node owner alias name
      in
      let bind node locals name =
        if Option.is_some (module_alias scope name) then
          fail node ("Binding " ^ name ^ " conflicts with an import alias.");
        Names.add name locals
      in
      let nominal_name ?required name =
        let symbol =
          match name.elt.qualifiers with
          | [] -> local_symbol name name.elt.name.elt
          | [ alias ] -> imported_symbol name alias.elt name.elt.name.elt
          | _ ->
              fail name
                "Class types must use a direct import alias (alias.Class)."
        in
        if
          symbol.kind <> Class_kind
          && symbol.kind <> Interface_kind
          && symbol.kind <> Alias_kind
          ||
          match required with
          | Some kind -> symbol.kind <> kind && symbol.kind <> Alias_kind
          | None -> false
        then
          fail name
            (show_qualified_name name
           ^ " is not the required class or interface type (or a type alias).");
        {
          name with
          elt =
            {
              qualifiers = [];
              name = { name.elt.name with elt = symbol.identity };
            };
        }
      in
      let rec ty = function
        | TUnique t -> TUnique (ty t)
        | TBorrow (k, t) -> TBorrow (k, ty t)
        | TTuple ts -> TTuple (List.map ty ts)
        | TRef (RClass name) -> TRef (RClass (nominal_name name))
        | TRef (RArray (element, size)) -> TRef (RArray (ty element, size))
        | TRef (RFun (args, ret)) -> TRef (RFun (List.map ty args, ret_ty ret))
        | TRef (RGeneric (name, args)) ->
            TRef (RGeneric (nominal_name name, List.map ty args))
        | primitive -> primitive
      and ret_ty = function
        | RetVoid -> RetVoid
        | RetVal value -> RetVal (ty value)
      in
      let rec exp implicit locals node =
        let recurse = exp implicit locals in
        let elt =
          match node.elt with
          | Id name when Names.mem name locals -> Id name
          | Id name when Option.is_some (module_alias scope name) ->
              fail node
                ("Module alias " ^ name
               ^ " is not a value; select an exported member.")
          | Id name
            when (name = Util.Gpu.sync_name
                 || Option.is_some (Util.Gpu.variable name))
                 && Option.is_none (find_local_symbol name) ->
              Id name
          | Id name ->
              let symbol = local_symbol node name in
              if symbol.kind <> Function_kind && symbol.kind <> Global_kind then
                fail node
                  (name
                 ^ " is a type, not a function or value; use new or a typed \
                    default initializer.");
              Id symbol.identity
          | Proj ({ elt = Id alias; _ }, member)
            when Option.is_some (module_alias scope alias) ->
              let symbol = imported_symbol node alias member in
              if symbol.kind <> Function_kind && symbol.kind <> Global_kind then
                fail node
                  (alias ^ "." ^ member
                 ^ " is a type, not a function or value; use new or a typed \
                    default initializer.");
              Id symbol.identity
          | Proj (base, member) -> Proj (recurse base, member)
          | Call (callee, args) -> Call (recurse callee, List.map recurse args)
          | Launch launch -> Launch (map_launch recurse launch)
          | Bop (op, left, right) -> Bop (op, recurse left, recurse right)
          | Uop (op, value) -> Uop (op, recurse value)
          | Index (base, index) -> Index (recurse base, recurse index)
          | Tuple values -> Tuple (List.map recurse values)
          | Array (values, on_heap) -> Array (List.map recurse values, on_heap)
          | Cast (value, target) -> Cast (recurse value, ty target)
          | Unique value -> Unique (recurse value)
          | Move value -> Move (recurse value)
          | Borrow (k, value) -> Borrow (k, recurse value)
          | ObjInit (name, fields) ->
              ObjInit
                ( {
                    name with
                    elt =
                      (match name.elt with
                      | RClass cn ->
                          RClass (nominal_name ~required:Class_kind cn)
                      | RGeneric (cn, args) ->
                          RGeneric
                            ( nominal_name ~required:Class_kind cn,
                              List.map ty args )
                      | _ -> fail name "Expected a class initializer.");
                  },
                  List.map (fun (field, value) -> (field, recurse value)) fields
                )
          | Conditional (test, yes, no) ->
              Conditional (recurse test, recurse yes, recurse no)
          | Lambda (captures, args, body) ->
              let captures = List.map recurse captures in
              let locals = lambda_locals implicit node captures args in
              Lambda (captures, args, block implicit locals body)
          | TypedLambda (captures, args, ret, body) ->
              let captures = List.map recurse captures in
              let locals =
                lambda_locals implicit node captures (List.map fst args)
              in
              TypedLambda
                ( captures,
                  List.map (fun (name, value) -> (name, ty value)) args,
                  ret_ty ret,
                  block implicit locals body )
          | (Bool _ | Int _ | Char _ | Float _ | Str _ | Null) as literal ->
              literal
        in
        { node with elt }
      and lambda_locals implicit node captures args =
        (* Only captures and parameters are lexical locals. Implicit class
           fields remain in typing's globals; typing still requires this. *)
        let locals =
          List.fold_left
            (fun locals capture ->
              match capture.elt with
              | Id name -> Names.add name locals
              | _ -> locals)
            implicit captures
        in
        List.fold_left (bind node) locals args
      and vdecl implicit locals (name, annotation, init, const) =
        ( name,
          Option.map ty annotation,
          Option.map (exp implicit locals) init,
          const )
      and block implicit locals stmts =
        match stmts with
        | [] -> []
        | node :: rest ->
            let recurse = exp implicit locals in
            let elt, next =
              match node.elt with
              | Destructure (p, annotation, init, const) ->
                  ( Destructure
                      (p, Option.map ty annotation, recurse init, const),
                    List.fold_left
                      (fun locals name -> bind name locals name.elt)
                      locals (pattern_bindings p) )
              | Decl declaration ->
                  let name = variable_name declaration in
                  ( Decl (map_variable_decl ty recurse declaration),
                    bind node locals name )
              | Assn (left, op, right) ->
                  (Assn (recurse left, op, recurse right), locals)
              | Assert value -> (Assert (recurse value), locals)
              | Ret value -> (Ret (Option.map recurse value), locals)
              | SCall (callee, args) ->
                  (SCall (recurse callee, List.map recurse args), locals)
              | SLaunch launch -> (SLaunch (map_launch recurse launch), locals)
              | If (test, yes, no) ->
                  ( If
                      ( recurse test,
                        block implicit locals yes,
                        block implicit locals no ),
                    locals )
              | While (test, body) ->
                  (While (recurse test, block implicit locals body), locals)
              | ForEach (kind, name, values, body) ->
                  ( ForEach
                      ( kind,
                        name,
                        recurse values,
                        block implicit (bind name locals name.elt) body ),
                    locals )
              | For (name, (start, stop, inclusive), step, body) ->
                  ( For
                      ( name,
                        (recurse start, recurse stop, inclusive),
                        Option.map recurse step,
                        block implicit (bind name locals name.elt) body ),
                    locals )
              | Free values -> (Free (List.map recurse values), locals)
              | Break -> (Break, locals)
              | Continue -> (Continue, locals)
            in
            { node with elt } :: block implicit next rest
      in
      let annotations values =
        List.map
          (fun ((name, _) as annotation) ->
            if Option.is_some (Util.Gpu.annotation name.elt) then annotation
            else map_annotation_exps (exp Names.empty Names.empty) annotation)
          values
      in
      let args values =
        List.map (fun (value, name) -> (ty value, name)) values
      in
      let contract args c =
        let locals = Names.of_list (List.map snd args) in
        {
          requires = List.map (exp Names.empty locals) c.requires;
          ensures =
            List.map (exp Names.empty (Names.add "result" locals)) c.ensures;
        }
      in
      let fn implicit locals identity node =
        let value : fdecl = node.elt in
        let locals =
          List.fold_left
            (fun locals (_, name) -> bind node locals name)
            locals value.args
        in
        {
          node with
          elt =
            {
              value with
              type_params = map_type_params ty value.type_params;
              fname = identity;
              annotations = annotations value.annotations;
              args = args value.args;
              frtyp = ret_ty value.frtyp;
              contract = contract value.args value.contract;
              body = block implicit locals value.body;
            };
        }
      in
      let (Prog (_, declarations)) = scope.source.program in
      List.map
        (fun node ->
          let name, _, _ = declaration_info node.elt.declaration in
          let identity = (local_symbol node name).identity in
          let declaration =
            match node.elt.declaration with
            | TypeAlias value ->
                let resolve r =
                  let locals = Names.singleton r.elt.binder.elt in
                  let predicate = exp Names.empty locals r.elt.predicate in
                  { r with elt = { r.elt with predicate } }
                in
                TypeAlias
                  {
                    value with
                    elt =
                      {
                        refinement = Option.map resolve value.elt.refinement;
                        aname = { value.elt.aname with elt = identity };
                        target = map_alias_target ty value.elt.target;
                      };
                  }
            | Global value ->
                let declaration =
                  map_variable_decl ty (exp Names.empty Names.empty) value.elt
                in
                let elt =
                  match declaration with
                  | Ordinary (_, annotation, init, const) ->
                      Ordinary (identity, annotation, init, const)
                  | Block_shared (name, annotation) ->
                      Block_shared ({ name with elt = identity }, annotation)
                in
                Global { value with elt }
            | Function value ->
                Function (fn Names.empty Names.empty identity value)
            | Prototype value ->
                List.iter
                  (fun (_, name) -> ignore (bind value Names.empty name))
                  value.elt.args;
                Prototype
                  {
                    value with
                    elt =
                      {
                        value.elt with
                        contract = contract value.elt.args value.elt.contract;
                        fname = identity;
                        type_params = map_type_params ty value.elt.type_params;
                        annotations = annotations value.elt.annotations;
                        args = args value.elt.args;
                        frtyp = ret_ty value.elt.frtyp;
                      };
                  }
            | Interface value ->
                Interface
                  {
                    value with
                    elt =
                      {
                        iname = identity;
                        iparams = map_type_params ty value.elt.iparams;
                        fields =
                          List.map
                            (fun (field : ifield node) ->
                              {
                                field with
                                elt =
                                  { field.elt with ftyp = ty field.elt.ftyp };
                              })
                            value.elt.fields;
                        protos =
                          List.map
                            (fun (p : proto node) ->
                              {
                                p with
                                elt =
                                  {
                                    p.elt with
                                    args = args p.elt.args;
                                    frtyp = ret_ty p.elt.frtyp;
                                    annotations = annotations p.elt.annotations;
                                  };
                              })
                            value.elt.protos;
                      };
                  }
            | Class value ->
                let fields =
                  List.fold_left
                    (fun locals field ->
                      let name, _, _, _ = field.elt in
                      bind field locals name)
                    Names.empty value.elt.fields
                in
                let methods =
                  List.map
                    (fun (method_node : fdecl node) ->
                      let constructor = method_node.elt.fname = name in
                      let locals =
                        if constructor then fields else Names.add "this" fields
                      in
                      fn fields locals
                        (if constructor then identity else method_node.elt.fname)
                        method_node)
                    value.elt.methods
                in
                Class
                  {
                    value with
                    elt =
                      {
                        cname = identity;
                        cparams = map_type_params ty value.elt.cparams;
                        impls =
                          List.map
                            (fun n ->
                              {
                                n with
                                elt =
                                  (match n.elt with
                                  | TRef (RClass name) ->
                                      TRef
                                        (RClass
                                           (nominal_name
                                              ~required:Interface_kind name))
                                  | TRef (RGeneric (name, args)) ->
                                      TRef
                                        (RGeneric
                                           ( nominal_name
                                               ~required:Interface_kind name,
                                             List.map ty args ))
                                  | _ ->
                                      fail n
                                        "Expected an interface implementation \
                                         type.");
                              })
                            value.elt.impls;
                        annotations = annotations value.elt.annotations;
                        fields =
                          List.map
                            (fun field ->
                              {
                                field with
                                elt = vdecl Names.empty Names.empty field.elt;
                              })
                            value.elt.fields;
                        methods;
                      };
                  }
          in
          { node with elt = { declaration; export_loc = None } })
        declarations
    in
    let cuda =
      List.find_map
        (fun source -> cuda_directive source.program)
        graph.dependency_order
    in
    Ok (Prog (Option.to_list cuda, List.concat_map resolve_scope scopes))
  with Resolution_error diagnostic -> Error diagnostic

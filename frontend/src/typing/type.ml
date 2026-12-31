open Ast
open Tctxt
open Type_stmt
open Type_util
module Printer = Pprint_typed_ast
module Gpu = Util.Gpu

let validate_gpu_annotations (Prog (_, declarations)) =
  let reject_placement annotations =
    List.iter
      (fun (name, _) ->
        if Option.is_some (Gpu.annotation name.elt) then
          type_error name
            "GPU annotations require a top-level function definition.")
      annotations
  in
  let classify (fn : fdecl node) =
    List.fold_left
      (fun space (name, args) ->
        match Gpu.annotation name.elt with
        | None -> space
        | Some annotation -> (
            if space <> Gpu.Host then
              type_error name "Duplicate or conflicting GPU annotation.";
            (match (annotation, args) with
            | _, None | Gpu.Global_annotation, Some (Transfer_args _) -> ()
            | _ -> type_error name "GPU annotations do not take arguments.");
            if has_annotation "C" fn.elt.annotations then
              type_error name "GPU annotations cannot be combined with @C.";
            if fn.elt.fname = "main" then
              type_error name "main must run on the host.";
            if fn.elt.type_params <> [] then
              type_error name "Generic GPU functions are not supported.";
            match annotation with
            | Gpu.Device_annotation -> Gpu.Device name.loc
            | Gpu.Global_annotation ->
                if fn.elt.frtyp <> RetVoid then
                  type_error name "@global kernels must return void.";
                Gpu.Global name.loc))
      Gpu.Host fn.elt.annotations
  in
  let gpu_functions =
    List.filter_map
      (fun declaration ->
        match declaration.elt.declaration with
        | Function fn -> (
            match classify fn with
            | Gpu.Host -> None
            | space -> Some (fn.elt.fname, space))
        | Prototype pn ->
            reject_placement pn.elt.annotations;
            None
        | Class cn ->
            reject_placement cn.elt.annotations;
            List.iter
              (fun (fn : fdecl node) -> reject_placement fn.elt.annotations)
              cn.elt.methods;
            None
        | Interface interface ->
            List.iter
              (fun (pn : proto node) -> reject_placement pn.elt.annotations)
              interface.elt.protos;
            None
        | Global _ | TypeAlias _ -> None)
      declarations
  in
  List.iter
    (fun declaration ->
      match declaration.elt.declaration with
      | Prototype pn when List.mem_assoc pn.elt.fname gpu_functions ->
          type_error pn "GPU functions cannot have a separate prototype."
      | _ -> ())
    declarations;
  gpu_functions

let type_annotations (tc : Tctxt.t) =
  List.map (fun (i, ens_opt) ->
      let e' =
        match ens_opt with
        | Some (Positional_args ens) ->
            Some
              (List.map
                 (fun en ->
                   if is_const en then type_exp tc en None |> fst
                   else
                     type_error i
                       "Expected compile-constant or fully-typed lambda for \
                        annotation argument")
                 ens)
        | Some (Transfer_args _) ->
            type_error i "Transfer lists require a @global kernel."
        | None -> None
      in
      (i.elt, e'))

let validate_c_signature node annotations typed_args typed_ret =
  let rec contains predicate ty =
    predicate ty
    ||
    match ty with
    | Typed_ast.TTuple ts -> List.exists (contains predicate) ts
    | TRef (RArray (ty, _)) -> contains predicate ty
    | TRef (RFun (args, ret)) -> in_signature predicate args ret
    | _ -> false
  and in_signature predicate args ret =
    List.exists (contains predicate) args
    || match ret with RetVoid -> false | RetVal ty -> contains predicate ty
  in
  if has_annotation "C" annotations then (
    let has predicate =
      in_signature predicate (List.map fst typed_args) typed_ret
    in
    if has is_borrow then
      type_error node "Borrows are not supported in @C signatures.";
    if has (function TUnique _ -> true | _ -> false) then
      type_error node "Unique ownership is not supported in @C signatures.";
    if has (function TTuple _ -> true | _ -> false) then
      type_error node "Tuples are not supported in @C signatures.")

let type_fn ?(enclosing_class : id option) (tc : Tctxt.t) (fn : fdecl node) :
    Typed_ast.fdecl =
  let { elt = { annotations; frtyp; fname; args; body; inline; _ }; loc = _ } =
    fn
  in
  let args', frtyp' = validate_and_convert_signature fn tc args frtyp in
  validate_c_signature fn annotations args' frtyp';
  if
    enclosing_class = None && fname = "main"
    && (List.exists (fun (ty, _) -> tracked_binding ty) args'
       || match frtyp' with RetVal ty -> contains_owner ty | RetVoid -> false)
  then type_error fn "main cannot receive or return an owner or borrow.";
  let execution_space =
    match enclosing_class with
    | Some _ -> Gpu.Host
    | None ->
        Option.value (List.assoc_opt fname tc.gpu_functions) ~default:Gpu.Host
  in
  if Gpu.is_device_code execution_space then (
    List.iter (fun (ty, _) -> check_gpu_value tc fn ty) args';
    match frtyp' with RetVoid -> () | RetVal ty -> check_gpu_scalar fn ty);
  let spec =
    if enclosing_class = None then Tctxt.signature tc fname else None
  in
  let result_refinement =
    Option.map
      (fun target -> (fname, target))
      (Option.bind spec (fun s -> s.output))
  in
  let body_context =
    List.fold_left
      (fun acc (ty, id) ->
        let refined = Option.bind spec (fun s -> List.assoc id s.inputs) in
        bind_parameter ?refined fn acc id ty)
      { tc with execution_space; result_refinement }
      args'
  in
  let _tc_final, typed_body, does_ret =
    type_body body_context (List.map snd args') frtyp' body enclosing_class
  in
  let annotations' =
    List.filter
      (fun (name, _) -> Option.is_none (Gpu.annotation name.elt))
      annotations
    |> type_annotations tc
  in
  check_body_return_completeness fn frtyp' ~does_ret
    ~body_kind:("function " ^ fname);
  {
    annotations = annotations';
    execution_space;
    origins = [];
    frtyp = frtyp';
    fname;
    args = args';
    body = typed_body;
    inline;
  }

let type_proto (tc : Tctxt.t) (pn : proto node) : Typed_ast.proto =
  let { elt = { annotations; frtyp; fname; args; _ }; loc = _ } = pn in
  let typed_args, frtyp' = validate_and_convert_signature pn tc args frtyp in
  validate_c_signature pn annotations typed_args frtyp';
  let args' = List.map fst typed_args in
  let annotations' = type_annotations tc annotations in
  { annotations = annotations'; frtyp = frtyp'; fname; args = args' }

let field_type tc node ty init =
  let ty = validate_and_convert_ty ~allow_unique:true node tc ty in
  if contains_owner ty && Option.is_some init then
    type_error node "An owned field must be initialized at construction.";
  ty

let type_field (tc : Tctxt.t) (cname : id) (fn : ordinary_vdecl node) :
    Typed_ast.field =
  let { elt = vd; loc } = fn in
  let fieldName, fty_opt, en_opt, _const = vd in
  let stmt_n = { elt = Decl (Ordinary vd); loc } in
  match (fty_opt, en_opt) with
  | Some (TRef (RFun _)), _ ->
      type_error stmt_n
        "Lambdas not allowed at class field level - please use function \
         instead."
  | _, Some { elt = Lambda _ | TypedLambda _; loc = _ } ->
      type_error stmt_n
        "Lambdas not allowed at class field level - please use function \
         instead."
  | Some ty, None ->
      let ftyp = field_type tc fn ty en_opt in
      (* A field without a source initializer is mandatory at construction.
         Its stored fallback is unreachable; do not require or invoke a constructor. *)
      let rec fallback = function
        | Typed_ast.TRef ref_ty | TUnique (TRef ref_ty) -> Typed_ast.Null ref_ty
        | Typed_ast.TTuple types as ty ->
            Typed_ast.Tuple (List.map fallback types, ty)
        | ty -> create_default_init stmt_n tc ty
      in
      let init = fallback ftyp in
      { fieldName; ftyp; init }
  | _ ->
      let init, ftyp =
        type_variable_initializer stmt_n tc fty_opt en_opt (Some cname)
      in
      { fieldName; ftyp; init }

let type_class (tc : Tctxt.t) (tfields : Typed_ast.field list) (cn : cdecl node)
    : Typed_ast.cdecl =
  let { elt = { annotations; cname; impls; methods; _ }; loc = _ } = cn in
  (match
     List.find_opt
       (fun ({ elt = fn; loc = _ } : fdecl node) -> fn.fname = cname)
       methods
   with
  | Some { elt = { frtyp = RetVoid; _ }; loc = _ } ->
      type_error cn "Constructor cannot return void."
  | Some _ | None -> ());
  let globals' =
    match lookup_class_option cname tc with
    | Some (fields, _) ->
        List.map
          (fun (field, field_ty, is_const, _) -> (field, (field_ty, is_const)))
          fields
    | None -> type_error cn ("Class " ^ cname ^ " is undefined.")
  in
  let class_tc = { tc with globals = globals' @ tc.globals } in
  let type_mthd (method_node : fdecl node) =
    let name = method_node.elt.fname in
    let method_tc =
      if name = cname then class_tc
      else
        (* A destructor receives field access to the live owner. Keep this
           binding const and let ownership analysis guard transfers. *)
        let self = Typed_ast.TRef (RClass cname) in
        let self =
          if name = Util.Constants.Methods.drop then Typed_ast.TUnique self
          else self
        in
        add_local class_tc "this" (self, true)
    in
    type_fn ~enclosing_class:cname method_tc method_node
  in
  let tmethods = List.map type_mthd methods in
  let annotations' = type_annotations tc annotations in
  {
    annotations = annotations';
    cname;
    impls = List.map resolved_interface_name impls;
    fields = tfields;
    methods = tmethods;
  }

let create_proto_ctxt (tc : Tctxt.t) (pns : proto node list) : Tctxt.t =
  let rec aux (tc : Tctxt.t) : proto node list -> Tctxt.t = function
    | pn :: t -> (
        match lookup_proto_option pn.elt.fname tc with
        | Some _ ->
            type_error pn
              (Printf.sprintf "Function prototype with name %s already defined."
                 pn.elt.fname)
        | None ->
            let args, ret =
              validate_and_convert_signature pn tc pn.elt.args pn.elt.frtyp
            in
            validate_c_signature pn pn.elt.annotations args ret;
            let func_type = Typed_ast.TRef (RFun (List.map fst args, ret)) in
            let externally_defined = has_annotation "C" pn.elt.annotations in
            let new_tc =
              Tctxt.set_proto tc pn.elt.fname (func_type, externally_defined)
            in
            aux new_tc t)
    | [] -> tc
  in
  aux tc pns

let kernel_transfers (fn : fdecl node) args =
  let annotation =
    List.find_map
      (function
        | name, Some (Transfer_args lists) when name.elt = "global" ->
            Some (name, lists)
        | _ -> None)
      fn.elt.annotations
  in
  match annotation with
  | None -> None
  | Some (annotation, lists) ->
      let parameter_kinds =
        List.map (fun (ty, name) -> (name, gpu_buffer_kind ty)) args
      in
      let add_list seen (key, parameters) =
        if key.elt <> "in" && key.elt <> "out" then
          type_error key "Expected an in or out transfer list.";
        if List.mem_assoc key.elt seen then
          type_error key ("Duplicate " ^ key.elt ^ " transfer list.");
        let add_parameter names parameter =
          (match List.assoc_opt parameter.elt parameter_kinds with
          | None ->
              type_error parameter
                ("Unknown kernel parameter " ^ parameter.elt ^ ".")
          | Some None ->
              type_error parameter
                "Transfer lists require array or class parameters."
          | Some (Some _) -> ());
          if List.mem parameter.elt names then
            type_error parameter
              ("Duplicate parameter " ^ parameter.elt ^ " in " ^ key.elt
             ^ " transfer list.");
          parameter.elt :: names
        in
        (key.elt, List.fold_left add_parameter [] parameters) :: seen
      in
      let lists = List.fold_left add_list [] lists in
      let includes key name =
        List.mem name (Option.value (List.assoc_opt key lists) ~default:[])
      in
      Some
        (List.map
           (function
             | _, None -> None
             | name, Some kind -> (
                 match (includes "in" name, includes "out" name) with
                 | true, true -> Some Gpu.Upload_and_download
                 | true, false -> Some Gpu.Upload
                 | false, true -> Some Gpu.Download
                 | false, false ->
                     type_error annotation
                       (String.capitalize_ascii kind
                       ^ " parameter " ^ name
                       ^ " must be in an in or out transfer list.")))
           parameter_kinds)

let create_fn_ctxt (tc : Tctxt.t) (fns : fdecl node list) : Tctxt.t =
  let reconcile_proto tc (fn : fdecl node) func_type =
    let fname = fn.elt.fname in
    match lookup_proto_option fname tc with
    | Some (proto_type, _) when not (equal_ty proto_type func_type) ->
        type_error fn
          ("Definition of " ^ fname ^ " has type " ^ Printer.show_ty func_type
         ^ ", but its prototype declares " ^ Printer.show_ty proto_type ^ ".")
    | Some _ | None -> Tctxt.set_proto tc fname (func_type, true)
  in
  let rec aux (tc : Tctxt.t) : fdecl node list -> Tctxt.t = function
    | fn :: t -> (
        match lookup_global_option fn.elt.fname tc with
        | Some _ ->
            type_error fn
              (Printf.sprintf "Function with name %s already defined."
                 fn.elt.fname)
        | None ->
            let args, ret =
              validate_and_convert_signature fn tc fn.elt.args fn.elt.frtyp
            in
            let func_type = Typed_ast.TRef (RFun (List.map fst args, ret)) in
            let tc =
              match kernel_transfers fn args with
              | Some transfers ->
                  {
                    tc with
                    kernel_transfers =
                      (fn.elt.fname, transfers) :: tc.kernel_transfers;
                  }
              | None -> tc
            in
            let new_tc = Tctxt.add_global tc fn.elt.fname (func_type, false) in
            let new_tc' = reconcile_proto new_tc fn func_type in
            aux new_tc' t)
    | [] -> tc
  in
  aux tc fns

let create_class_name_ctxt (tc : Tctxt.t) (cns : cdecl node list) : Tctxt.t =
  List.fold_left
    (fun tc cn ->
      let cname = cn.elt.cname in
      match lookup_class_option cname tc with
      | Some _ -> type_error cn ("Class with name " ^ cname ^ " already exists.")
      | None -> Tctxt.add_class tc cname [] [])
    tc cns

let get_method_header (tc : Tctxt.t) (method_node : fdecl node) : method_header
    =
  if method_node.elt.type_params <> [] then
    type_error method_node "Generic methods are not supported.";
  let ({ fname; frtyp; args; _ } : fdecl) = method_node.elt in
  let typed_args, typed_ret =
    validate_and_convert_signature method_node tc args frtyp
  in
  (fname, typed_ret, typed_args)

let create_class_header_ctxt (tc : Tctxt.t) (cns : cdecl node list) : Tctxt.t =
  let get_field_header (field : ordinary_vdecl node) =
    let { elt = field_name, ty, init, const; loc = _ } = field in
    match ty with
    | Some ty ->
        Some
          (field_name, field_type tc field ty init, const, Option.is_some init)
    | None -> None
  in
  List.fold_left
    (fun tc cn ->
      let cname = cn.elt.cname in
      let fields = List.filter_map get_field_header cn.elt.fields in
      let methods = List.map (get_method_header tc) cn.elt.methods in
      Tctxt.set_class tc cname fields methods)
    tc cns

let create_class_ctxt (tc : Tctxt.t) (cns : cdecl node list) :
    Tctxt.t * (cdecl node * Typed_ast.field list) list =
  let rec aux (tc : Tctxt.t) typed_fields = function
    | cn :: t ->
        let cname = cn.elt.cname in
        let fields_with_types =
          List.map
            (fun field -> (field, type_field tc cname field))
            cn.elt.fields
        in
        let tfields = List.map snd fields_with_types in
        let fields =
          List.map
            (fun (field, (typed_field : Typed_ast.field)) ->
              let { elt = _, _ty_opt, init, const; loc = _ } = field in
              ( typed_field.fieldName,
                typed_field.ftyp,
                const,
                Option.is_some init ))
            fields_with_types
        in
        let method_headers = List.map (get_method_header tc) cn.elt.methods in
        let new_tc = Tctxt.set_class tc cname fields method_headers in
        aux new_tc ((cn, tfields) :: typed_fields) t
    | [] -> (tc, List.rev typed_fields)
  in
  aux tc [] cns

let check_undefined_protos tc =
  let undefined_protos =
    List.filter_map
      (fun (id, (_, defined)) -> if defined then None else Some id)
      tc.protos
  in
  match undefined_protos with
  | [] -> ()
  | _ ->
      type_failure
        ("The following function prototypes are undefined:\n"
        ^ String.concat "\n" undefined_protos)

(* Resolution preserves exact C names. Reconcile shared declarations only after
   nominal class identities are resolved, using the ordinary signature rules.
   Do not deduplicate solely by spelling: LLVM would silently rename conflicts. *)
let reconcile_external_prototypes tc prototypes =
  let seen = Hashtbl.create 16 in
  List.filter
    (fun (prototype : proto node) ->
      let name = prototype.elt.fname in
      match Hashtbl.find_opt seen name with
      | None ->
          Hashtbl.add seen name prototype;
          true
      | Some previous ->
          if
            not
              (has_annotation "C" previous.elt.annotations
              && has_annotation "C" prototype.elt.annotations)
          then
            type_error prototype ("Duplicate function prototype " ^ name ^ ".");
          let signature node =
            validate_and_convert_function_ty node tc node.elt.args
              node.elt.frtyp
          in
          if not (equal_ty (signature previous) (signature prototype)) then
            type_error prototype
              ("Conflicting @C signatures for " ^ name ^ "; first declared at "
              ^ Util.Range.string_of_range previous.loc
              ^ ".");
          false)
    prototypes

let create_interface_ctxt tc declarations =
  let tc =
    List.fold_left
      (fun tc (i : idecl node) ->
        if
          Option.is_some (lookup_interface_option i.elt.iname tc)
          || Option.is_some (lookup_class_option i.elt.iname tc)
        then type_error i ("Duplicate interface or class " ^ i.elt.iname ^ ".");
        {
          tc with
          interfaces =
            (i.elt.iname, { fields = []; methods = [] }) :: tc.interfaces;
        })
      tc declarations
  in
  List.fold_left
    (fun tc (i : idecl node) ->
      let fields =
        List.map
          (fun (f : ifield node) ->
            let ftyp = validate_and_convert_ty f tc f.elt.ftyp in
            (match ftyp with
            | Typed_ast.TRef (RFun _) ->
                type_error f
                  "Function fields are not supported; use an interface method."
            | _ -> ());
            Typed_ast.
              { fieldName = f.elt.fieldName; ftyp; fconst = f.elt.fconst })
          i.elt.fields
      in
      let methods =
        List.map
          (fun (p : proto node) ->
            let args, ret =
              validate_and_convert_signature p tc p.elt.args p.elt.frtyp
            in
            (p.elt.fname, ret, args))
          i.elt.protos
      in
      {
        tc with
        interfaces =
          (i.elt.iname, { fields; methods })
          :: List.remove_assoc i.elt.iname tc.interfaces;
      })
    tc declarations

let validate_implementations tc classes =
  List.fold_left
    (fun tc (c : cdecl node) ->
      let seen = Hashtbl.create 8 in
      let method_names = Hashtbl.create 8 in
      let field_names = Hashtbl.create 8 in
      List.iter
        (fun (f : ordinary_vdecl node) ->
          let name, _, _, _ = f.elt in
          if Hashtbl.mem field_names name then
            type_error f ("Duplicate class field " ^ name ^ ".");
          Hashtbl.add field_names name ())
        c.elt.fields;
      List.iter
        (fun (m : fdecl node) ->
          if Hashtbl.mem method_names m.elt.fname then
            type_error m ("Duplicate class method " ^ m.elt.fname ^ ".");
          Hashtbl.add method_names m.elt.fname ())
        c.elt.methods;
      let names =
        List.map
          (fun name ->
            let iname = resolved_interface_name name in
            let owner =
              match
                Option.bind tc.generics (fun state ->
                    Nominal_generics.arguments state.nominals iname)
              with
              | Some (owner, _) -> owner
              | None -> iname
            in
            (match Hashtbl.find_opt seen owner with
            | Some previous when previous = iname ->
                type_error name
                  ("Duplicate implemented interface " ^ iname ^ ".")
            | Some _ ->
                type_error name
                  ("Conflicting specializations of implemented interface "
                 ^ owner ^ ".")
            | None -> Hashtbl.add seen owner iname);
            let required =
              match lookup_interface_option iname tc with
              | Some info -> info.methods
              | None -> type_error name ("Unknown interface " ^ iname ^ ".")
            in
            List.iter
              (fun (method_name, ret, args) ->
                match
                  List.find_opt
                    (fun (m : fdecl node) ->
                      m.elt.fname = method_name && m.elt.fname <> c.elt.cname)
                    c.elt.methods
                with
                | None ->
                    type_error c
                      ("Class " ^ c.elt.cname ^ " is missing interface method "
                     ^ method_name ^ " from " ^ iname ^ ".")
                | Some method_node ->
                    let actual_args, actual_ret =
                      validate_and_convert_signature method_node tc
                        method_node.elt.args method_node.elt.frtyp
                    in
                    if
                      not
                        (lists_equal_exact equal_ty (List.map fst args)
                           (List.map fst actual_args)
                        && equal_ret_ty ret actual_ret)
                    then
                      type_error method_node
                        ("Interface method " ^ method_name
                       ^ " signature does not match " ^ iname ^ "."))
              required;
            iname)
          c.elt.impls
      in
      { tc with implementations = (c.elt.cname, names) :: tc.implementations })
    tc classes

let validate_impl_fields tc classes =
  List.iter
    (fun (c : cdecl node) ->
      List.iter
        (fun name ->
          let iname = resolved_interface_name name in
          let info = Option.get (lookup_interface_option iname tc) in
          List.iter
            (fun (required : Typed_ast.ifield) ->
              match lookup_field_option c.elt.cname required.fieldName tc with
              | None ->
                  type_error c
                    ("Class " ^ c.elt.cname ^ " is missing interface field "
                   ^ required.fieldName ^ " from " ^ iname ^ ".")
              | Some (actual, is_const) ->
                  let field =
                    List.find
                      (fun (f : ordinary_vdecl node) ->
                        let n, _, _, _ = f.elt in
                        n = required.fieldName)
                      c.elt.fields
                  in
                  if not (equal_ty actual required.ftyp) then
                    type_error field
                      ("Interface field " ^ required.fieldName
                     ^ " type does not match " ^ iname ^ ".");
                  if is_const && not required.fconst then
                    type_error field
                      ("Interface field " ^ required.fieldName
                     ^ " must be mutable to implement " ^ iname ^ "."))
            info.fields)
        c.elt.impls)
    classes

(* Globals are resolved independently of source order. Initializers are typed
   with the referenced declarations' types before folding their values. *)
let type_globals tc declarations =
  let pending = Hashtbl.create (List.length declarations) in
  let complete = Hashtbl.create (List.length declarations) in
  let context = ref tc in
  let rec supported node = function
    | Typed_ast.(TBool | TInt _ | TFloat _ | TRef RString) -> ()
    | Typed_ast.TTuple elements -> List.iter (supported node) elements
    | _ ->
        type_error node
          "Globals currently support only bool, integer, float, string, and \
           tuple types with supported elements."
  in
  List.iter
    (fun (node : vdecl node) ->
      let name = variable_name node.elt in
      if name = "main" then
        type_error node
          "Only the entry module may declare the Blink function main.";
      if
        Hashtbl.mem pending name
        || Option.is_some (lookup_option name tc)
        || Option.is_some (lookup_class_option name tc)
        || Option.is_some (lookup_interface_option name tc)
        || Option.is_some (lookup_generic_option name tc)
      then type_error node ("Duplicate declaration " ^ name ^ ".");
      (match node.elt with
      | Ordinary (_, annotation, _, _) ->
          Option.iter
            (fun ty -> supported node (validate_and_convert_ty node tc ty))
            annotation
      | Block_shared _ -> ());
      Hashtbl.add pending name node)
    declarations;
  let invalid node =
    type_error node
      "Global initializer must be a literal, integer constant expression, or \
       constant global reference."
  in
  let rec resolve stack (node : vdecl node) =
    let gname = variable_name node.elt in
    match (Hashtbl.find_opt complete gname, node.elt) with
    | Some typed, _ -> typed
    | None, Block_shared (_, annotation) ->
        let ty, fixed_binding = type_shared_storage !context annotation in
        let typed = (gname, ty, Gpu.Block_shared, fixed_binding) in
        Hashtbl.add complete gname typed;
        context := add_shared_global !context gname (ty, fixed_binding);
        typed
    | None, Ordinary (_, gtyp, ginit, gconst) ->
        if List.mem gname stack then
          type_error node
            ("Cyclic global initializer dependency: "
            ^ String.concat " -> " (List.rev (gname :: stack))
            ^ ".");
        let stack = gname :: stack in
        let rec dependencies expression =
          match expression.elt with
          | Bool _ | Int _ | Char _ | Float _ | Str _ -> ()
          | Tuple elements -> List.iter dependencies elements
          | Id name -> (
              match Hashtbl.find_opt pending name with
              | Some ({ elt = Ordinary (_, _, _, true); _ } as dependency) ->
                  ignore (resolve stack dependency)
              | Some { elt = Block_shared _; _ } ->
                  type_error expression
                    ("Global initializer cannot read shared variable " ^ name
                   ^ ".")
              | Some _ ->
                  type_error expression
                    ("Global initializer cannot read mutable global " ^ name
                   ^ ".")
              | None -> invalid expression)
          | Uop ((Neg | BNeg), value) -> dependencies value
          | Bop
              ( ( Add | Sub | Mul | Div | Mod | Pow | Shl | Lshr | Ashr | BAnd
                | BXor | BOr ),
                left,
                right ) ->
              dependencies left;
              dependencies right
          | _ -> invalid expression
        in
        Option.iter dependencies ginit;
        if gconst && Option.is_none ginit then
          type_error node "Constant globals require an initializer.";
        let stmt = { elt = Decl node.elt; loc = node.loc } in
        let initial, ty =
          type_variable_initializer stmt !context gtyp ginit None
        in
        supported node ty;
        let init_node = Option.value ginit ~default:(no_loc (Int Z.zero)) in
        let float_constant value float_ty =
          let value =
            match float_ty with
            | Typed_ast.Tf32 -> Int32.float_of_bits (Int32.bits_of_float value)
            | Typed_ast.Tf64 -> value
          in
          Typed_ast.Float (value, float_ty)
        in
        let unary_source source =
          match source.elt with Uop (_, value) -> value | _ -> source
        in
        let rec fold source = function
          | Typed_ast.(Bool _ | Int _ | Char _ | Str _) as literal -> literal
          | Typed_ast.Float (value, float_ty) -> float_constant value float_ty
          | Typed_ast.Tuple (elements, ty) ->
              let elements =
                match source.elt with
                | Tuple sources -> List.map2 fold sources elements
                | _ -> List.map (fold source) elements
              in
              Typed_ast.Tuple (elements, ty)
          | Typed_ast.Id (_, (TRef RString | TTuple _)) as reference ->
              (* Reuse the defining initializer to preserve string identity,
                 including for strings stored in tuples. *)
              reference
          | Typed_ast.Id (name, _) -> (
              match Hashtbl.find complete name with
              | _, _, Gpu.Initialized init, _ -> init
              | _ -> invalid source)
          | Typed_ast.Cast (value, target) -> (
              let value = fold source value in
              match (integer_literal_value value, value, target) with
              | Some value, _, Typed_ast.TInt int_ty ->
                  fst (type_integer_constant source value int_ty)
              | Some value, _, Typed_ast.TFloat float_ty ->
                  let value = Z.to_float value in
                  if not (float_is_representable_in_ty value float_ty) then
                    type_error source
                      "Global initializer does not fit its floating-point type.";
                  float_constant value float_ty
              | None, Typed_ast.Float (value, _), Typed_ast.TFloat float_ty ->
                  if not (float_is_representable_in_ty value float_ty) then
                    type_error source
                      "Global initializer does not fit its floating-point type.";
                  float_constant value float_ty
              | _ -> invalid source)
          | Typed_ast.Uop (Typed_ast.Neg, value, Typed_ast.TFloat float_ty) -> (
              match fold (unary_source source) value with
              | Typed_ast.Float (value, _) -> float_constant (-.value) float_ty
              | _ -> invalid source)
          | Typed_ast.Uop (op, value, Typed_ast.TInt int_ty) ->
              let value = integer (unary_source source) value in
              let op =
                match op with
                | Typed_ast.Neg -> Neg
                | Typed_ast.BNeg -> BNeg
                | _ -> invalid source
              in
              integer_result source int_ty (Uop (op, value))
          | Typed_ast.Bop (op, left, right, Typed_ast.TInt int_ty) ->
              let op =
                match op with
                | Typed_ast.Add -> Add
                | Sub -> Sub
                | Mul -> Mul
                | Div -> Div
                | Mod -> Mod
                | Pow -> Pow
                | Shl -> Shl
                | Lshr -> Lshr
                | Ashr -> Ashr
                | BAnd -> BAnd
                | BXor -> BXor
                | BOr -> BOr
                | _ -> invalid source
              in
              let left_source, right_source =
                match source.elt with
                | Bop (_, left, right) -> (left, right)
                | _ -> (source, source)
              in
              integer_result source int_ty
                (Bop (op, integer left_source left, integer right_source right))
          | _ -> invalid source
        and integer source expression =
          match integer_literal_value (fold source expression) with
          | Some value -> { source with elt = Int value }
          | None -> invalid source
        and integer_result source int_ty expression =
          let node = { source with elt = expression } in
          match eval_const_exp ~int_ty node with
          | Some value -> fst (type_integer_constant node value int_ty)
          | None -> invalid node
        in
        let typed =
          (gname, ty, Gpu.Initialized (fold init_node initial), gconst)
        in
        Hashtbl.add complete gname typed;
        context := add_global !context gname (ty, gconst);
        typed
  in
  let globals = List.map (resolve []) declarations in
  (!context, globals)

let create_generic_ctxt nominals tc fns pns =
  let seen = Hashtbl.create (List.length fns) in
  let rec validate_ty node = function
    | TTuple ts ->
        Ast.validate_tuple_arity type_error node ts;
        List.iter (validate_ty node) ts
    | TUnique t | TBorrow (_, t) -> validate_ty node t
    | TParam _ -> ()
    | TRef (RGeneric (name, args)) ->
        ignore (Nominal_generics.template nominals name args);
        List.iter (validate_ty node) args
    | TRef (RArray (ty, sz)) ->
        validate_array_length node sz;
        validate_ty node ty
    | TRef (RFun (args, ret)) ->
        List.iter (validate_ty node) args;
        validate_ret node ret
    | ty -> typecheck_ty node tc ty
  and validate_ret node = function
    | RetVoid -> ()
    | RetVal ty -> validate_ty node ty
  in
  let validate node params args ret annotations =
    Generics.validate_params node params args ret annotations;
    List.iter (fun (ty, _) -> validate_ty node ty) args;
    validate_ret node ret
  in
  List.iter
    (fun (fn : fdecl node) ->
      if Hashtbl.mem seen fn.elt.fname then
        type_error fn ("Function " ^ fn.elt.fname ^ " already defined.");
      Hashtbl.add seen fn.elt.fname fn;
      if fn.elt.type_params <> [] then (
        if fn.elt.fname = "main" then type_error fn "main cannot be generic.";
        validate fn fn.elt.type_params fn.elt.args fn.elt.frtyp
          fn.elt.annotations))
    fns;
  let seen_protos = Hashtbl.create (List.length pns) in
  List.iter
    (fun (pn : proto node) ->
      if pn.elt.type_params <> [] then (
        if Hashtbl.mem seen_protos pn.elt.fname then
          type_error pn "Duplicate generic prototype.";
        Hashtbl.add seen_protos pn.elt.fname ();
        validate pn pn.elt.type_params pn.elt.args pn.elt.frtyp
          pn.elt.annotations);
      match Hashtbl.find_opt seen pn.elt.fname with
      | Some fn when pn.elt.type_params <> [] || fn.elt.type_params <> [] ->
          if not (Generics.prototype_matches pn fn) then
            type_error pn
              ("Generic prototype does not match definition of " ^ pn.elt.fname
             ^ ".")
      | None when pn.elt.type_params <> [] ->
          type_error pn ("Undefined generic function " ^ pn.elt.fname ^ ".")
      | _ -> ())
    pns;
  let templates =
    List.filter_map
      (fun (fn : fdecl node) ->
        if fn.elt.type_params = [] then None else Some (fn.elt.fname, fn))
      fns
  in
  { tc with generics = Some (Generics.create nominals templates) }

let type_generic_instances tc =
  let state = Option.get tc.generics in
  let rec aux typed_funs =
    if Queue.is_empty state.pending then List.rev typed_funs
    else
      let instance = Queue.take state.pending in
      state.origins := instance.origins;
      let failure msg = raise (TypeError (with_origins instance.origins msg)) in
      let fn =
        try type_fn tc instance.fn with
        | TypeError msg -> failure msg
        | Generics.GenericError (loc, msg) | Generics.CannotInfer (loc, msg) ->
            failure (format_error loc msg)
      in
      state.origins := [];
      aux ({ fn with origins = instance.origins } :: typed_funs)
  in
  aux []

let type_concrete_program (nominals : Nominal_generics.t) ~gpu_functions
    ~refinements ~cuda_enabled
    ?(optimization_level = Util.Optimization_level.default) (prog : Ast.program)
    : Typed_ast.program =
  (* create global var ctxt *)
  (match Ast.program_imports prog with
  | import :: _ -> type_error import "Imports must be resolved before typing."
  | [] -> ());
  let fns, cns, pns, gds = Ast.partition_declarations prog in
  let fns = List.map Ast.bind_fdecl_params fns in
  let pns = List.map Ast.bind_proto_params pns in
  let class_names =
    create_class_name_ctxt
      {
        Tctxt.empty with
        gpu_functions;
        cuda_enabled;
        refinements = Some refinements;
      }
      cns
  in
  let interfaces = Ast.interface_declarations prog in
  let interface_ctxt = create_interface_ctxt class_names interfaces in
  Hashtbl.iter
    (fun _ (instance : Nominal_generics.instance) ->
      List.iter
        (typecheck_ty { elt = (); loc = instance.origin } interface_ctxt)
        instance.args)
    nominals.instances;
  let generic_ctxt = create_generic_ctxt nominals interface_ctxt fns pns in
  let fns =
    List.filter (fun (fn : fdecl node) -> fn.elt.type_params = []) fns
  in
  let pns =
    List.filter (fun (pn : proto node) -> pn.elt.type_params = []) pns
  in
  let class_headers = create_class_header_ctxt generic_ctxt cns in
  let class_headers = validate_implementations class_headers cns in
  Nominal_generics.check_constraints
    ~convert_ty:(fun node -> validate_and_convert_ty node class_headers)
    ~implements:(fun c i -> Tctxt.implements c i class_headers)
    nominals;
  let pns = reconcile_external_prototypes class_headers pns in
  let pc = create_proto_ctxt class_headers pns in
  let fc = create_fn_ctxt pc fns in
  check_undefined_protos fc;
  let fc, typed_globals = type_globals fc gds in
  (* Field defaults may call module functions too. Collect every function header
     before checking initializers, just as we do before checking function bodies. *)
  let fc, classes_with_fields = create_class_ctxt fc cns in
  (* Forward references may have had incomplete layouts when field headers
     were collected. Check every required edge against the final types. *)
  List.iter
    (fun ((cn : cdecl node), fields) ->
      List.iter2
        (fun node (field : Typed_ast.field) ->
          let rec check = function
            | Typed_ast.TUnique target ->
                check_unique_target fc node target;
                check target
            | TTuple ts -> List.iter check ts
            | TRef (RArray (element, _)) -> check element
            | _ -> ()
          in
          check field.ftyp)
        cn.elt.fields fields)
    classes_with_fields;
  (* Validate even unused aliases after field inference, when Unique
     targets can be checked against the complete class layout. *)
  let (Prog (_, declarations)) = prog in
  List.iter
    (fun item ->
      match item.elt.declaration with
      | TypeAlias alias -> (
          match alias.elt.target.elt with
          | AliasType ty ->
              typecheck_ty ~allow_unique:true ~allow_owned_elements:true
                alias.elt.target fc ty
          | AliasNot _ | AliasBinary _ -> assert false)
      | _ -> ())
    declarations;
  validate_impl_fields fc cns;
  let typed_classes =
    List.map
      (fun (class_node, fields) -> type_class fc fields class_node)
      classes_with_fields
  in
  let typed_protos =
    List.filter_map
      (fun pn ->
        match lookup_global_option pn.elt.fname fc with
        | Some _ -> None
        | None -> Some (type_proto fc pn))
      pns
  in
  let typed_funs = List.map (type_fn fc) fns in
  let instances = type_generic_instances fc in
  Prog
    ( optimization_level,
      typed_funs @ instances,
      typed_classes,
      typed_protos,
      typed_globals,
      List.map
        (fun (i : idecl node) ->
          Typed_ast.
            {
              iname = i.elt.iname;
              protos = List.map (type_proto fc) i.elt.protos;
              fields =
                (Option.get (lookup_interface_option i.elt.iname fc)).fields;
            })
        interfaces )

let type_program ?(cuda_enabled = false)
    ?(optimization_level = Util.Optimization_level.default) prog =
  let cuda_enabled = cuda_enabled || Ast.cuda_enabled prog in
  let functions, classes, prototypes, _ = Ast.partition_declarations prog in
  let reject fn = type_error fn "Pure functions are not yet supported." in
  let check_fn (fn : fdecl node) = if fn.elt.pure then reject fn in
  let check_proto (pn : proto node) = if pn.elt.pure then reject pn in
  List.iter check_fn functions;
  List.iter check_proto prototypes;
  List.iter (fun (cn : cdecl node) -> List.iter check_fn cn.elt.methods) classes;
  List.iter
    (fun (i : idecl node) -> List.iter check_proto i.elt.protos)
    (Ast.interface_declarations prog);
  let gpu_functions = validate_gpu_annotations prog in
  let prog, aliases, signatures = Type_aliases.expand prog in
  let functions, classes, prototypes, _ = Ast.partition_declarations prog in
  let nominals =
    Nominal_generics.create classes (Ast.interface_declarations prog)
  in
  let validate_bounds () =
    List.iter
      (fun (fn : fdecl node) ->
        Nominal_generics.validate_param_bounds nominals fn.elt.type_params)
      functions;
    List.iter
      (fun (pn : proto node) ->
        Nominal_generics.validate_param_bounds nominals pn.elt.type_params)
      prototypes
  in
  let rec specialize () =
    let concrete = Nominal_generics.prepare nominals prog in
    (* A new nominal instance restarts typing. Only keep obligations from
       the successful pass, including those in concrete generic bodies. *)
    let refinements = { aliases; signatures; next_uid = 0; bodies = [] } in
    try
      let typed =
        type_concrete_program nominals ~gpu_functions ~cuda_enabled ~refinements
          ~optimization_level concrete
      in
      (typed, List.rev refinements.bodies)
    with Nominal_generics.New_instances -> specialize ()
  in
  try
    validate_bounds ();
    specialize ()
  with
  | TypeError message ->
      raise (TypeError (Nominal_generics.display_names nominals message))
  | Nominal_generics.Error (loc, message)
  | Generics.GenericError (loc, message)
  | Generics.CannotInfer (loc, message) ->
      raise
        (TypeError
           (Nominal_generics.display_names nominals (format_error loc message)))

let type_prog ?cuda_enabled
    ?(optimization_level = Util.Optimization_level.default) (prog : Ast.program)
    :
    (Typed_ast.program * Typed_ast.verification_body list, Core.Error.t) result
    =
  try Ok (type_program ?cuda_enabled ~optimization_level prog) with
  | Nominal_generics.Error (loc, msg)
  | Generics.GenericError (loc, msg)
  | Generics.CannotInfer (loc, msg) ->
      let err = Fmt.str "Type Error: %s" (format_error loc msg) in
      Error (Core.Error.of_string err)
  | TypeError msg ->
      let err = Fmt.str "Type Error: %s" msg in
      Error (Core.Error.of_string err)
  | exn ->
      let err =
        Fmt.str "Internal Typechecker Error: %s" (Printexc.to_string exn)
      in
      Error (Core.Error.of_string err)

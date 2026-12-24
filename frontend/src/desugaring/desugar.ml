open Desugar_util
open Desugar_stmt
open Desugar_class
open Desugared_ast
open Desugar_lambdas

(* open Pprint_desugared_ast *)

(* open Desugar_lambdas *)
open Conversions
module Typed = Typing.Typed_ast
module Gpu = Util.Gpu

let desugar_proto (pn : Typed.proto) : proto =
  {
    annotations = List.map desugar_annotation pn.annotations;
    frtyp = convert_ret_ty pn.frtyp;
    fname = pn.fname;
    args = List.map (fun t -> convert_ty t) pn.args;
  }

let desugar_fn (fn : Typed.fdecl) : fdecl =
  let body = desugar_block fn.body in
  let annotations = List.map desugar_annotation fn.annotations in
  let annotations =
    match fn.execution_space with
    | Gpu.Host -> annotations
    | Device _ -> "device" :: annotations
    | Global _ -> "global" :: annotations
  in
  {
    annotations;
    frtyp = convert_ret_ty fn.frtyp;
    fname = fn.fname;
    args = List.map (fun (t, i) -> (convert_ty t, i)) fn.args;
    body;
    inline = fn.inline;
  }

let lower_interface (i : Typed.idecl) : idecl =
  {
    iname = i.iname;
    protos = List.map desugar_proto i.protos;
    fields =
      List.map
        (fun (f : Typed.ifield) ->
          {
            fieldName = f.fieldName;
            ftyp = convert_ty f.ftyp;
            fconst = f.fconst;
          })
        i.fields;
  }

let impl_symbol cname (p : proto) =
  mangle_name ~enclosing_class:cname p.fname
    (TRef (RClass cname) :: p.args)
    p.frtyp

let impls_for_class interfaces (c : Typed.cdecl) =
  let impl_for_interface name =
    let interface = List.find (fun (i : idecl) -> i.iname = name) interfaces in
    { iname = name; methods = List.map (impl_symbol c.cname) interface.protos }
  in
  List.map impl_for_interface c.impls

let lower_interface_signature structs (p : proto) =
  let args, arg_structs = transform_tys p.args structs in
  let structs = add_cdecls arg_structs structs in
  let frtyp, ret_structs = transform_ret_ty p.frtyp structs in
  (add_cdecls ret_structs structs, { p with args; frtyp })

let desugar_global declaration =
  let prelude, declaration = desugar_vdecl declaration in
  if prelude <> [] then
    desugar_error "Global initializer requires runtime code.";
  declaration

(* Field defaults run when an object is constructed. Use the same declaration
   lowering as locals so tuple elements containing closures get their runtime
   representation and any lifted functions, without evaluating defaults early. *)
let lower_class_fields structs classes =
  List.fold_left
    (fun (structs, functions) (c : cdecl) ->
      let (structs, functions), fields =
        List.fold_left_map
          (fun (structs, functions) (field : field) ->
            let name = gensym "field_default" in
            let structs, lifted, prelude =
              lift_lambda_from_block structs []
                (field.prelude
                @ [ local_decl (name, field.ftyp, Option.get field.init, true) ]
                )
            in
            let ty = fst (transform_ty field.ftyp structs) in
            ( (structs, functions @ lifted),
              { field with ftyp = ty; prelude; init = Some (Id (name, ty)) } ))
          (structs, functions) c.fields
      in
      let c = { c with fields } in
      ( List.map (fun old -> if old.cname = c.cname then c else old) structs,
        functions ))
    (structs, []) classes

let gpu_annotation_location (Typed.Prog (_, fns, _, _, _, _)) =
  List.find_map
    (fun (fn : Typed.fdecl) ->
      match fn.execution_space with
      | Gpu.Host -> None
      | Device loc | Global loc -> Some loc)
    fns

let is_shared_global (_, _, storage, _) =
  match storage with Gpu.Block_shared -> true | Initialized _ -> false

let has_gpu_declarations (Typed.Prog (_, _, _, _, globals, _) as prog) =
  Option.is_some (gpu_annotation_location prog)
  || List.exists is_shared_global globals

let has_host_main (Typed.Prog (_, fns, _, _, _, _)) =
  List.exists
    (fun (fn : Typed.fdecl) ->
      fn.fname = "main" && not (Gpu.is_device_code fn.execution_space))
    fns

let gpu_compilation_error gpu_backends prog =
  match gpu_backends with
  | Some _ -> None
  | None ->
      Option.map
        (fun loc ->
          Util.Range.string_of_range loc
          ^ ": GPU annotations require --cuda or --hip.")
        (gpu_annotation_location prog)

let desugar_program ?gpu_backends ?(host = false) (prog : Typed.program) :
    program =
  Option.iter desugar_error (gpu_compilation_error gpu_backends prog);
  let (Typed.Prog (optimization_level, fns, cns, pns, gds, interfaces)) =
    prog
  in
  let is_device (fn : Typed.fdecl) = Gpu.is_device_code fn.execution_space in
  let device_image = (not host) && has_gpu_declarations prog in
  let gds = List.filter (fun g -> is_shared_global g = device_image) gds in
  let fns, cns, pns, gds, interfaces =
    if host then
      (List.filter (fun fn -> not (is_device fn)) fns, cns, pns, gds, interfaces)
    else if device_image then (List.filter is_device fns, cns, [], gds, [])
    else (fns, cns, pns, gds, interfaces)
  in
  let desugared_fns = List.map desugar_fn fns in
  let desugared_protos = List.map desugar_proto pns in
  let interfaces = List.map lower_interface interfaces in
  let structs, field_functions, initial_fn_list =
    if device_image then (
      let class_defs = Hashtbl.create (List.length cns) in
      List.iter (fun (c : Typed.cdecl) -> Hashtbl.add class_defs c.cname c) cns;
      let layouts = Hashtbl.create 8 in
      let rec include_type = function
        | Typed.TRef (RClass name) when not (Hashtbl.mem layouts name) ->
            let c = Hashtbl.find class_defs name in
            Hashtbl.add layouts name (desugar_class_layout c);
            List.iter
              (fun (field : Typed.field) -> include_type field.ftyp)
              c.fields
        | Typed.TRef (RArray (element, _)) -> include_type element
        | _ -> ()
      in
      List.iter
        (fun (fn : Typed.fdecl) ->
          List.iter (fun (ty, _) -> include_type ty) fn.args)
        fns;
      let layouts =
        List.filter_map
          (fun (c : Typed.cdecl) -> Hashtbl.find_opt layouts c.cname)
          cns
      in
      (layouts, [], desugared_fns))
    else
      let lower_class (c : Typed.cdecl) =
        desugar_class ~impls:(impls_for_class interfaces c) c
      in
      let extracted_methods, structs = List.split (List.map lower_class cns) in
      let structs, field_functions = lower_class_fields structs structs in
      (structs, field_functions, List.flatten extracted_methods @ desugared_fns)
  in
  (* thread struct list and accumalte lifted functions while updating 
    fdecl body
    *)
  let final_cs, final_fns =
    List.fold_left
      (fun (acc_cs, acc_fs) f ->
        let next_cs, new_lifted_fs = lift_lambda_from_fdecl acc_cs f in
        (* next_cs: structs including any new env/lambda structs
           acc_fs @ new_lifted_fs: 
           collecting all generated code into one list
        *)
        (next_cs, acc_fs @ new_lifted_fs))
      (structs, field_functions) initial_fn_list
  in

  let final_cs, interfaces =
    List.fold_left_map
      (fun structs (i : idecl) ->
        let structs, protos =
          List.fold_left_map lower_interface_signature structs i.protos
        in
        let structs, fields =
          List.fold_left_map
            (fun structs (f : ifield) ->
              let ftyp, declarations = transform_ty f.ftyp structs in
              (add_cdecls declarations structs, { f with ftyp }))
            structs i.fields
        in
        (structs, { i with protos; fields }))
      final_cs interfaces
  in
  let final_cs, desugared_protos =
    List.fold_left_map
      (fun structs (p : proto) ->
        if List.mem "C" p.annotations then (structs, p)
        else lower_interface_signature structs p)
      final_cs desugared_protos
  in
  Prog
    ( optimization_level,
      final_fns,
      final_cs,
      desugared_protos,
      List.map desugar_global gds,
      interfaces )

let desugar_prog ?gpu_backends ?host (prog : Typed.program) :
    (program, Core.Error.t) result =
  try Ok (desugar_program ?gpu_backends ?host prog)
  with DesugarError msg ->
    let err = Fmt.str "Error: %s" msg in
    Error (Core.Error.of_string err)

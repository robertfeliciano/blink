open Typed_ast
module Printer = Pprint_typed_ast

type ctxt = (id * (ty * bool)) list (* id -> type and is_const *)
type method_header = id * ret_ty * (ty * id) list

type class_ctxt =
  (id * ((id * ty * bool * bool) list * method_header list)) list
(* class_ctxt : {
    cname  : id
    fields : id * field_type * is_const * is_init
    mthds  : method_header list
} list
 
*)

type interface_info = { fields : ifield list; methods : method_header list }

type refinements = {
  signatures : (id, signature) Hashtbl.t;
  aliases : (id, Ast.ty * refinement list) Hashtbl.t;
  mutable next_uid : int;
  mutable bodies : verification_body list;
}

type t = {
  pure_globals : ctxt;
  in_predicate : bool;
  refinements : refinements option;
  verification : verification_block;
  calls : verification_block ref option;
  current_function : (id * signature) option;
  generics : Generics.t option;
  cuda_enabled : bool;
  execution_space : Util.Gpu.execution_space;
  gpu_functions : (id * Util.Gpu.execution_space) list;
  kernel_transfers : (id * Util.Gpu.buffer_transfer option list) list;
  locals : (id * local) list;
  globals : ctxt;
  shared_globals : id list;
  classes : class_ctxt;
  interfaces : (id * interface_info) list;
  implementations : (id * id list) list;
  protos : ctxt; (* id -> type and defined_yet *)
}

let empty =
  {
    pure_globals = [];
    in_predicate = false;
    refinements = None;
    verification = [];
    calls = None;
    current_function = None;
    generics = None;
    cuda_enabled = false;
    execution_space = Util.Gpu.Host;
    gpu_functions = [];
    kernel_transfers = [];
    locals = [];
    globals = [];
    shared_globals = [];
    classes = [];
    protos = [];
    interfaces = [];
    implementations = [];
  }

let show_tys tctxt =
  String.concat "\n"
    (List.map
       (fun (i, (t, is_const)) ->
         Printf.sprintf "%s: %s %s" i
           (if is_const then "cosnt" else "var")
           (Printer.show_ty t))
       tctxt)

let show_classes tc =
  "Classes:\n"
  ^ String.concat "\n"
      (List.map
         (fun (cname, (_fields, _mthds)) -> Printf.sprintf "%s" cname)
         tc.classes)

let show_tctxt tc =
  let locals = List.map (fun (id, local) -> (id, local.binding)) tc.locals in
  Printf.sprintf "Types:\n%s\n%s" (show_tys locals) (show_classes tc)

(* locals ------------------------------------------------------------------- *)
let fresh_uid (c : t) =
  match c.refinements with
  | None -> 0
  | Some state ->
      state.next_uid <- state.next_uid + 1;
      state.next_uid

let add_local ?refined (c : t) id binding =
  let uid = fresh_uid c in
  let local = { uid; name = id; binding; refined } in
  { c with locals = (id, local) :: c.locals }

let signature c name =
  Option.bind c.refinements (fun state ->
      Hashtbl.find_opt state.signatures name)

(* Expression typing returns a value, not a new context. Collect its call
   obligations separately so even unused results are checked at evaluation. *)
let collect_calls c f =
  let calls = ref [] in
  let result = f { c with calls = Some calls } in
  (result, List.rev !calls)

let record c step = { c with verification = step :: c.verification }
let scoped c source = { source; scope = c.locals }

let lookup_local_option id c =
  Option.map (fun local -> local.binding) (List.assoc_opt id c.locals)

(* globals ------------------------------------------------------------------ *)
let add_global (c : t) (id : id) (bnd : ty * bool) : t =
  { c with globals = (id, bnd) :: c.globals }

let add_shared_global c id bnd =
  { (add_global c id bnd) with shared_globals = id :: c.shared_globals }

let set_proto (c : t) (id : id) (bnd : ty * bool) : t =
  { c with protos = (id, bnd) :: List.remove_assoc id c.protos }

let lookup_global_option id c : (ty * bool) option = List.assoc_opt id c.globals
let lookup_proto_option id c : (ty * bool) option = List.assoc_opt id c.protos

let lookup_option id c : (ty * bool) option =
  match lookup_local_option id c with
  | None -> (
      match lookup_global_option id c with
      | None -> lookup_proto_option id c
      | Some x -> Some x)
  | Some x -> Some x

let add_class c id fields funs =
  { c with classes = (id, (fields, funs)) :: c.classes }

let set_class c id fields funs =
  { c with classes = (id, (fields, funs)) :: List.remove_assoc id c.classes }

let lookup_class_option id c = List.assoc_opt id c.classes

let lookup_field_option c_name f_name c =
  let rec lookup_field_aux f_name l =
    match l with
    | [] -> None
    | (field_name, ftyp, is_const, _) :: t ->
        if field_name = f_name then Some (ftyp, is_const)
        else lookup_field_aux f_name t
  in
  match lookup_class_option c_name c with
  | None -> None
  | Some (fields, _methods) -> lookup_field_aux f_name fields

let lookup_method_option c_name m_name c =
  let rec lookup_method_aux m_name l =
    match l with
    | [] -> None
    | (m, rtyp, args) :: t ->
        if m = m_name then Some (rtyp, args) else lookup_method_aux m_name t
  in
  match lookup_class_option c_name c with
  | None -> None
  | Some (_fields, methods) -> lookup_method_aux m_name methods

let lookup_interface_option id c = List.assoc_opt id c.interfaces

let implemented_interfaces c name =
  Option.value (List.assoc_opt name c.implementations) ~default:[]

let implements cname iname c = List.mem iname (implemented_interfaces c cname)

let lookup_interface_method_option iname mname c =
  match lookup_interface_option iname c with
  | None -> None
  | Some { methods; _ } ->
      List.find_opt
        (fun (_, (name, _, _)) -> name = mname)
        (List.mapi (fun slot method_ -> (slot, method_)) methods)

let lookup_interface_field_option iname fname c =
  match lookup_interface_option iname c with
  | None -> None
  | Some { fields; _ } ->
      List.find_opt
        (fun (_, (field : ifield)) -> field.fieldName = fname)
        (List.mapi (fun slot field -> (slot, field)) fields)

(* Locals and class fields keep precedence over generic top-level names. *)
let lookup_generic_option id c =
  match lookup_option id c with
  | Some _ -> None
  | None ->
      Option.bind c.generics (fun state -> List.assoc_opt id state.templates)

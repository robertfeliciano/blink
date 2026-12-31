open Typed_ast

(* Utility for indentation *)
let indent n = String.make (n * 2) ' '

(* Show functions for basic types *)

let show_sint = function
  | Ti8 -> "i8"
  | Ti16 -> "i16"
  | Ti32 -> "i32"
  | Ti64 -> "i64"
  | Ti128 -> "i128"

let show_uint = function
  | Tu8 -> "u8"
  | Tu16 -> "u16"
  | Tu32 -> "u32"
  | Tu64 -> "u64"
  | Tu128 -> "u128"

let show_float_ty = function Tf32 -> "f32" | Tf64 -> "f64"

let show_int_ty = function
  | TSigned s -> Printf.sprintf "%s" (show_sint s)
  | TUnsigned u -> Printf.sprintf "%s" (show_uint u)

(* Manual show for ref_ty *)
let rec show_ref_ty = function
  | RString -> "string"
  | RArray (t, sz) -> Printf.sprintf "%s_x_%d" (show_ty t) sz
  | RClass cn -> Printf.sprintf "%s" cn
  | RInterface name -> "interface " ^ name
  | RFun (tys, r) -> (
      String.concat "_" (List.map show_ty tys)
      ^
      match r with
      | RetVoid -> "__void"
      | RetVal t -> Printf.sprintf "__%s" (show_ty t))

and show_ret_ty = function
  | RetVoid -> "RetVoid"
  | RetVal t -> Printf.sprintf "%s" (show_ty t)

and show_ty = function
  | TBorrow (k, t) -> Ast.borrow_prefix k ^ show_ty t
  | TUnique t -> "Unique<" ^ show_ty t ^ ">"
  | TTuple ts -> "(" ^ String.concat ", " (List.map show_ty ts) ^ ")"
  | TBool -> "TBool"
  | TInt it -> Printf.sprintf "%s" (show_int_ty it)
  | TFloat ft -> Printf.sprintf "%s" (show_float_ty ft)
  | TRef rt -> Printf.sprintf "%s" (show_ref_ty rt)

(* Unary and binary operators *)
let show_unop = function Neg -> "Neg" | Not -> "Not" | BNeg -> "~"

let show_binop = function
  | Add -> "Add"
  | Sub -> "Sub"
  | Mul -> "Mul"
  | Div -> "Div"
  | At -> "At"
  | Mod -> "Mod"
  | Pow -> "Pow"
  | Shl -> "<<"
  | Lshr -> ">>"
  | Ashr -> ">>>"
  | Eqeq -> "Eqeq"
  | Neq -> "Neq"
  | Lt -> "Lt"
  | Lte -> "Lte"
  | Gt -> "Gt"
  | Gte -> "Gte"
  | And -> "And"
  | Or -> "Or"
  | Xor -> "Xor"
  | BXor -> "^"
  | BAnd -> "&"
  | BOr -> "|"

let show_aop = function
  | Eq -> "Eq"
  | PluEq -> "PluEq"
  | MinEq -> "MinEq"
  | TimEq -> "TimEq"
  | DivEq -> "DivEq"
  | AtEq -> "AtEq"
  | PowEq -> "PowEq"
  | ModEq -> "ModEq"
  | ShlEq -> "ShlEq"
  | LShrEq -> "LShrEq"
  | AShrEq -> "AShrEq"
  | BXorEq -> "BXorEq"
  | BAndEq -> "BAndEq"
  | BOrEq -> "BOrEq"

(* Expressions *)
let rec show_exp ?(lvl = 0) = function
  | Tuple (es, ty) ->
      "Tuple("
      ^ String.concat ", " (List.map (show_exp ~lvl) es)
      ^ ": " ^ show_ty ty ^ ")"
  | TupleProj (e, i, ty) ->
      Printf.sprintf "TupleProj(%s, %d, %s)" (show_exp e) i (show_ty ty)
  | Bool b -> Printf.sprintf "Bool(%b)" b
  | Int (i, ity) ->
      Printf.sprintf "Int(%s, %s)" (Z.to_string i) (show_int_ty ity)
  | Char c -> Printf.sprintf "Char(%C)" c
  | Float (f, fty) -> Printf.sprintf "Float(%f, %s)" f (show_float_ty fty)
  | Null t -> Printf.sprintf "Null(%s)" (show_ref_ty t)
  | Str s -> Printf.sprintf "Str(%S)" s
  | OwnerRead (name, _, _) -> name
  | Borrow (k, value, _) -> Ast.borrow_prefix k ^ show_exp value
  | Move (value, _) -> "move " ^ show_exp value
  | Id (id, t) -> Printf.sprintf "Id(%s, %s)" id (show_ty t)
  | Gpu_builtin builtin ->
      Printf.sprintf "Gpu_builtin(%s, %s)"
        (Util.Gpu.builtin_name builtin)
        (show_ty (gpu_builtin_type builtin))
  | Call (fn, args, arg_types, ty, _) ->
      let args_s =
        String.concat ";\n" (show_call_args ~lvl:(lvl + 2) args arg_types)
      in
      Printf.sprintf "Call(\n%sfn=%s;\n%sargs=[\n%s\n%s];\n%sret_ty=%s)"
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) fn)
        (indent (lvl + 1))
        args_s
        (indent (lvl + 1))
        (indent (lvl + 1))
        (show_ty ty)
  | Bop (op, lhs, rhs, ty) ->
      Printf.sprintf "Bop(%s,\n%s%s,\n%s%s,\n%s%s)" (show_binop op)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) lhs)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) rhs)
        (indent (lvl + 1))
        (show_ty ty)
  | Uop (op, e, ty) ->
      Printf.sprintf "Uop(%s, %s, %s)" (show_unop op)
        (show_exp ~lvl:(lvl + 1) e)
        (show_ty ty)
  | Index (arr, idx, ty, ity) ->
      Printf.sprintf "Index(%s, %s, %s, arr of %s)"
        (show_exp ~lvl:(lvl + 1) arr)
        (show_exp ~lvl:(lvl + 1) idx)
        (show_ty ty) (show_ty ity)
  | Array (elems, ty, on_heap) ->
      let elems_s =
        String.concat ", " (List.map (fun e -> show_exp ~lvl:(lvl + 1) e) elems)
      in
      Printf.sprintf "Array([%s], %s, on_heap=%b)" elems_s (show_ty ty) on_heap
  | Cast (e, t) ->
      Printf.sprintf "Cast(%s, %s)" (show_exp ~lvl:(lvl + 1) e) (show_ty t)
  | Proj (e, i, cname, t) ->
      Printf.sprintf "Proj(%s : %s, %s : %s)"
        (show_exp ~lvl:(lvl + 1) e)
        cname i (show_ty t)
  | ObjInit (cn, fields) ->
      let fs =
        String.concat ";\n"
          (List.map
             (fun (f, e) ->
               Printf.sprintf "%s%s=%s"
                 (indent (lvl + 1))
                 f
                 (show_exp ~lvl:(lvl + 2) e))
             fields)
      in
      Printf.sprintf "ObjInit(%s, [\n%s\n%s])" cn fs (indent lvl)
  | Lambda (scope, args, ret_ty, body) ->
      let scope_s = String.concat "; " (List.map show_exp scope) in
      let args_s =
        String.concat "; "
          (List.map
             (fun (id, ty) -> Printf.sprintf "(%s : %s)" id (show_ty ty))
             args)
      in
      Printf.sprintf "Lambda(scope=[%s]; args=[%s]; ret=%s; body=[\n%s\n%s])"
        scope_s args_s (show_ret_ty ret_ty)
        (show_block ~lvl:(lvl + 1) body)
        (indent lvl)
  | InterfaceMethod (receiver, slot, ty) ->
      Printf.sprintf "InterfaceMethod(%s, %d, %s)" (show_exp receiver) slot
        (show_ty ty)
  | InterfaceProj (receiver, slot, ty) ->
      Printf.sprintf "InterfaceProj(%s, %d, %s)" (show_exp receiver) slot
        (show_ty ty)
  | InterfaceCast (receiver, cname, iname) ->
      "InterfaceCast(" ^ show_exp receiver ^ ", " ^ cname ^ ", " ^ iname ^ ")"
  | Conditional (cond, when_true, when_false, ty) ->
      Printf.sprintf "Conditional(%s, %s, %s, %s)"
        (show_exp ~lvl:(lvl + 1) cond)
        (show_exp ~lvl:(lvl + 1) when_true)
        (show_exp ~lvl:(lvl + 1) when_false)
        (show_ty ty)

(* Declarations *)
and show_vdecl ?(lvl = 0) (id, ty, storage, is_const) =
  let init =
    match storage with
    | Util.Gpu.Initialized e -> show_exp ~lvl:(lvl + 1) e
    | Block_shared -> "<block shared>"
  in
  Printf.sprintf "%sDecl{id=%s; ty=%s; const=%b;\n%sinit=%s}" (indent lvl) id
    (show_ty ty) is_const
    (indent (lvl + 1))
    init

(* Statements *)
and show_stmt ?(lvl = 0) = function
  | Assn (lhs, op, rhs, t) ->
      Printf.sprintf "%sAssn(\n%s%s,\n%s%s,\n%s%s,\n%s%s)" (indent lvl)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) lhs)
        (indent (lvl + 1))
        (show_aop op)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) rhs)
        (indent (lvl + 1))
        (show_ty t)
  | Destructure vs -> String.concat "; " (List.map (show_vdecl ~lvl) vs)
  | Decl v -> show_vdecl ~lvl v
  | UniqueDecl v -> indent lvl ^ "Unique" ^ show_vdecl v
  | Drop es -> indent lvl ^ "Drop " ^ String.concat ", " (List.map show_exp es)
  | Ret eo ->
      let e_s =
        match eo with None -> "None" | Some e -> show_exp ~lvl:(lvl + 1) e
      in
      Printf.sprintf "%sRet(%s)" (indent lvl) e_s
  | SCall (fn, args, arg_types, t) ->
      let args_s =
        String.concat ";\n" (show_call_args ~lvl:(lvl + 2) args arg_types)
      in
      Printf.sprintf "%sSCall(%s, [\n%s\n%s])->%s" (indent lvl)
        (show_exp ~lvl:(lvl + 1) fn)
        args_s (indent lvl) (show_ret_ty t)
  | SLaunch { kernel; grid; block; arguments; argument_types; _ } ->
      let args =
        String.concat ";\n"
          (show_call_args ~lvl:(lvl + 2) arguments argument_types)
      in
      Printf.sprintf "%sSLaunch(%s, grid=%s, block=%s, [\n%s\n%s])" (indent lvl)
        kernel
        (show_launch_dimensions grid)
        (show_launch_dimensions block)
        args (indent lvl)
  | If (cond, tblock, eblock) ->
      Printf.sprintf "%sIf(\n%scond=%s,\n%sthen=[\n%s\n%s],\n%selse=[\n%s\n%s])"
        (indent lvl)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) cond)
        (indent (lvl + 1))
        (String.concat ";\n"
           (List.map (fun s -> show_stmt ~lvl:(lvl + 2) s) tblock))
        (indent (lvl + 1))
        (indent (lvl + 1))
        (String.concat ";\n"
           (List.map (fun s -> show_stmt ~lvl:(lvl + 2) s) eblock))
        (indent lvl)
  | ForEach (kind, id, iter, iter_ty, body) ->
      Printf.sprintf "%sForEach(%s%s in %s : %s [\n%s\n%s])" (indent lvl)
        (Ast.iterator_prefix kind) id
        (show_exp ~lvl:(lvl + 1) iter)
        (show_ty iter_ty)
        (String.concat ";\n"
           (List.map (fun s -> show_stmt ~lvl:(lvl + 2) s) body))
        (indent lvl)
  | For (id, start, stop, incl, step, step_ty, body) ->
      Printf.sprintf "%sFor(%s = %s to %s incl=%b step=%s : %s [\n%s\n%s])"
        (indent lvl) id
        (show_exp ~lvl:(lvl + 1) start)
        (show_exp ~lvl:(lvl + 1) stop)
        incl
        (show_exp ~lvl:(lvl + 1) step)
        (show_ty step_ty)
        (String.concat ";\n"
           (List.map (fun s -> show_stmt ~lvl:(lvl + 2) s) body))
        (indent lvl)
  | While (cond, body) ->
      Printf.sprintf "%sWhile(%s) [\n%s\n%s]" (indent lvl)
        (show_exp ~lvl:(lvl + 1) cond)
        (String.concat ";\n"
           (List.map (fun s -> show_stmt ~lvl:(lvl + 2) s) body))
        (indent lvl)
  | Break -> Printf.sprintf "%sBreak" (indent lvl)
  | Continue -> Printf.sprintf "%sContinue" (indent lvl)
  | Free es ->
      Printf.sprintf "%sFree %s" (indent lvl)
        (String.concat ", " (List.map show_exp es))

and show_block ?(lvl = 0) b =
  String.concat ";\n" (List.map (fun s -> show_stmt ~lvl s) b)

and show_launch_dimensions { input; axes = x, y, z } =
  let show_axis = function
    | Default_axis -> "1"
    | Fixed_axis size -> Z.to_string size
    | Checked_axis (ty, _) -> "checked " ^ show_int_ty ty
  in
  Printf.sprintf "%s -> (%s, %s, %s)" (show_exp input) (show_axis x)
    (show_axis y) (show_axis z)

and show_call_args ~lvl args arg_types =
  match (args, arg_types) with
  | [], [] -> []
  | arg :: args, arg_ty :: arg_types ->
      Printf.sprintf "%s%s : %s" (indent lvl) (show_exp ~lvl arg)
        (show_ty arg_ty)
      :: show_call_args ~lvl args arg_types
  | arg :: args, [] ->
      Printf.sprintf "%s%s : <missing type>" (indent lvl) (show_exp ~lvl arg)
      :: show_call_args ~lvl args []
  | [], arg_ty :: arg_types ->
      Printf.sprintf "%s<missing argument> : %s" (indent lvl) (show_ty arg_ty)
      :: show_call_args ~lvl [] arg_types

(* Function, class, and program printers *)

let show_annotation ?(lvl = 0) annotation =
  indent lvl
  ^
  match annotation with
  | i, Some es ->
      "@" ^ i ^ "(" ^ String.concat ", " (List.map (show_exp ~lvl) es) ^ ")"
  | i, None -> "@" ^ i

let show_proto ?(lvl = 0) { annotations; frtyp; fname; args } =
  let args_s =
    String.concat "; "
      (List.map (fun ty -> Printf.sprintf "%s" (show_ty ty)) args)
  in
  let anno_s =
    String.concat "\n" (List.map (show_annotation ~lvl:(lvl + 1)) annotations)
  in
  Printf.sprintf "%s[\n%s\n%s]proto{name=%s; ret=%s; args=[%s]}" (indent lvl)
    anno_s (indent lvl) fname (show_ret_ty frtyp) args_s

let show_fdecl ?(lvl = 0)
    { annotations; execution_space; frtyp; fname; args; body; inline; pure; _ }
    =
  let args_s =
    String.concat "; "
      (List.map
         (fun (ty, id) -> Printf.sprintf "(%s, %s)" (show_ty ty) id)
         args)
  in
  let annotations =
    match execution_space with
    | Util.Gpu.Host -> annotations
    | Util.Gpu.Device _ -> ("device", None) :: annotations
    | Util.Gpu.Global _ -> ("global", None) :: annotations
  in
  let anno_s =
    String.concat "\n" (List.map (show_annotation ~lvl:(lvl + 1)) annotations)
  in
  Printf.sprintf
    "%s[\n%s\n%s]fdecl{name=%s; inline=%b; ret=%s; args=[%s]; body=[\n%s\n%s]}"
    (indent lvl) anno_s (indent lvl)
    ((if pure then "pure " else "") ^ fname)
    inline (show_ret_ty frtyp) args_s
    (show_block ~lvl:(lvl + 1) body)
    (indent lvl)

let show_field ?(lvl = 0) { fieldName; ftyp; init } =
  Printf.sprintf "%s%s: %s = %s" (indent lvl) fieldName (show_ty ftyp)
    (show_exp ~lvl:(lvl + 1) init)

let show_cdecl ?(lvl = 0) { annotations; cname; impls; fields; methods } =
  let fields_s =
    String.concat ";\n" (List.map (show_field ~lvl:(lvl + 1)) fields)
  in
  let methods_s =
    String.concat ";\n" (List.map (show_fdecl ~lvl:(lvl + 1)) methods)
  in
  let anno_s =
    String.concat "\n" (List.map (show_annotation ~lvl:(lvl + 1)) annotations)
  in
  Printf.sprintf
    "%s[\n\
     %s\n\
     %s]cdecl{name=%s; impls=[%s];\n\
     %sfields=[\n\
     %s\n\
     %s];\n\
     %smethods=[\n\
     %s\n\
     %s];}"
    (indent lvl) anno_s (indent lvl) cname (String.concat ", " impls)
    (indent (lvl + 1))
    fields_s
    (indent (lvl + 1))
    (indent (lvl + 1))
    methods_s
    (indent (lvl + 1))

let show_typed_program
    (Prog (optimization_level, fns, cns, pns, gds, interfaces)) =
  let globals_s =
    String.concat "\n"
      (List.map
         (function
           | name, ty, Util.Gpu.Initialized init, const ->
               Printf.sprintf "global %s: %s = %s (const=%b)" name (show_ty ty)
                 (show_exp init) const
           | name, ty, Block_shared, _ ->
               Printf.sprintf "global shared %s: %s" name (show_ty ty))
         gds)
  in
  let cns_s = String.concat "\n" (List.map (show_cdecl ~lvl:1) cns) in
  let pn_s = String.concat "\n" (List.map (show_proto ~lvl:1) pns) in
  let fns_s = String.concat "\n" (List.map (show_fdecl ~lvl:1) fns) in
  let interfaces_s =
    String.concat "\n"
      (List.map
         (fun { iname; protos; fields } ->
           "interface " ^ iname ^ " {\n"
           ^ String.concat "\n"
               (List.map
                  (fun (f : ifield) ->
                    (if f.fconst then "const " else "let ")
                    ^ f.fieldName ^ ": " ^ show_ty f.ftyp)
                  fields
               @ List.map (show_proto ~lvl:1) protos)
           ^ "\n}")
         interfaces)
  in
  Printf.sprintf
    "Program{optimization=%s;\n\
     Globals{\n\
     %s\n\
     }\n\
     Interfaces{\n\
     %s\n\
     }\n\
     Classes{\n\
     %s\n\
     }\n\
     Prototypes{\n\
     %s\n\
     }\n\
     Functions{\n\
     %s\n\
     }}"
    (Util.Optimization_level.to_string optimization_level)
    globals_s interfaces_s cns_s pn_s fns_s

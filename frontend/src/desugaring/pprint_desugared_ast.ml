open Desugared_ast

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
  | RPtr t -> Printf.sprintf "%s ptr" (show_ty t)

and show_ret_ty = function
  | RetVoid -> "RetVoid"
  | RetVal t -> Printf.sprintf "%s" (show_ty t)

and show_ty = function
  | TTuple ts -> "(" ^ String.concat ", " (List.map show_ty ts) ^ ")"
  | TBool -> "TBool"
  | TInt it -> Printf.sprintf "%s" (show_int_ty it)
  | TFloat ft -> Printf.sprintf "%s" (show_float_ty ft)
  | TRef rt -> Printf.sprintf "%s" (show_ref_ty rt)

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

(* Expressions *)
let rec show_exp ?(lvl = 0) = function
  | Tuple (es, ty) ->
      "Tuple("
      ^ String.concat ", " (List.map (show_exp ~lvl) es)
      ^ ": " ^ show_ty ty ^ ")"
  | TupleProj (e, i, ty) ->
      Printf.sprintf "TupleProj(%s, %d, %s)" (show_exp e) i (show_ty ty)
  | Gpu_builtin (builtin, ty) ->
      Printf.sprintf "Gpu_builtin(%s, %s)"
        (Util.Gpu.builtin_name builtin)
        (show_ty ty)
  | Bool b -> Printf.sprintf "Bool(%b)" b
  | Int (i, ity) -> Printf.sprintf "Int(%s, %s)" i (show_int_ty ity)
  | Char c -> Printf.sprintf "Char(%C)" c
  | Float (f, fty) -> Printf.sprintf "Float(%f, %s)" f (show_float_ty fty)
  | Null t -> Printf.sprintf "Null(%s)" (show_ty t)
  | Str s -> Printf.sprintf "Str(%S)" s
  | Id (id, t) -> Printf.sprintf "Id(%s : %s)" id (show_ty t)
  | Call (fn, args, ty) ->
      let args_s =
        String.concat ", " (List.map (fun e -> show_exp ~lvl:(lvl + 1) e) args)
      in
      Printf.sprintf "Call(%s, [%s], %s)" fn args_s (show_ty ty)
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
  | Index (arr, idx, ty) ->
      Printf.sprintf "Index(%s, %s, %s)"
        (show_exp ~lvl:(lvl + 1) arr)
        (show_exp ~lvl:(lvl + 1) idx)
        (show_ty ty)
  | Array (elems, ty, on_heap) ->
      let elems_s =
        String.concat ", " (List.map (fun e -> show_exp ~lvl:(lvl + 1) e) elems)
      in
      Printf.sprintf "Array([%s], %s, on_heap=%b)" elems_s (show_ty ty) on_heap
  | Cast (e, t) ->
      Printf.sprintf "Cast(%s, %s)" (show_exp ~lvl:(lvl + 1) e) (show_ty t)
  | Proj (e, i, t) ->
      Printf.sprintf "Proj(%s, %s, %s)"
        (show_exp ~lvl:(lvl + 1) e)
        i (show_ty t)
  | Lambda (scope, args, ret, body) ->
      let scope_s =
        String.concat ", " (List.map (fun (i, t) -> i ^ ": " ^ show_ty t) scope)
      in
      let args_s =
        String.concat ", "
          (List.map
             (fun (id, ty) -> Printf.sprintf "(%s: %s)" id (show_ty ty))
             args)
      in
      Printf.sprintf "%s[%s](%s) -> %s {\n%s%s\n%s}" (indent lvl) scope_s args_s
        (show_ret_ty ret) (indent lvl)
        (show_block ~lvl:(lvl + 1) body)
        (indent lvl)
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
  | InterfaceCall (receiver, slot, args, ty) ->
      Printf.sprintf "InterfaceCall(%s, %d, [%s], %s)" (show_exp receiver) slot
        (String.concat ", " (List.map show_exp args))
        (show_ty ty)
  | InterfaceProj (receiver, slot, ty) ->
      Printf.sprintf "InterfaceProj(%s, %d, %s)" (show_exp receiver) slot
        (show_ty ty)
  | InterfaceCast (receiver, cname, iname) ->
      "InterfaceCast(" ^ show_exp receiver ^ ", " ^ cname ^ ", " ^ iname ^ ")"
  | Conditional (cond, (true_block, when_true), (false_block, when_false), ty)
    ->
      Printf.sprintf "Conditional(%s, ([%s], %s), ([%s], %s), %s)"
        (show_exp ~lvl:(lvl + 1) cond)
        (show_block ~lvl:(lvl + 1) true_block)
        (show_exp ~lvl:(lvl + 1) when_true)
        (show_block ~lvl:(lvl + 1) false_block)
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
  | Assn (lhs, rhs, t) ->
      Printf.sprintf "%sAssn(\n%s%s,\n%s%s,\n%s%s)" (indent lvl)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) lhs)
        (indent (lvl + 1))
        (show_exp ~lvl:(lvl + 1) rhs)
        (indent (lvl + 1))
        (show_ty t)
  | Decl v -> show_vdecl ~lvl v
  | Ret eo ->
      let e_s =
        match eo with None -> "None" | Some e -> show_exp ~lvl:(lvl + 1) e
      in
      Printf.sprintf "%sRet(%s)" (indent lvl) e_s
  | InterfaceSCall (receiver, slot, args, ret) ->
      Printf.sprintf "InterfaceSCall(%s, %d, [%s], %s)" (show_exp receiver) slot
        (String.concat ", " (List.map show_exp args))
        (show_ret_ty ret)
  | SCall (fn, args) ->
      let args_s =
        String.concat ", " (List.map (fun e -> show_exp ~lvl:(lvl + 1) e) args)
      in
      Printf.sprintf "%sSCall(%s, [%s])" (indent lvl) fn args_s
  | GpuLaunch (kernel, location, grid, block, arguments) ->
      let show_dimensions (input, axes) =
        let show_axis = function
          | Default_axis -> "1"
          | Fixed_axis size -> size
          | Checked_axis (ty, _) -> "checked " ^ show_int_ty ty
        in
        Printf.sprintf "%s [%s]" (show_exp input)
          (String.concat ", " (List.map show_axis axes))
      in
      let show_argument (value, ty, transfer) =
        let suffix =
          match transfer with
          | None -> ""
          | Some Util.Gpu.Upload -> " [in]"
          | Some Download -> " [out]"
          | Some Upload_and_download -> " [in, out]"
        in
        Printf.sprintf "%s : %s%s" (show_exp value) (show_ty ty) suffix
      in
      Printf.sprintf "%sGpuLaunch(%s, %s, grid=%s, block=%s, [%s])" (indent lvl)
        kernel location (show_dimensions grid) (show_dimensions block)
        (String.concat ", " (List.map show_argument arguments))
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

(* Function, class, and program printers *)

let show_annotation ?(lvl = 0) annotation = indent lvl ^ "@" ^ annotation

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

let show_fdecl ?(lvl = 0) { frtyp; fname; args; body; annotations; inline } =
  let args_s =
    String.concat "; "
      (List.map
         (fun (ty, id) -> Printf.sprintf "(%s, %s)" (show_ty ty) id)
         args)
  in
  let anno_s =
    String.concat "\n" (List.map (show_annotation ~lvl:(lvl + 1)) annotations)
  in
  Printf.sprintf
    "%s[\n%s\n%s]fdecl{name=%s; inline=%b; ret=%s; args=[%s]; body=[\n%s\n%s]}"
    (indent lvl) anno_s (indent lvl) fname inline (show_ret_ty frtyp) args_s
    (show_block ~lvl:(lvl + 1) body)
    (indent lvl)

let show_field ?(lvl = 0) { prelude; fieldName; ftyp; init } =
  let initial_value =
    match init with
    | Some value -> " = " ^ show_exp ~lvl:(lvl + 1) value
    | None -> ""
  in
  Printf.sprintf "%s\n%s%s: %s%s" (indent lvl) (show_block ~lvl prelude)
    fieldName (show_ty ftyp) initial_value

let show_impl ?(lvl = 0) { iname; methods } =
  indent lvl ^ iname ^ " [" ^ String.concat ", " methods ^ "]"

let show_cdecl ?(lvl = 0) { cname; fields; annotations; impls } =
  let fields_s =
    String.concat ";\n" (List.map (fun f -> show_field ~lvl:(lvl + 1) f) fields)
  in
  let anno_s =
    String.concat "\n" (List.map (show_annotation ~lvl:(lvl + 1)) annotations)
  in
  let impls_s =
    String.concat ";\n" (List.map (show_impl ~lvl:(lvl + 1)) impls)
  in
  Printf.sprintf
    "%s[\n%s\n%s]cdecl{name=%s; \n%sfields=[\n%s];\n%simpls=[\n%s];\n}"
    (indent (lvl + 1))
    anno_s
    (indent (lvl + 1))
    cname
    (indent (lvl + 1))
    fields_s
    (indent (lvl + 1))
    impls_s

let show_desugared_program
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

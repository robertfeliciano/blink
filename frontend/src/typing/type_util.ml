open Ast
module Printer = Pprint_typed_ast

exception TypeError of string

let temporary_id = ref 0

let fresh_temporary_id prefix =
  incr temporary_id;
  "%" ^ prefix ^ "_" ^ string_of_int !temporary_id

let make_error_underline c1 c2 =
  let start_col = max 1 c1 in
  let end_col = max (start_col + 1) c2 in
  let spaces = String.make (start_col - 1) ' ' in
  let carets = String.make (end_col - start_col) '^' in
  spaces ^ "\x1b[1;31m" ^ carets ^ "\x1b[0;0m"

let get_line filename lno =
  try
    let ic = open_in filename in
    let rec loop n =
      match input_line ic with
      | line when n = 1 -> line
      | _ -> loop (n - 1)
      | exception End_of_file -> Printf.sprintf "<line %d not found>" lno
    in
    let l = loop lno in
    close_in ic;
    l
  with Sys_error _ -> Printf.sprintf "<source unavailable: %s>" filename

let underline_range ~offset ~start_col ~end_col line_len =
  let s = match start_col with None -> 1 | Some c -> c in
  let e = match end_col with None -> line_len + 1 | Some c -> c in
  make_error_underline (s + offset) (e + offset)

let format_error (filename, (l1, c1), (l2, c2)) err =
  let line_indicator ln = Printf.sprintf "%4d | " ln in

  let get ln =
    let line = get_line filename ln in
    let indicator = line_indicator ln in
    let offset = String.length indicator in
    (indicator, line, offset)
  in

  let build ln =
    let indicator, line, offset = get ln in
    let underline =
      if l1 = l2 then
        underline_range ~offset ~start_col:(Some c1) ~end_col:(Some c2)
          (String.length line)
      else if ln = l1 then
        underline_range ~offset ~start_col:(Some c1) ~end_col:None
          (String.length line)
      else if ln = l2 then
        underline_range ~offset ~start_col:None ~end_col:(Some c2)
          (String.length line)
      else
        underline_range ~offset ~start_col:None ~end_col:None
          (String.length line)
    in
    indicator ^ line ^ "\n" ^ underline
  in

  let lines =
    let span = max 1 (l2 - l1 + 1) in
    if span <= 5 then List.init span (fun i -> build (l1 + i))
    else [ build l1; build (l1 + 1); "     | ..."; build (l2 - 1); build l2 ]
  in

  Printf.sprintf "Error at %s:%d:%d:\n%s\n%s" filename l1 c1
    (String.concat "\n" lines) err

let type_error (l : 'a node) err = raise (TypeError (format_error l.loc err))

let with_origins origins msg =
  match origins with
  | [] -> msg
  | _ ->
      let trace =
        List.map
          (fun (origin : Typed_ast.origin) ->
            "  " ^ origin.name ^ " requested at "
            ^ Util.Range.string_of_range origin.loc)
          origins
      in
      msg ^ "\nWhile specializing:\n" ^ String.concat "\n" trace

let type_failure err = raise (TypeError (Printf.sprintf "Error: %s" err))

let type_warning (l : 'a node) err =
  let _, (s, e), _ = l.loc in
  Printf.eprintf "[%d, %d] Warning: %s" s e err

let rec map2_exact f xs ys =
  match (xs, ys) with
  | [], [] -> Some []
  | x :: xs, y :: ys ->
      let mapped = f x y in
      Option.map (fun rest -> mapped :: rest) (map2_exact f xs ys)
  | _ -> None

let rec lists_equal_exact equal xs ys =
  match (xs, ys) with
  | [], [] -> true
  | x :: xs, y :: ys -> equal x y && lists_equal_exact equal xs ys
  | _ -> false

let check_body_return_completeness (node : 'a node) (ret_ty : Typed_ast.ret_ty)
    ~(does_ret : bool) ~(body_kind : string) : unit =
  match ret_ty with
  | Typed_ast.RetVoid -> ()
  | Typed_ast.RetVal _ when does_ret -> ()
  | Typed_ast.RetVal _ ->
      type_error node ("Missing return statement in " ^ body_kind ^ ".")

let resolved_class_name name =
  match Ast.unqualified_id name with
  | Some id -> id
  | None ->
      type_error name "Qualified class names must be resolved before typing."

let resolved_interface_name node =
  match node.elt with
  | TRef (RClass name) -> resolved_class_name name
  | _ -> type_error node "Expected a concrete interface implementation type."

let validate_array_length node size =
  Generic_types.validate_array_length type_error node size

let is_scalar = function
  | Typed_ast.(TBool | TInt _ | TFloat _) -> true
  | TRef _ | TTuple _ | TUnique _ | TBorrow _ -> false

(* A function signature can mention owners without the function value
   owning them. Only stored tuple and array elements propagate ownership. *)
let rec contains_owner = function
  | Typed_ast.TUnique _ -> true
  | TTuple ts -> List.exists contains_owner ts
  | TRef (RArray (element, _)) -> contains_owner element
  | _ -> false

let is_borrow = function Typed_ast.TBorrow _ -> true | _ -> false
let tracked_binding ty = contains_owner ty || is_borrow ty

let stack_owner = function
  | Typed_ast.TRef (RArray (element, _)) -> contains_owner element
  | _ -> false

let check_array_element node = function
  | Typed_ast.TUnique (TRef (RArray _)) ->
      type_error node "Arrays of independently owned arrays are unsupported."
  | ty when stack_owner ty ->
      type_error node "An array of owners must stay in a local binding."
  | _ -> ()

let has_owned_fields fields =
  List.exists (fun (_, ty, _, _) -> contains_owner ty) fields

let check_unique_target tc node = function
  | Typed_ast.TRef (RArray (element, _)) ->
      if not (is_scalar element || contains_owner element) then
        type_error node "Unique arrays require scalar elements or owners."
  | Typed_ast.TRef (RClass name) -> (
      match Tctxt.lookup_class_option name tc with
      | None -> type_error node "Unique requires a concrete class."
      | Some (fields, _) ->
          List.iter
            (fun (field, ty, _, _) ->
              if not (is_scalar ty || contains_owner ty) then
                type_error node
                  ("Unique objects require scalar or owned fields. " ^ name
                 ^ "." ^ field ^ " is neither."))
            fields)
  | _ ->
      type_error node "Unique requires a concrete class or a fixed-size array."

let check_borrow_target tc node = function
  | Typed_ast.TRef (RClass name)
    when Option.is_some (Tctxt.lookup_class_option name tc) ->
      ()
  | TRef (RArray (TUnique (TRef (RClass _)), _)) -> ()
  | TRef (RArray (element, _)) ->
      if not (is_scalar element) then
        type_error node
          "Array borrows require scalar elements or uniquely owned class \
           instances."
  | _ ->
      type_error node
        "A borrow requires a concrete class or a fixed-size array."

let rec typecheck_ty ?(allow_unique = false) ?(allow_owned_elements = false)
    (l : 'a Ast.node) (tc : Tctxt.t) (t : Ast.ty) : unit =
  match t with
  | TBorrow _ ->
      type_error l "Borrow types are only allowed on function parameters."
  | TUnique inner ->
      if not allow_unique then
        type_error l
          "Unique is only supported on host locals, required class fields, \
           parameters and returns.";
      (* A unique array provides its own storage regardless of where the
         handle lives. Only a direct local may use stack storage. *)
      typecheck_ty ~allow_unique:true ~allow_owned_elements:true l tc inner;
      check_unique_target tc l (Conversions.convert_ty inner)
  | TParam name ->
      type_error name ("Unresolved type parameter " ^ name.elt ^ ".")
  | TTuple ts ->
      Ast.validate_tuple_arity type_error l ts;
      List.iter (typecheck_ty ~allow_unique l tc) ts
  | TInt _ | TFloat _ | TBool -> ()
  | TRef r -> typecheck_rty ~allow_unique ~allow_owned_elements l tc r

and typecheck_rty ~allow_unique ~allow_owned_elements (l : 'a Ast.node)
    (tc : Tctxt.t) (r : Ast.ref_ty) : unit =
  match r with
  | RString -> ()
  | RArray (element, size) ->
      validate_array_length l size;
      typecheck_ty ~allow_unique l tc element;
      let element = Conversions.convert_ty element in
      if contains_owner element && not allow_owned_elements then
        type_error l
          "Stack arrays of owners are local-only. Use a unique heap array here.";
      check_array_element l element
  | RClass c ->
      if
        None = Tctxt.lookup_class_option (resolved_class_name c) tc
        && None = Tctxt.lookup_interface_option (resolved_class_name c) tc
      then type_error c "class undefined"
  | RFun (tl, rt) ->
      List.iter (typecheck_parameter l tc) tl;
      typecheck_ret_ty l tc rt
  | RGeneric _ -> type_error l "Generic class types are not supported."

and typecheck_parameter node tc = function
  | TBorrow (_, target) ->
      (* The array stays with its caller, including when its storage is local. *)
      typecheck_ty ~allow_unique:true ~allow_owned_elements:true node tc target;
      check_borrow_target tc node (Conversions.convert_ty target)
  | ty -> typecheck_ty ~allow_unique:true node tc ty

and typecheck_ret_ty (l : 'a Ast.node) (tc : Tctxt.t) (rt : Ast.ret_ty) : unit =
  match rt with
  | RetVoid -> ()
  | RetVal t -> typecheck_ty ~allow_unique:true l tc t

let rec resolve_interface_ty tc = function
  | Typed_ast.TTuple ts ->
      Typed_ast.TTuple (List.map (resolve_interface_ty tc) ts)
  | Typed_ast.TRef (RClass name)
    when Option.is_some (Tctxt.lookup_interface_option name tc) ->
      Typed_ast.TRef (RInterface name)
  | TRef (RArray (ty, size)) -> TRef (RArray (resolve_interface_ty tc ty, size))
  | TRef (RFun (args, ret)) ->
      TRef
        (RFun
           ( List.map (resolve_interface_ty tc) args,
             resolve_interface_ret_ty tc ret ))
  | ty -> ty

and resolve_interface_ret_ty tc = function
  | Typed_ast.RetVoid -> Typed_ast.RetVoid
  | RetVal ty -> RetVal (resolve_interface_ty tc ty)

let normalize_nominal_ty (tc : Tctxt.t) ty =
  match tc.generics with
  | None -> ty
  | Some state ->
      let nominals = state.nominals in
      let count = Hashtbl.length nominals.instances in
      let ty = Nominal_generics.normalize nominals ty in
      if Hashtbl.length nominals.instances <> count then (
        Nominal_generics.drain nominals;
        raise Nominal_generics.New_instances);
      ty

let validate_and_convert_ty ?(allow_unique = false)
    ?(allow_owned_elements = false) (node : 'a Ast.node) (tc : Tctxt.t)
    (ty : Ast.ty) : Typed_ast.ty =
  let ty = normalize_nominal_ty tc ty in
  typecheck_ty ~allow_unique ~allow_owned_elements node tc ty;
  resolve_interface_ty tc (Conversions.convert_ty ty)

let validate_and_convert_ret_ty ?(allow_unique = false) (node : 'a Ast.node)
    (tc : Tctxt.t) (ret_ty : Ast.ret_ty) : Typed_ast.ret_ty =
  match ret_ty with
  | RetVoid -> Typed_ast.RetVoid
  | RetVal ty ->
      Typed_ast.RetVal (validate_and_convert_ty ~allow_unique node tc ty)

let parameter_ty node tc ty =
  let ty = normalize_nominal_ty tc ty in
  typecheck_parameter node tc ty;
  resolve_interface_ty tc (Conversions.convert_ty ty)

let validate_and_convert_signature (node : 'a Ast.node) (tc : Tctxt.t)
    (args : (Ast.ty * id) list) (ret_ty : Ast.ret_ty) :
    (Typed_ast.ty * id) list * Typed_ast.ret_ty =
  let typed_args =
    List.map (fun (ty, id) -> (parameter_ty node tc ty, id)) args
  in
  (typed_args, validate_and_convert_ret_ty ~allow_unique:true node tc ret_ty)

let validate_and_convert_function_ty node tc args ret_ty =
  let typed_args, typed_ret_ty =
    validate_and_convert_signature node tc args ret_ty
  in
  Typed_ast.TRef (RFun (List.map fst typed_args, typed_ret_ty))

let sint_width : Typed_ast.sint -> int = function
  | Ti8 -> 8
  | Ti16 -> 16
  | Ti32 -> 32
  | Ti64 -> 64
  | Ti128 -> 128

let uint_width : Typed_ast.uint -> int = function
  | Tu8 -> 8
  | Tu16 -> 16
  | Tu32 -> 32
  | Tu64 -> 64
  | Tu128 -> 128

let int_width : Typed_ast.int_ty -> int = function
  | TSigned s -> sint_width s
  | TUnsigned u -> uint_width u

let signed_of_width = function
  | 8 -> Some Typed_ast.Ti8
  | 16 -> Some Ti16
  | 32 -> Some Ti32
  | 64 -> Some Ti64
  | 128 -> Some Ti128
  | _ -> None

let unsigned_of_width = function
  | 8 -> Some Typed_ast.Tu8
  | 16 -> Some Tu16
  | 32 -> Some Tu32
  | 64 -> Some Tu64
  | 128 -> Some Tu128
  | _ -> None

let next_signed_width width =
  List.find_opt (fun candidate -> candidate > width) [ 8; 16; 32; 64; 128 ]

let widest_int (ity1 : Typed_ast.int_ty) (ity2 : Typed_ast.int_ty) (n : 'a node)
    : Typed_ast.int_ty =
  let invalid () = type_error n "Invalid integer type during promotion." in
  match (ity1, ity2) with
  | TSigned s1, TSigned s2 -> (
      match signed_of_width (max (sint_width s1) (sint_width s2)) with
      | Some s -> TSigned s
      | None -> invalid ())
  | TUnsigned u1, TUnsigned u2 -> (
      match unsigned_of_width (max (uint_width u1) (uint_width u2)) with
      | Some u -> TUnsigned u
      | None -> invalid ())
  | TSigned s, TUnsigned u | TUnsigned u, TSigned s -> (
      let signed_width = sint_width s in
      let unsigned_width = uint_width u in
      let target_width =
        if signed_width > unsigned_width then Some signed_width
        else next_signed_width unsigned_width
      in
      match Option.bind target_width signed_of_width with
      | Some target -> TSigned target
      | None ->
          type_error n
            ("Cannot safely promote mixed signed and unsigned integers with "
           ^ string_of_int signed_width ^ "-bit and "
            ^ string_of_int unsigned_width
            ^ "-bit widths."))

let widest_float (fty1 : Typed_ast.float_ty) (fty2 : Typed_ast.float_ty) :
    Typed_ast.float_ty =
  if fty1 = fty2 then fty1 else Tf64

let meet_number (n : 'a node) : Typed_ast.ty * Typed_ast.ty -> Typed_ast.ty =
  function
  | TInt i1, TInt i2 -> TInt (widest_int i1 i2 n)
  | TFloat Tf64, TInt _ | TInt _, TFloat Tf64 -> TFloat Tf64
  | TFloat Tf32, TInt i | TInt i, TFloat Tf32 ->
      (* f32 can represent every integer of up to 16 bits exactly. Wider integer
         operands promote the operation to f64 to avoid needless precision loss. *)
      if int_width i <= 16 then TFloat Tf32 else TFloat Tf64
  | TFloat f1, TFloat f2 -> TFloat (widest_float f1 f2)
  | _ -> type_error n "unreachable state: meeting non-numbers."

let is_number (t : Typed_ast.ty) : bool =
  match t with Typed_ast.TInt _ | Typed_ast.TFloat _ -> true | _ -> false

let is_float (t : Typed_ast.ty) : bool =
  match t with Typed_ast.TFloat _ -> true | _ -> false

let is_integer (t : Typed_ast.ty) : bool =
  match t with Typed_ast.TInt _ -> true | _ -> false

let rec equal_ty (t1 : Typed_ast.ty) (t2 : Typed_ast.ty) : bool =
  match (t1, t2) with
  | TBorrow (k, a), TBorrow (l, b) -> k = l && equal_ty a b
  | TUnique a, TUnique b -> equal_ty a b
  | TTuple ts, TTuple us -> lists_equal_exact equal_ty ts us
  | TBool, TBool -> true
  | TInt k1, TInt k2 -> k1 = k2
  | TFloat f1, TFloat f2 -> f1 = f2
  | TRef r1, TRef r2 -> equal_ref_ty r1 r2
  | _ -> false

and equal_ref_ty (r1 : Typed_ast.ref_ty) (r2 : Typed_ast.ref_ty) : bool =
  match (r1, r2) with
  | RString, RString -> true
  | RArray (t1, sz1), RArray (t2, sz2) -> sz1 = sz2 && equal_ty t1 t2
  | RFun (params1, ret1), RFun (params2, ret2) ->
      lists_equal_exact equal_ty params1 params2 && equal_ret_ty ret1 ret2
  | RClass c1, RClass c2 | RInterface c1, RInterface c2 -> String.equal c1 c2
  | _ -> false

and equal_ret_ty (r1 : Typed_ast.ret_ty) (r2 : Typed_ast.ret_ty) : bool =
  match (r1, r2) with
  | RetVoid, RetVoid -> true
  | RetVal rv1, RetVal rv2 -> equal_ty rv1 rv2
  | _ -> false

let rec subtype (tc : Tctxt.t) (t1 : Typed_ast.ty) (t2 : Typed_ast.ty) : bool =
  match (t1, t2) with
  | TBool, TBool
  | TInt _, TInt _
  | TFloat _, TFloat _
  | TInt _, TFloat _
  | TFloat _, TInt _ ->
      true
  | TTuple ts, TTuple us -> lists_equal_exact equal_ty ts us
  | TRef t1', TRef t2' -> subtype_ref tc t1' t2'
  | _ -> false

and subtype_ref (tc : Tctxt.t) (t1 : Typed_ast.ref_ty) (t2 : Typed_ast.ref_ty) :
    bool =
  match (t1, t2) with
  | RString, RString -> true
  | RClass left, RClass right | RInterface left, RInterface right ->
      left = right
  | RClass cname, RInterface iname -> Tctxt.implements cname iname tc
  | RArray (t1', sz1), RArray (t2', sz2) -> sz1 = sz2 && equal_ty t1' t2'
  | RFun (pty1, rty1), RFun (pty2, rty2) ->
      (* Function casts preserve the callable ABI and do not synthesize a wrapper
         to convert results, including concrete references to interfaces. *)
      lists_equal_exact equal_ty pty1 pty2 && equal_ret_ty rty1 rty2
  | _ -> false

and subtype_ret_ty (tc : Tctxt.t) (t1 : Typed_ast.ret_ty)
    (t2 : Typed_ast.ret_ty) : bool =
  match (t1, t2) with
  | RetVoid, RetVoid -> true
  | RetVal t1', RetVal t2' -> subtype tc t1' t2'
  | _ -> false

let integer_bounds : Typed_ast.int_ty -> Z.t * Z.t = function
  | TSigned signed_ty ->
      let limit = Z.shift_left Z.one (sint_width signed_ty - 1) in
      (Z.neg limit, Z.pred limit)
  | TUnsigned unsigned_ty ->
      (Z.zero, Z.pred (Z.shift_left Z.one (uint_width unsigned_ty)))

let fits_in_int_ty n t =
  let lower, upper = integer_bounds t in
  Z.leq lower n && Z.leq n upper

let infer_integer_ty (n : Z.t) (e : exp node) : Typed_ast.int_ty =
  let candidates : Typed_ast.int_ty list =
    [
      TSigned Ti32;
      TUnsigned Tu32;
      TSigned Ti64;
      TUnsigned Tu64;
      TSigned Ti128;
      TUnsigned Tu128;
    ]
  in
  match List.find_opt (fits_in_int_ty n) candidates with
  | Some int_ty -> int_ty
  | None -> type_error e ("integer literal `" ^ Z.to_string n ^ "` too large")

let max_finite_f32 = Int32.float_of_bits 0x7f7fffffl

let float_is_representable_in_ty (n : float) (t : Typed_ast.float_ty) : bool =
  if not (Float.is_finite n) then false
  else match t with Tf32 -> Float.abs n <= max_finite_f32 | Tf64 -> true

let int_is_exactly_representable_in_float_ty (n : Z.t) (t : Typed_ast.float_ty)
    : bool =
  let precision, max_bits =
    match t with Tf32 -> (24, 128) | Tf64 -> (53, 1024)
  in
  let bits = Z.numbits n in
  bits = 0
  || bits <= max_bits
     && (bits <= precision || Z.trailing_zeros n >= bits - precision)

let exact_nonnegative_int (node : 'a node) description value =
  if Z.sign value < 0 then type_error node (description ^ " cannot be negative")
  else if not (Z.fits_int value) then
    type_error node (description ^ " is too large for this target")
  else Z.to_int value

let char_value c = Z.of_int (Char.code c)

let integer_literal_value = function
  | Typed_ast.Int (value, _) -> Some value
  | Typed_ast.Char c -> Some (char_value c)
  | _ -> None

let rec integer_constant ?(lookup = fun _ -> None) = function
  | Typed_ast.Id (id, TInt _) -> lookup id
  | Typed_ast.Cast (value, TInt int_ty) ->
      Option.map
        (fun n ->
          match int_ty with
          | Typed_ast.TSigned ty -> Z.signed_extract n 0 (sint_width ty)
          | Typed_ast.TUnsigned ty -> Z.extract n 0 (uint_width ty))
        (integer_constant ~lookup value)
  | value -> integer_literal_value value

(* A typed operation supplies its width for bit-pattern operations. Untyped
   source expressions retain the existing arbitrary-precision rules. *)
let rec eval_const_exp ?int_ty (e : exp node) : Z.t option =
  match e.elt with
  | Int i -> Some i
  | Char c -> Some (char_value c)
  | Bop (Add, e1, e2) -> eval_const_binop e1 e2 Z.add
  | Bop (Sub, e1, e2) -> eval_const_binop e1 e2 Z.sub
  | Bop (Mul, e1, e2) -> eval_const_binop e1 e2 Z.mul
  | Bop (Div, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          if Z.equal v2 Z.zero then
            type_error e2 "Division by zero in constant expression."
          else Z.div v1 v2)
  | Bop (Mod, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          if Z.equal v2 Z.zero then
            type_error e2 "Modulo by zero in constant expression."
          else Z.rem v1 v2)
  | Bop (Pow, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          Z.pow v1 (exact_nonnegative_int e2 "Exponent" v2))
  | Bop (Shl, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          Z.shift_left v1 (exact_nonnegative_int e2 "Shift amount" v2))
  | Bop (Lshr, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          let shift = exact_nonnegative_int e2 "Shift amount" v2 in
          match int_ty with
          | Some ty -> Z.shift_right (Z.extract v1 0 (int_width ty)) shift
          | None -> Z.shift_right_trunc v1 shift)
  | Bop (Ashr, e1, e2) ->
      eval_const_binop e1 e2 (fun v1 v2 ->
          Z.shift_right v1 (exact_nonnegative_int e2 "Shift amount" v2))
  | Uop (Neg, e1) -> (
      match eval_const_exp e1 with
      | Some v1 -> Some Z.(mul v1 (of_int (-1)))
      | _ -> None)
  | Bop (BAnd, e1, e2) -> eval_const_binop e1 e2 Z.logand
  | Bop (BXor, e1, e2) -> eval_const_binop e1 e2 Z.logxor
  | Bop (BOr, e1, e2) -> eval_const_binop e1 e2 Z.logor
  | Uop (BNeg, e1) -> (
      match eval_const_exp e1 with
      | Some v1 ->
          let value = Z.lognot v1 in
          Some
            (match int_ty with
            | Some (Typed_ast.TUnsigned _ as ty) ->
                Z.extract value 0 (int_width ty)
            | _ -> value)
      | _ -> None)
  | _ -> None

and eval_const_binop e1 e2 operator =
  match (eval_const_exp e1, eval_const_exp e2) with
  | Some v1, Some v2 -> Some (operator v1 v2)
  | _ -> None

let unexpected_ty expected e =
 fun received ->
  type_error e
    ("Expected type " ^ Printer.show_ty expected ^ ", received type " ^ received)

let check_expected_ty (expected : Typed_ast.ty option) (actual : Typed_ast.ty)
    (e : Ast.exp node) : unit =
  match expected with
  | Some t when not (equal_ty t actual) ->
      unexpected_ty t e (Printer.show_ty actual)
  | _ -> ()

let is_hardcoded = function Typed_ast.(Int _ | Float _) -> true | _ -> false

let default_of_ty = function
  | Typed_ast.(TInt _) -> Ok (TInt (TSigned Ti32))
  | Typed_ast.(TFloat _) -> Ok (TFloat Tf64)
  | _ -> Error (fun e -> type_error e "impossible state")

let default_step t enode =
  match t with
  | Typed_ast.(TInt int_ty) -> Typed_ast.Int (Z.of_int 1, int_ty)
  | Typed_ast.(TFloat float_ty) -> Typed_ast.Float (1.0, float_ty)
  | _ -> type_error enode "impossible state"

let is_const en =
  match en.elt with
  | Bool _ | Int _ | Char _ | Float _ | Str _ | Array _ | Tuple _
  | TypedLambda _ ->
      true
  | Id _ | Call _ | Launch _ | Bop _ | Uop _ | Index _ | Cast _ | Proj _
  | ObjInit _ | Unique _ | Move _ | Borrow _ | Null | Lambda _ | Conditional _
    ->
      false

open Ast
open Type_util
open Conversions
module Printer = Pprint_typed_ast
module Methods = Util.Constants.Methods
module Gpu = Util.Gpu

let matrix_symbol name =
  Modules.Module_symbols.encode ~owner:[ "std"; "matrix" ] ~name
  |> Result.get_ok

let matrix_class = matrix_symbol "Matrix"

let matrix_reader cid method_name =
  cid = matrix_class
  && (method_name = "dot" || method_name = "inverse" || method_name = "det")

let matrix_buffer = Typed_ast.TRef (RArray (TFloat Tf64, 0))

type typed_projection = {
  exp : Typed_ast.exp;
  ty : Typed_ast.ty;
  is_const : bool;
}

(*
I wish there was an easy way to separate this into two separate files for exp and stmts.
The mutual recursion introduced by lambda expressions has forced me to combine everything
into one file. 
*)

let var_exists stmt_n i tc =
  match Tctxt.lookup_local_option i tc with
  | Some _ -> type_error stmt_n ("Variable " ^ i ^ " already exists.")
  | None -> ()

let check_gpu_scalar node ty =
  if not (is_scalar ty) then
    type_error node "GPU functions support only scalar values."

let is_gpu_storage_scalar = function
  | Typed_ast.(
      ( TInt (TSigned Ti128 | TUnsigned Tu128)
      | TRef _ | TTuple _ | TUnique _ | TBorrow _ )) ->
      false
  | TBool | TInt _ | TFloat _ -> true

let gpu_buffer_kind = function
  | Typed_ast.TRef (RArray _) -> Some "array"
  | Typed_ast.TRef (RClass _) -> Some "class"
  | _ -> None

let check_gpu_value tc node ty =
  let seen = Hashtbl.create 8 in
  let rec check description = function
    | Typed_ast.TRef (RArray (element, _)) ->
        check (description ^ " array element") element
    | Typed_ast.TRef (RClass name) ->
        if not (Hashtbl.mem seen name) then (
          Hashtbl.add seen name ();
          let fields, _ = Option.get (Tctxt.lookup_class_option name tc) in
          List.iter
            (fun (field, ty, _, _) -> check ("GPU class field " ^ field) ty)
            fields)
    | ty ->
        if not (is_gpu_storage_scalar ty) then
          type_error node
            (description
           ^ " must be a boolean, an integer up to 64 bits, a float, a \
              fixed-size array, or a concrete class.")
  in
  match ty with
  | Typed_ast.TRef (RInterface _) ->
      type_error node
        "GPU parameters require concrete classes. Interface values are \
         host-only."
  | Typed_ast.TRef (RArray (element, _)) -> check "GPU array element" element
  | Typed_ast.TRef (RClass _) -> check "GPU class" ty
  | ty -> check_gpu_scalar node ty

let in_device_code (tc : Tctxt.t) = Gpu.is_device_code tc.execution_space

let lookup_gpu_variable tc name =
  match Gpu.variable name with
  | Some _ as builtin
    when Option.is_none (Tctxt.lookup_option name tc)
         && Option.is_none (Tctxt.lookup_generic_option name tc) ->
      builtin
  | _ -> None

let lookup_gpu_function (tc : Tctxt.t) enclosing_class name =
  match List.assoc_opt name tc.gpu_functions with
  | Some _ as space
    when Option.is_none (Tctxt.lookup_local_option name tc)
         && Option.is_none
              (Option.bind enclosing_class (fun cls ->
                   Tctxt.lookup_field_option cls name tc)) ->
      space
  | _ -> None

let direct_signature tc enclosing_class name =
  match Tctxt.signature tc name with
  | Some _ as spec
    when Option.is_none (Tctxt.lookup_local_option name tc)
         && Option.is_none
              (Option.bind enclosing_class (fun cls ->
                   Tctxt.lookup_field_option cls name tc)) ->
      spec
  | _ -> None

let reject_function_value tc enclosing_class name node =
  if Option.is_some (lookup_gpu_function tc enclosing_class name) then
    type_error node "GPU functions cannot be used as first-class values.";
  if Option.is_some (direct_signature tc enclosing_class name) then
    type_error node "Refined functions can only be called directly."

let require_gpu_context tc node name =
  if not (in_device_code tc) then
    type_error node
      (name ^ " is only available in @device and @global functions.")

let require_cuda_target (tc : Tctxt.t) node name =
  if not tc.cuda_enabled then
    type_error node (name ^ " requires 'enable cuda;'.")

let type_shared_storage tc (annotation : ty node) =
  require_cuda_target tc annotation "Shared storage";
  let ty = validate_and_convert_ty annotation tc annotation.elt in
  let fixed_binding =
    match ty with
    | Typed_ast.TRef (RArray (element, _)) when is_gpu_storage_scalar element ->
        true
    | ty when is_gpu_storage_scalar ty -> false
    | _ ->
        type_error annotation
          "Shared storage requires a supported scalar or a fixed-size array of \
           supported scalars."
  in
  (ty, fixed_binding)

let check_shared_global_access (tc : Tctxt.t) node name =
  if
    (not (in_device_code tc))
    && List.mem name tc.shared_globals
    && Option.is_none (Tctxt.lookup_local_option name tc)
  then require_gpu_context tc node "Shared storage"

let is_gpu_sync tc enclosing_class callee =
  match callee.elt with
  | Id name when name = Gpu.sync_name ->
      Option.is_none (Tctxt.lookup_option name tc)
      && Option.is_none (Tctxt.lookup_generic_option name tc)
      && Option.is_none
           (Option.bind enclosing_class (fun cls ->
                Tctxt.lookup_field_option cls name tc))
  | _ -> false

let type_gpu_builtin expected node builtin =
  let ty = Typed_ast.gpu_builtin_type builtin in
  check_expected_ty expected ty node;
  (Typed_ast.Gpu_builtin builtin, ty)

let type_integer_constant ?(description = "Constant expression result") node
    value int_ty =
  let ty = Typed_ast.TInt int_ty in
  if fits_in_int_ty value int_ty then (Typed_ast.Int (value, int_ty), ty)
  else
    type_error node
      (description ^ " " ^ Z.to_string value ^ " does not fit in "
     ^ Printer.show_ty ty ^ ".")

let validate_assignment_operator stmt_n op lhs_ty =
  let require_number () =
    if not (is_number lhs_ty) then
      type_error stmt_n
        ("Assignment operator " ^ show_aop op
       ^ " requires a numeric target, got " ^ Printer.show_ty lhs_ty ^ ".")
  in
  let require_integer () =
    if not (is_integer lhs_ty) then
      type_error stmt_n
        ("Assignment operator " ^ show_aop op
       ^ " requires an integer target, got " ^ Printer.show_ty lhs_ty ^ ".")
  in
  match op with
  | Eq -> ()
  | PluEq | MinEq | TimEq | DivEq -> require_number ()
  | PowEq ->
      if not (is_float lhs_ty) then
        type_error stmt_n
          ("Assignment operator " ^ show_aop op
         ^ " requires a floating-point target, got " ^ Printer.show_ty lhs_ty
         ^ ".")
  | ModEq | ShlEq | LShrEq | AShrEq | BXorEq | BAndEq | BOrEq ->
      require_integer ()
  | AtEq -> type_error stmt_n "Assignment operator AtEq is not supported."

let bind_parameter ?refined node tc name ty =
  (match (ty, Tctxt.lookup_local_option name tc) with
  | ty, Some (prior, _) when tracked_binding ty || tracked_binding prior ->
      type_error node ("Duplicate owner parameter " ^ name ^ ".")
  | _ -> ());
  Tctxt.add_local ?refined tc name (ty, is_borrow ty)

(* Keep the source range on each use of an owner for the ownership pass. *)
let typed_id loc name ty =
  if tracked_binding ty then Typed_ast.OwnerRead (name, ty, loc)
  else Typed_ast.Id (name, ty)

let owned_receiver = function
  | Typed_ast.OwnerRead _ -> true
  | Proj (_, _, _, ty) | TupleProj (_, _, ty) | Index (_, _, ty, _) ->
      contains_owner ty
  | _ -> false

let bind_iterator tc name ty =
  if
    Option.fold ~none:false
      ~some:(fun (ty, _) -> tracked_binding ty)
      (Tctxt.lookup_local_option name.elt tc)
  then
    type_error name
      ("Unique owner " ^ name.elt ^ " cannot be shadowed by an iterator.");
  Tctxt.add_local tc name.elt (ty, is_borrow ty)

let postcondition (tc : Tctxt.t) loc result =
  match tc.current_function with
  | Some (name, spec) when spec.contract.ensures <> [] ->
      Some (Typed_ast.Post (name, spec, { elt = result; loc }))
  | _ -> None

let rec type_stmt (enclosing_class : id option) (tc : Tctxt.t)
    (frtyp : Typed_ast.ret_ty) (stmt_n : stmt node) (in_loop : bool) :
    Tctxt.t * Typed_ast.stmt * bool =
  let { elt = stmt; loc = _ } = stmt_n in
  match stmt with
  | SLaunch launch ->
      let launch =
        type_launch tc { stmt_n with elt = () } launch enclosing_class
      in
      (tc, Typed_ast.SLaunch launch, false)
  | (Destructure _ | ForEach _ | Free _) when in_device_code tc ->
      type_error stmt_n "This statement is not supported in GPU functions."
  | Destructure (pattern, annotation, init, const) ->
      let te, ty =
        type_variable_initializer ~local:true stmt_n tc annotation (Some init)
          enclosing_class
      in
      let temporary = fresh_temporary_id "tuple" in
      let rec bind tc pattern value ty =
        match (pattern.elt, ty) with
        | PBind "_", _ ->
            (* Keep discarded owners until cleanup has been planned. *)
            if contains_owner ty then
              (tc, [ ("_", ty, Gpu.Initialized value, true) ])
            else (tc, [])
        | PBind name, _ ->
            var_exists pattern name tc;
            ( Tctxt.add_local tc name (ty, const),
              [ (name, ty, Gpu.Initialized value, const) ] )
        | PTuple patterns, Typed_ast.TTuple types ->
            Ast.validate_tuple_arity type_error pattern patterns;
            if List.length patterns <> List.length types then
              type_error pattern "Tuple destructuring arity mismatch.";
            List.fold_left2
              (fun (tc, declarations) (index, pattern) ty ->
                let tc, more =
                  bind tc pattern (Typed_ast.TupleProj (value, index, ty)) ty
                in
                (tc, declarations @ more))
              (tc, [])
              (List.mapi (fun i p -> (i, p)) patterns)
              types
        | PTuple _, _ ->
            type_error pattern "Tuple destructuring requires a tuple value."
      in
      let tc', declarations =
        bind tc pattern (Typed_ast.Id (temporary, ty)) ty
      in
      ( tc',
        Typed_ast.Destructure
          ((temporary, ty, Gpu.Initialized te, true) :: declarations),
        false )
  | Decl (Ordinary (i, annotation, init, const)) ->
      var_exists stmt_n i tc;
      let annotation, refinement =
        match (tc.refinements, annotation) with
        | Some state, Some (TRef (RClass name)) -> (
            let alias = show_qualified_name name in
            match Hashtbl.find_opt state.aliases alias with
            | Some (base, (_ :: _ as predicates)) ->
                if in_device_code tc then
                  type_error name "Refinements are host-only.";
                (Some base, Some (alias, predicates))
            | _ -> (annotation, None))
        | _ -> (annotation, None)
      in
      let te, ty =
        type_variable_initializer ~local:true stmt_n tc annotation init
          enclosing_class
      in
      let tc' =
        match ty with
        | ty when Typed_ast.symbolic_scalar ty ->
            let loc = match init with Some e -> e.loc | None -> stmt_n.loc in
            let source = { elt = te; loc } in
            let refined =
              match (ty, refinement) with
              | Typed_ast.TInt base, Some (name, predicates) ->
                  Some Typed_ast.{ name; base; predicates }
              | _ -> None
            in
            let next = Tctxt.add_local ?refined tc i (ty, const) in
            Tctxt.record next
              (Bind (List.assoc i next.locals, Tctxt.scoped tc source))
        | _ -> Tctxt.add_local tc i (ty, const)
      in
      let decl = (i, ty, Gpu.Initialized te, const) in
      let stmt =
        if contains_owner ty then Typed_ast.UniqueDecl decl
        else Typed_ast.Decl decl
      in
      (tc', stmt, false)
  | Decl (Block_shared (name, annotation)) ->
      require_gpu_context tc stmt_n "Shared storage";
      var_exists name name.elt tc;
      let ty, fixed_binding = type_shared_storage tc annotation in
      let tc = Tctxt.add_local tc name.elt (ty, fixed_binding) in
      (tc, Typed_ast.Decl (name.elt, ty, Gpu.Block_shared, fixed_binding), false)
  | Assn (lhs, op, rhs) ->
      let tlhs, lhsty = type_lvalue tc lhs enclosing_class in
      validate_assignment_operator stmt_n op lhsty;
      let trhs, _ = type_exp_as lhsty tc rhs enclosing_class in
      let op = convert_aop op in
      let tc =
        match tlhs with
        | Typed_ast.Id (id, ty) when Typed_ast.symbolic_scalar ty -> (
            match List.assoc_opt id tc.locals with
            | Some local ->
                let loc = if op = Typed_ast.Eq then rhs.loc else stmt_n.loc in
                Tctxt.record tc
                  (Write (local, op, Tctxt.scoped tc { elt = trhs; loc }))
            | None -> tc)
        | _ -> tc
      in
      (tc, Typed_ast.Assn (tlhs, op, trhs, lhsty), false)
  | Assert _ -> type_error stmt_n "Assertions require a verified block."
  | Ret expr ->
      let te_opt =
        match (expr, frtyp) with
        | Some e, RetVal r_ty ->
            let te, _ = type_exp_as r_ty tc e enclosing_class in
            Some te
        | Some e, RetVoid ->
            type_error stmt_n
              ("Expected function return type void, found " ^ show_exp e.elt
             ^ ".")
        | None, RetVal r_ty ->
            type_error stmt_n
              ("Expected function return type " ^ Printer.show_ty r_ty
             ^ ", found void.")
        | None, RetVoid -> None
      in
      let result =
        match (expr, te_opt) with
        | Some source, Some elt -> Some (Tctxt.scoped tc { source with elt })
        | _ -> None
      in
      let tc =
        match
          (postcondition tc stmt_n.loc result, tc.current_function, result)
        with
        | Some step, _, _ -> Tctxt.record tc step
        | None, Some (name, { output = Some target; _ }), Some site ->
            Tctxt.record tc (Check ("Return value of " ^ name, target, site))
        | _ -> tc
      in
      (Tctxt.record tc (Exit `Return), Typed_ast.Ret te_opt, true)
  | SCall (f, args) ->
      let (typed_callee, arg_types, typed_args, ret), _ =
        type_call tc { stmt_n with elt = () } f args false enclosing_class
      in
      (match ret with
      | Typed_ast.RetVoid -> ()
      | RetVal ty when contains_owner ty -> ()
      | RetVal _ -> type_warning stmt_n "Ignoring non-void function");
      (tc, Typed_ast.SCall (typed_callee, typed_args, arg_types, ret), false)
  | If (cond, then_branch, else_branch) ->
      let tcond, _ = type_exp_as Typed_ast.TBool tc cond enclosing_class in
      let tc_then, t_then, if_ret =
        type_block tc frtyp then_branch in_loop enclosing_class
      in
      let tc_else, t_else, else_ret =
        type_block tc frtyp else_branch in_loop enclosing_class
      in
      let guard = Tctxt.scoped tc { cond with elt = tcond } in
      let tc =
        Tctxt.record tc
          (Branch (guard, tc_then.verification, tc_else.verification))
      in
      (tc, Typed_ast.If (tcond, t_then, t_else), if_ret && else_ret)
  | While (cond, body) ->
      let (tcond, _), checks =
        Tctxt.collect_calls tc (fun tc ->
            type_exp_as Typed_ast.TBool tc cond enclosing_class)
      in
      let tc_while, t_body, _body_returns =
        type_block tc frtyp body true enclosing_class
      in
      (* A while body may execute zero times, so a return in the body does not
         guarantee that control cannot fall through the loop. *)
      let guard = Tctxt.scoped tc { cond with elt = tcond } in
      let tc =
        Tctxt.record tc
          (Loop (checks, While_guard guard, tc_while.verification))
      in
      (tc, Typed_ast.While (tcond, t_body), false)
  | For (i_node, (start, fin, incl), step_opt, body) ->
      let tstart, start_ty = type_exp tc start enclosing_class in
      let (tfin, fin_ty), checks =
        Tctxt.collect_calls tc (fun tc -> type_exp tc fin enclosing_class)
      in
      if not (is_number start_ty) then
        type_error start "Expected number type for left bound.";
      if not (is_number fin_ty) then
        type_error fin "Expected number type for right bound.";
      if not (equal_ty start_ty fin_ty) then
        type_error fin
          ("Expected right bound to have type " ^ Printer.show_ty start_ty
         ^ " so as to match left bound.");
      let t_step, s_ty =
        match step_opt with
        | Some s ->
            let ts, s_ty = type_exp tc s enclosing_class in
            if not (equal_ty s_ty start_ty) then
              type_error s
                ("Expected type " ^ Printer.show_ty start_ty
               ^ " so as to match bounds.");
            (ts, s_ty)
        | None -> (default_step start_ty stmt_n, start_ty)
      in
      let tc_loop = bind_iterator tc i_node start_ty in
      let tc_body, t_body, _body_returns =
        type_block tc_loop frtyp body true enclosing_class
      in
      ( Tctxt.record tc
          (Loop
             ( checks,
               Iterate (List.assoc i_node.elt tc_loop.locals),
               tc_body.verification )),
        Typed_ast.For (i_node.elt, tstart, tfin, incl, t_step, s_ty, t_body),
        false )
  | ForEach (kind, i_node, iter_exp, body) ->
      let titer, iter_ty = type_receiver tc iter_exp enclosing_class in
      let elem_ty =
        match (kind, iter_ty) with
        | ( Some prefix,
            Typed_ast.TRef (RArray (TUnique (TRef (RClass _) as target), _)) )
          ->
            Typed_ast.TBorrow (prefix.elt, target)
        | Some _, _ ->
            type_error iter_exp
              "Borrowed iteration requires an array of uniquely owned class \
               instances."
        | None, Typed_ast.TRef (RClass _) when owned_receiver titer ->
            type_error iter_exp "Cannot iterate over an owned class."
        | None, Typed_ast.TRef (RClass cls) -> (
            let lookup mthd = Tctxt.lookup_method_option cls mthd tc in
            match (lookup Methods.iterate, lookup Methods.hasNext) with
            | Some (RetVal r, _), Some (RetVal b, _) when b = TBool -> r
            | _ ->
                type_error iter_exp
                  ("Class " ^ cls ^ " must implement " ^ Methods.iterate
                 ^ " and " ^ Methods.hasNext ^ "."))
        | None, Typed_ast.TRef (RArray (t, _)) -> t
        | None, Typed_ast.TRef RString -> Typed_ast.(TInt (TSigned Ti8))
        | _ ->
            type_error iter_exp
              "For-loop must iterate over an array, string, or iterable class."
      in
      if contains_owner elem_ty then
        type_error iter_exp
          "Iteration would copy an owner. Use an index loop or borrow class \
           elements with & or &mut.";
      let tc_loop = bind_iterator tc i_node elem_ty in
      let tc_body, t_body, _body_returns =
        type_block tc_loop frtyp body true enclosing_class
      in
      ( Tctxt.record tc
          (Loop
             ( [],
               Iterate (List.assoc i_node.elt tc_loop.locals),
               tc_body.verification )),
        Typed_ast.ForEach (kind, i_node.elt, titer, iter_ty, t_body),
        false )
  | Break ->
      if not in_loop then type_error stmt_n "break can only be used inside loop"
      else (Tctxt.record tc (Exit `Break), Typed_ast.Break, true)
  | Continue ->
      if not in_loop then
        type_error stmt_n "continue can only be used inside loop"
      else (Tctxt.record tc (Exit `Continue), Typed_ast.Continue, true)
  | Free ens ->
      let type_free_exp en =
        let te, ety = type_exp tc en enclosing_class in
        match ety with
        | Typed_ast.TRef _ | TUnique _ -> te
        | TBorrow _ -> type_error en "A borrowed value cannot be freed."
        (* Other values live on the stack and are not suited for deletion. *)
        | _ -> type_error en "Expected reference type for freeing!"
      in
      let tes = List.map type_free_exp ens in
      (tc, Typed_ast.Free tes, false)

and type_condition tc node =
  let read site =
    match Tctxt.lookup_local_option site.elt tc with
    | Some (ty, _) when Typed_ast.symbolic_scalar ty -> ()
    | _ -> type_error site ("Unavailable variable in proof: " ^ site.elt ^ ".")
  in
  let call site =
    if
      Option.is_some (Tctxt.lookup_local_option site.elt tc)
      || Option.is_none (Tctxt.lookup_global_option site.elt tc)
    then type_error site "Proofs may call only pure functions directly."
  in
  Purity.check_expression read call node;
  let expr, ty = type_exp tc node None in
  if ty <> Typed_ast.TBool then
    type_error node "A proof condition must have type bool.";
  { node with elt = expr }

and type_lvalue (tc : Tctxt.t) (lhs : Ast.exp node)
    (enclosing_class : id option) : Typed_ast.exp * Typed_ast.ty =
  match lhs.elt with
  | Id id -> (
      check_shared_global_access tc lhs id;
      match (lookup_gpu_variable tc id, Tctxt.lookup_option id tc) with
      | Some _, _ ->
          require_gpu_context tc lhs id;
          type_error lhs (id ^ " is read-only.")
      | None, Some (_, true) ->
          type_error lhs "Attempting to assign to a constant binding."
      | None, Some _ -> type_exp tc lhs enclosing_class
      | None, None -> type_error lhs ("variable " ^ id ^ " is not defined"))
  | Proj (obj, field) -> (
      let projection = type_projection None tc lhs obj field enclosing_class in
      match projection.exp with
      | Typed_ast.Gpu_builtin builtin ->
          type_error lhs (Gpu.builtin_name builtin ^ " is read-only.")
      | _ when projection.is_const ->
          type_error lhs
            ("Attempting to assign to constant field " ^ field ^ ".")
      | _
        when in_device_code tc && Option.is_some (gpu_buffer_kind projection.ty)
        ->
          type_error lhs "GPU code cannot reassign a reference field."
      | _ -> (projection.exp, projection.ty))
  | Index _ ->
      let value, ty = type_exp tc lhs enclosing_class in
      (match value with
      | Typed_ast.TupleProj _ -> type_error lhs "Tuple elements are read-only."
      | _ -> ());
      if in_device_code tc && Option.is_some (gpu_buffer_kind ty) then
        type_error lhs
          "GPU code cannot replace an array's reference or nested array \
           element.";
      (value, ty)
  | _ -> type_error lhs "cannot assign to this expression"

and type_exp ?(allow_unique = false) ?(expected : Typed_ast.ty option)
    (tc : Tctxt.t) (e : Ast.exp node) (enclosing_class : id option) :
    Typed_ast.exp * Typed_ast.ty =
  let { elt = e'; loc = _ } = e in
  match e' with
  | Unique ({ elt = ObjInit _ | Array (_, true); _ } as init) when allow_unique
    ->
      if in_device_code tc then type_error e "Unique ownership is host-only.";
      let expected =
        match expected with Some (TUnique ty) -> Some ty | _ -> None
      in
      let value, ty =
        match init.elt with
        | ObjInit (name, fields) ->
            type_object_init ~owned:true expected tc init enclosing_class name
              fields
        | _ ->
            type_array ~owned:true ~allow_unique:true enclosing_class expected
              tc init
      in
      check_unique_target tc e ty;
      (value, Typed_ast.TUnique ty)
  | Move source when allow_unique ->
      let value, ty = type_exp ~allow_unique:true tc source enclosing_class in
      if not (contains_owner ty) then
        type_error source "Expected a unique owner to move.";
      (Typed_ast.Move (value, e.loc), ty)
  | Borrow _ -> type_error e "A borrow is only valid as a call argument."
  | Unique _ | Move _ ->
      type_error e
        "A unique value requires an owning local, field, parameter or return \
         type."
  | Launch launch ->
      ignore (type_launch tc { e with elt = () } launch enclosing_class);
      type_error e "A void kernel launch cannot be used as a value."
  | (Tuple _ | Str _ | Array _ | Lambda _ | TypedLambda _ | ObjInit _)
    when in_device_code tc ->
      type_error e "GPU functions support only scalar values."
  | Tuple elements ->
      Ast.validate_tuple_arity type_error e elements;
      let values, types =
        match expected with
        | Some (Typed_ast.TTuple types) ->
            if List.length types <> List.length elements then
              type_error e "Tuple arity mismatch.";
            List.split
              (List.map2
                 (fun ty element -> type_exp_as ty tc element enclosing_class)
                 types elements)
        | Some ty -> unexpected_ty ty e "tuple"
        | None ->
            List.split
              (List.map
                 (fun element ->
                   type_exp ~allow_unique tc element enclosing_class)
                 elements)
      in
      if List.exists stack_owner types then
        type_error e "A stack array of owners cannot be stored in a tuple.";
      let ty = Typed_ast.TTuple types in
      if contains_owner ty && not allow_unique then
        type_error e "Bind the owning tuple before using it.";
      (Typed_ast.Tuple (values, ty), ty)
  | Bool b ->
      check_expected_ty expected TBool e;
      (Typed_ast.Bool b, Typed_ast.TBool)
  | Int i -> (
      match expected with
      | Some (TInt target_ty) ->
          type_integer_constant ~description:"Integer literal" e i target_ty
      | Some t -> unexpected_ty t e "integer"
      | _ ->
          let inferred_ty = infer_integer_ty i e in
          (Typed_ast.Int (i, inferred_ty), TInt inferred_ty))
  | Char c ->
      let ty = Typed_ast.(TInt (TUnsigned Tu8)) in
      check_expected_ty expected ty e;
      (Typed_ast.Char c, ty)
  | Float f ->
      let target_ty =
        match expected with
        | Some (TFloat target_ty) -> target_ty
        | Some t -> unexpected_ty t e "float"
        | None -> Typed_ast.Tf64
      in
      if float_is_representable_in_ty f target_ty then
        (Float (f, target_ty), TFloat target_ty)
      else
        type_error e
          ("Float literal " ^ Float.to_string f ^ " does not fit in type "
          ^ Printer.show_ty (TFloat target_ty))
  | Null ->
      if
        in_device_code tc
        && Option.is_none (Option.bind expected gpu_buffer_kind)
      then
        type_error e "GPU null values require a concrete class or array type.";
      let t =
        match expected with
        | Some (TRef ty) -> ty
        | Some _ ->
            type_error e "Null only allowed to reference types, not primitives"
        | None -> type_error e "Expected type for null"
      in
      (Typed_ast.Null t, TRef t)
  | Str s ->
      check_expected_ty expected (TRef RString) e;
      Typed_ast.(Str s, TRef RString)
  | Id i when Option.is_some (Tctxt.lookup_generic_option i tc) ->
      if in_device_code tc then
        type_error e "Host functions are unavailable in GPU functions.";
      let fn = Option.get (Tctxt.lookup_generic_option i tc) in
      let bindings = ref [] in
      (match expected with
      | Some (Typed_ast.TRef (RFun _) as ty) ->
          Generics.match_ty
            ~convert_ty:(validate_and_convert_ty e tc)
            ~implementations:(Tctxt.implemented_interfaces tc)
            ~nominals:(Option.get tc.generics).nominals e bindings
            (TRef (RFun (List.map fst fn.elt.args, fn.elt.frtyp)))
            ty
      | _ -> ());
      let instance = request_generic tc { e with elt = () } fn !bindings in
      check_expected_ty expected instance.ty e;
      (Typed_ast.Id (instance.fn.elt.fname, instance.ty), instance.ty)
  | Id i -> (
      reject_function_value tc enclosing_class i e;
      match Tctxt.lookup_local_option i tc with
      | Some (t, _) ->
          check_expected_ty expected t e;
          (typed_id e.loc i t, t)
      | None -> (
          match Tctxt.lookup_global_option i tc with
          | Some (t, _) -> (
              check_shared_global_access tc e i;
              if in_device_code tc && not (List.mem i tc.shared_globals) then
                type_error e
                  "Host globals and functions are unavailable in GPU functions.";
              match enclosing_class with
              | Some cname
                when Option.is_some (Tctxt.lookup_field_option cname i tc) ->
                  (* Implicit fields obey the same receiver rules as this.field. *)
                  if Option.is_none (Tctxt.lookup_local_option "this" tc) then
                    type_error e "Field access found but 'this' is undefined";
                  let self = { e with elt = Id "this" } in
                  let field =
                    type_object_projection expected tc e self i enclosing_class
                  in
                  (field.exp, field.ty)
              | _ ->
                  check_expected_ty expected t e;
                  (Typed_ast.Id (i, t), t))
          | None -> (
              match Tctxt.lookup_proto_option i tc with
              | Some (t, _) ->
                  if in_device_code tc then
                    type_error e
                      "Host functions are unavailable in GPU functions.";
                  check_expected_ty expected t e;
                  (Id (i, t), t)
              | None -> (
                  match Gpu.variable i with
                  | Some variable -> (
                      require_gpu_context tc e i;
                      match variable with
                      | Gpu.Subgroup_width ->
                          type_gpu_builtin expected e Gpu.Warp_size
                      | Gpu.Coordinates _ ->
                          type_error e
                            (i ^ " requires a .x, .y, or .z component."))
                  | None -> type_error e ("variable " ^ i ^ " is not defined")))
          ))
  | Call (f, args) -> (
      let (typed_callee, arg_types, typed_args, ret), call_id =
        type_call ?expected tc { e with elt = () } f args true enclosing_class
      in
      match ret with
      | RetVal ty when contains_owner ty && not allow_unique ->
          type_error e
            "Bind the returned owner or transfer it to a Unique parameter or \
             return."
      | RetVal rt ->
          check_expected_ty expected rt e;
          (Typed_ast.Call (typed_callee, typed_args, arg_types, rt, call_id), rt)
      | _ -> type_error e "A void call cannot be used as an expression.")
  | Bop (At, lhs, rhs) -> (
      let dot = { lhs with elt = Proj (lhs, "dot") } in
      let call = { e with elt = Call (dot, [ rhs ]) } in
      match type_exp ~allow_unique ?expected tc call enclosing_class with
      | (Typed_ast.Call (Proj (_, _, cid, _), _, _, _, _), _) as result
        when cid = matrix_class ->
          result
      | _ -> type_error e "Operator @ requires std.matrix.Matrix operands.")
  | Bop (binop, e1, e2) -> (
      let te1, lty, te2, rty =
        match (binop, e1.elt, e2.elt) with
        | (Eqeq | Neq), Null, Null ->
            type_error e "Cannot infer types for two null operands."
        | (Eqeq | Neq), Null, _ ->
            let te2, rty = type_exp tc e2 enclosing_class in
            let te1, lty = type_exp_as rty tc e1 enclosing_class in
            (te1, lty, te2, rty)
        | (Eqeq | Neq), _, Null ->
            let te1, lty = type_exp tc e1 enclosing_class in
            let te2, rty = type_exp_as lty tc e2 enclosing_class in
            (te1, lty, te2, rty)
        | _ ->
            let te1, lty = type_exp tc e1 enclosing_class in
            let te2, rty = type_exp tc e2 enclosing_class in
            (te1, lty, te2, rty)
      in
      let promote te from_ty to_ty =
        if equal_ty from_ty to_ty then te else Typed_ast.Cast (te, to_ty)
      in
      let promote_numbers () =
        if is_number lty && is_number rty then
          let operand_ty = meet_number e (lty, rty) in
          (promote te1 lty operand_ty, promote te2 rty operand_ty, operand_ty)
        else
          type_error e
            ("Numeric operator cannot be applied to " ^ Printer.show_ty lty
           ^ " and " ^ Printer.show_ty rty ^ ".")
      in
      let te1', te2', operand_ty, res_ty =
        match binop with
        | (Eqeq | Neq) when is_number lty && is_number rty ->
            let te1', te2', operand_ty = promote_numbers () in
            (te1', te2', operand_ty, Typed_ast.TBool)
        | (Eqeq | Neq)
          when match lty with Typed_ast.TTuple _ -> true | _ -> false ->
            type_error e "Tuple equality is not supported."
        | Eqeq | Neq ->
            if equal_ty lty rty then (te1, te2, lty, Typed_ast.TBool)
            else
              type_error e
                ("Cannot compare " ^ Printer.show_ty lty ^ " with "
               ^ Printer.show_ty rty ^ ".")
        | Gt | Gte | Lt | Lte ->
            let te1', te2', operand_ty = promote_numbers () in
            (te1', te2', operand_ty, Typed_ast.TBool)
        | And | Or | Xor ->
            if equal_ty lty Typed_ast.TBool && equal_ty rty Typed_ast.TBool then
              (te1, te2, Typed_ast.TBool, Typed_ast.TBool)
            else type_error e "Boolean operator used on non-bool arguments."
        | Shl | Lshr | Ashr | BAnd | BOr | BXor ->
            if is_integer lty && is_integer rty then
              let te1', te2', operand_ty = promote_numbers () in
              (te1', te2', operand_ty, operand_ty)
            else type_error e "Bitwise operator used on non-integer arguments."
        | Pow ->
            if is_float lty && is_float rty then
              let te1', te2', operand_ty = promote_numbers () in
              (te1', te2', operand_ty, operand_ty)
            else type_error e "Pow operands must both have float type."
        | Mod ->
            if is_integer lty && is_integer rty then
              let te1', te2', operand_ty = promote_numbers () in
              (te1', te2', operand_ty, operand_ty)
            else type_error e "Modulo operands must both have integer type."
        | Add | Sub | Mul | Div ->
            let te1', te2', operand_ty = promote_numbers () in
            (te1', te2', operand_ty, operand_ty)
        | At -> assert false (* Handled as a method call above. *)
      in
      match (eval_const_exp e, operand_ty) with
      | Some ev, Typed_ast.TInt int_ty ->
          let resolved_int_ty =
            match expected with Some (TInt ty) -> ty | _ -> int_ty
          in
          let typed_constant, constant_ty =
            type_integer_constant e ev resolved_int_ty
          in
          check_expected_ty expected constant_ty e;
          (typed_constant, constant_ty)
      | _ ->
          check_expected_ty expected res_ty e;
          (Typed_ast.Bop (convert_binop binop, te1', te2', res_ty), res_ty))
  | Uop _ when Option.is_some (eval_const_exp e) ->
      let value = Option.get (eval_const_exp e) in
      let int_ty =
        match expected with
        | Some (Typed_ast.TInt int_ty) -> int_ty
        | Some target -> unexpected_ty target e "integer"
        | None -> infer_integer_ty value e
      in
      type_integer_constant e value int_ty
  | Uop (unop, e1) ->
      let te1, ety =
        match (unop, e1.elt, expected) with
        | Neg, Float _, Some (Typed_ast.TFloat _) ->
            type_exp ?expected tc e1 enclosing_class
        | _ -> type_exp tc e1 enclosing_class
      in
      let unop' = convert_unop unop in
      let res_ty =
        match (unop, ety) with
        | Neg, t when is_number t -> (
            match expected with
            | Some (TInt (TUnsigned _)) ->
                type_error e "Cannot assign negative number to unsigned int."
            | _ -> t)
        | BNeg, t when is_number t -> t
        | Not, t when t = TBool -> TBool
        | _, t ->
            type_error e ("bad operand type, received " ^ Printer.show_ty t)
      in
      (Typed_ast.Uop (unop', te1, res_ty), res_ty)
  | Conditional (cond, when_true, when_false) ->
      let typed_cond, _ = type_exp_as Typed_ast.TBool tc cond enclosing_class in
      (* Only the selected arm evaluates its calls. *)
      let arm source =
        let run tc =
          match expected with
          | Some ty -> type_exp_as ty tc source enclosing_class
          | None -> type_exp tc source enclosing_class
        in
        match tc.calls with
        | None -> (run tc, [])
        | Some _ -> Tctxt.collect_calls tc run
      in
      let (typed_true, true_ty), yes = arm when_true in
      let (typed_false, false_ty), no = arm when_false in
      (match tc.calls with
      | Some calls when yes <> [] || no <> [] ->
          let guard = Tctxt.scoped tc { cond with elt = typed_cond } in
          calls := Typed_ast.Branch (guard, yes, no) :: !calls
      | _ -> ());
      let typed_true, typed_false, result_ty =
        match expected with
        | Some target_ty -> (typed_true, typed_false, target_ty)
        | None ->
            if is_number true_ty && is_number false_ty then
              let result_ty = meet_number e (true_ty, false_ty) in
              let promote typed_exp actual_ty =
                if equal_ty actual_ty result_ty then typed_exp
                else Typed_ast.Cast (typed_exp, result_ty)
              in
              ( promote typed_true true_ty,
                promote typed_false false_ty,
                result_ty )
            else if equal_ty true_ty false_ty then
              (typed_true, typed_false, true_ty)
            else
              type_error e
                ("Conditional branches have incompatible types "
               ^ Printer.show_ty true_ty ^ " and " ^ Printer.show_ty false_ty
               ^ ".")
      in
      ( Typed_ast.Conditional (typed_cond, typed_true, typed_false, result_ty),
        result_ty )
  | Index (e_iter, e_idx) -> (
      let t_iter, iter_ty = type_receiver tc e_iter enclosing_class in
      let t_idx, idx_ty = type_exp tc e_idx enclosing_class in
      if not (is_integer idx_ty) then
        type_error e_idx "Index must be integer type.";
      match iter_ty with
      | Typed_ast.TTuple types ->
          let value =
            match integer_literal_value t_idx with
            | Some value -> value
            | None ->
                type_error e_idx
                  "Tuple index must be a compile-time integer expression."
          in
          if Z.sign value < 0 || Z.geq value (Z.of_int (List.length types)) then
            type_error e_idx "Tuple index is out of bounds.";
          let index = Z.to_int value in
          let ty = List.nth types index in
          check_expected_ty expected ty e;
          (Typed_ast.TupleProj (t_iter, index, ty), ty)
      | Typed_ast.TRef (RArray (ty, _)) ->
          check_expected_ty expected ty e;
          (Typed_ast.Index (t_iter, t_idx, ty, iter_ty), ty)
      | ty -> type_error e ("Cannot index type " ^ Printer.show_ty ty))
  | Array _ ->
      type_array ~owned:false ~allow_unique enclosing_class expected tc e
  | Cast (ec, t) ->
      let te, e_ty = type_exp tc ec enclosing_class in
      let tty = validate_and_convert_ty e tc t in
      check_expected_ty expected tty ec;
      (match t with
      | TRef (RFun _) -> type_error e "Cannot cast functions/lambdas."
      | _ -> ());
      if subtype tc e_ty tty then
        (* Classes are nominal; an accepted class cast is an identity cast.
           Erase it here so field projection retains its ordinary lvalue. *)
        match tty with
        | TTuple _ | TRef (RClass _) -> (te, tty)
        | TRef (RInterface _) when in_device_code tc ->
            type_error e "GPU functions cannot use interface values."
        | TRef (RInterface iname) -> (
            match e_ty with
            | TRef (RClass cname) ->
                (Typed_ast.InterfaceCast (te, cname, iname), tty)
            | _ -> (te, tty))
        | _ -> (Typed_ast.Cast (te, tty), tty)
      else
        type_error ec
          ("Cannot cast " ^ Printer.show_exp te ^ " which has type "
         ^ Printer.show_ty e_ty ^ " to type " ^ Printer.show_ty tty ^ ".")
  | Proj (ec, f) ->
      let projection = type_projection expected tc e ec f enclosing_class in
      (projection.exp, projection.ty)
  | Lambda (scope, arg_ids, body) -> (
      (* TODO get better node for errors from parser *)
      let tc', t_scope = type_lambda_scope tc enclosing_class scope in
      match expected with
      | Some t ->
          let arg_types, ret =
            match t with
            | TRef (RFun (arg_types, ret_typ)) -> (arg_types, ret_typ)
            | _ -> type_error e "Must specify function type for lambda"
          in
          let new_args =
            match map2_exact (fun id ty -> (id, ty)) arg_ids arg_types with
            | Some args -> args
            | None ->
                type_error e "LHS types and RHS ids must have same length."
          in
          create_typed_lambda e tc' new_args ret body enclosing_class t_scope
      | None -> type_error e "Must specify variable type for untyped lambda.")
  | TypedLambda (scope, args, rhs_ret, body) -> (
      let tc', t_scope = type_lambda_scope tc enclosing_class scope in
      let rhs_args = List.map (fun (i, t) -> (i, parameter_ty e tc t)) args in
      let rhs_ret =
        validate_and_convert_ret_ty ~allow_unique:true e tc rhs_ret
      in
      match expected with
      | Some t ->
          let lhs_arg_types, lhs_ret =
            match t with
            | TRef (RFun (arg_types, ret_typ)) -> (arg_types, ret_typ)
            | _ -> type_error e "Invalid type specified for lambda"
          in
          if
            not
              (lists_equal_exact
                 (fun t1 (_, t2) -> equal_ty t1 t2)
                 lhs_arg_types rhs_args)
          then type_error e "LHS and RHS types must match exactly.";
          if not (equal_ret_ty lhs_ret rhs_ret) then
            type_error e "LHS and RHS types must match exactly.";
          create_typed_lambda e tc' rhs_args rhs_ret body enclosing_class
            t_scope
      | None ->
          create_typed_lambda e tc' rhs_args rhs_ret body enclosing_class
            t_scope)
  | ObjInit (class_name, inits) ->
      type_object_init ~owned:false expected tc e enclosing_class class_name
        inits

and type_object_init ~owned expected tc e enclosing_class class_name inits =
  let cname =
    match class_name.elt with
    | RClass name -> resolved_class_name name
    | _ -> type_error class_name "Unresolved generic class initializer."
  in
  if Option.is_some (Tctxt.lookup_interface_option cname tc) then
    type_error class_name ("Cannot construct interface " ^ cname ^ ".");
  let cloc = class_name.loc in
  let cfields, _methods =
    match Tctxt.lookup_class_option cname tc with
    | Some c -> c
    | None ->
        type_error
          { elt = cname; loc = cloc }
          ("Class  " ^ cname ^ " not found.")
  in
  if (not owned) && has_owned_fields cfields then
    type_error e
      ("Class " ^ cname ^ " has owned fields and requires unique construction.");
  check_expected_ty expected (TRef (RClass cname)) e;
  let initializes_field field =
    List.exists (fun ({ elt = fname; loc = _ }, _init) -> fname = field) inits
  in
  let missing_fields =
    List.filter_map
      (fun (fname, _, _, has_default) ->
        if not (initializes_field fname || has_default) then Some fname
        else None)
      cfields
  in
  if missing_fields <> [] then
    type_error e
      ("Missing fields in " ^ cname ^ " initialization: "
      ^ String.concat ", " missing_fields);
  let field_set = Hashtbl.create (List.length cfields) in
  let type_field_inits (fname_node, init) =
    let { elt = fname; loc = _ } = fname_node in
    if Hashtbl.mem field_set fname then
      type_error fname_node ("Already initialized field " ^ fname);
    Hashtbl.add field_set fname ();
    match
      List.find_opt (fun (fieldName, _, _, _) -> fieldName = fname) cfields
    with
    | Some (_, TUnique ty, _, _)
      when cname = matrix_class && ty = matrix_buffer
           &&
           match init.elt with
           | Call ({ elt = Id name; _ }, _) -> name = matrix_symbol "allocate"
           | _ -> false ->
        (* Only the private, checked calloc wrapper can supply fresh raw storage. *)
        let value, _ = type_exp_as ty tc init enclosing_class in
        (fname, value)
    | Some (_, fty, _, _) ->
        let tinit, _init_ty = type_exp_as fty tc init enclosing_class in
        (fname, tinit)
    | None ->
        type_error fname_node
          ("Class " ^ cname ^ " does not contain member field " ^ fname)
  in
  let typed_inits = List.map type_field_inits inits in
  (Typed_ast.ObjInit (cname, typed_inits), Typed_ast.(TRef (RClass cname)))

and type_projection (expected : Typed_ast.ty option) (tc : Tctxt.t)
    (projection : Ast.exp node) (obj : Ast.exp node) (field : id)
    (enclosing_class : id option) : typed_projection =
  let coordinates =
    match obj.elt with
    | Id name -> (
        match lookup_gpu_variable tc name with
        | Some (Gpu.Coordinates coordinate) -> Some (name, coordinate)
        | _ -> None)
    | _ -> None
  in
  match coordinates with
  | Some (name, coordinate) ->
      require_gpu_context tc projection name;
      let axis =
        match Gpu.axis field with
        | Some axis -> axis
        | None ->
            type_error projection
              (name ^ " has no component " ^ field ^ ". Use .x, .y, or .z.")
      in
      let exp, ty =
        type_gpu_builtin expected projection (Gpu.Component (coordinate, axis))
      in
      { exp; ty; is_const = true }
  | None ->
      type_object_projection expected tc projection obj field enclosing_class

(* Unwrap ownership only while following a projection or indexing a receiver. *)
and type_receiver tc obj enclosing_class =
  let value, ty = type_exp tc obj enclosing_class in
  ( value,
    match ty with TUnique target | TBorrow (_, target) -> target | _ -> ty )

and type_object_projection expected tc projection obj field enclosing_class =
  let typed_obj, obj_ty = type_receiver tc obj enclosing_class in
  match obj_ty with
  | Typed_ast.TRef (RClass class_id) -> (
      match Tctxt.lookup_field_option class_id field tc with
      | Some (field_ty, is_const) ->
          if contains_owner field_ty && not (owned_receiver typed_obj) then
            type_error projection "An owned field requires a unique receiver.";
          check_expected_ty expected field_ty projection;
          {
            exp = Typed_ast.Proj (typed_obj, field, class_id, field_ty);
            ty = field_ty;
            is_const;
          }
      | None ->
          type_error projection
            ("Class " ^ class_id ^ " has no member field " ^ field))
  | Typed_ast.TRef (RInterface iname) -> (
      match Tctxt.lookup_interface_field_option iname field tc with
      | Some (slot, info) ->
          check_expected_ty expected info.ftyp projection;
          {
            exp = Typed_ast.InterfaceProj (typed_obj, slot, info.ftyp);
            ty = info.ftyp;
            is_const = info.fconst;
          }
      | None
        when Option.is_some
               (Tctxt.lookup_interface_method_option iname field tc) ->
          type_error projection
            "Interface methods must be called directly; method values are not \
             supported."
      | None ->
          type_error projection
            ("Interface " ^ iname ^ " has no member method " ^ field))
  | _ -> type_error obj "Must project field of a class."

and type_exp_as (expected : Typed_ast.ty) (tc : Tctxt.t) (e : Ast.exp node)
    (enclosing_class : id option) : Typed_ast.exp * Typed_ast.ty =
  let promote te actual =
    match (te, expected) with
    | Typed_ast.Int (value, _), Typed_ast.TInt int_ty ->
        type_integer_constant e value int_ty
    | _ when equal_ty actual expected -> (te, expected)
    | _, Typed_ast.TRef (RInterface iname) -> (
        match actual with
        | TRef (RClass cname) when Tctxt.implements cname iname tc ->
            (Typed_ast.InterfaceCast (te, cname, iname), expected)
        | _ ->
            type_error e
              ("Expected implementing class for interface " ^ iname ^ ", got "
             ^ Printer.show_ty actual ^ "."))
    | _ when is_number actual && is_number expected ->
        let promoted = meet_number e (actual, expected) in
        if equal_ty promoted expected then
          (Typed_ast.Cast (te, expected), expected)
        else
          type_error e
            ("Cannot implicitly promote " ^ Printer.show_ty actual ^ " to "
           ^ Printer.show_ty expected ^ ".")
    | _ ->
        type_error e
          ("Expected " ^ Printer.show_ty expected ^ " but got "
         ^ Printer.show_ty actual ^ ".")
  in
  match (e.elt, expected) with
  | (Unique _ | Move _ | Id _ | Proj _ | Index _ | Bop (At, _, _)), _
  | Tuple _, TTuple _
  | Array _, TRef (RArray _)
    when contains_owner expected ->
      let te, actual =
        type_exp ~allow_unique:true ~expected tc e enclosing_class
      in
      promote te actual
  | Id i, _ when Option.is_some (Tctxt.lookup_generic_option i tc) ->
      type_exp ~expected tc e enclosing_class
  | Call (f, args), _ -> (
      let (typed_callee, arg_types, typed_args, ret), call_id =
        type_call ~expected tc { e with elt = () } f args true enclosing_class
      in
      match ret with
      | RetVal actual ->
          promote
            (Typed_ast.Call
               (typed_callee, typed_args, arg_types, actual, call_id))
            actual
      | RetVoid -> type_error e "A void call cannot be used as an expression.")
  | _, ty when contains_owner ty ->
      type_error e
        "Expected a fresh unique allocation, move or call returning Unique."
  | Int n, Typed_ast.TFloat float_ty ->
      let te, _actual = type_exp tc e enclosing_class in
      if int_is_exactly_representable_in_float_ty n float_ty then
        (Typed_ast.Cast (te, expected), expected)
      else
        type_error e
          ("Integer literal " ^ Z.to_string n
         ^ " cannot be represented exactly as " ^ Printer.show_ty expected ^ "."
          )
  | (Bop _ | Uop _), Typed_ast.TInt _ when Option.is_some (eval_const_exp e) ->
      type_exp ~expected tc e enclosing_class
  | ( ( Int _ | Float _ | Null | Array _ | Tuple _ | Lambda _ | TypedLambda _
      | Conditional _
      | Uop (Neg, { elt = Float _; _ }) ),
      _ ) ->
      type_exp ~expected tc e enclosing_class
  | _ ->
      let te, actual = type_exp tc e enclosing_class in
      promote te actual

and request_generic tc node fn bindings : Generics.instance =
  let state = Option.get tc.Tctxt.generics in
  try
    Generics.request
      ~implements:(fun c i -> Tctxt.implements c i tc)
      ~convert_ty:(parameter_ty node tc)
      ~convert_ret_ty:(validate_and_convert_ret_ty ~allow_unique:true node tc)
      state node fn bindings
  with Generics.CannotInfer (_, message) ->
    raise (Generics.CannotInfer (node.loc, message))

and type_launch tc node { callee; configuration; arguments } enclosing_class :
    Typed_ast.launch =
  if in_device_code tc then
    type_error node "GPU kernels can only be launched from host code.";
  let invalid_target () =
    type_error callee "GPU launch target must be a named @global kernel."
  in
  let kernel =
    match callee.elt with
    | Id name -> (
        match lookup_gpu_function tc enclosing_class name with
        | Some (Gpu.Global _) -> name
        | _ -> invalid_target ())
    | _ -> invalid_target ()
  in
  let grid, block =
    match configuration with
    | [ grid; block ] ->
        let grid = type_launch_dimensions tc "grid" grid enclosing_class in
        let block = type_launch_dimensions tc "block" block enclosing_class in
        (grid, block)
    | _ ->
        type_error node
          "GPU launch requires exactly two configuration fields (grid and \
           block)."
  in
  let kernel_ty, _ = Option.get (Tctxt.lookup_global_option kernel tc) in
  match type_func_app arguments kernel_ty false tc enclosing_class with
  | Ok (argument_types, typed_arguments, _) ->
      let buffer_transfers =
        match List.assoc_opt kernel tc.kernel_transfers with
        | Some transfers -> transfers
        | None ->
            List.map2
              (fun argument ty ->
                match gpu_buffer_kind ty with
                | Some kind ->
                    type_error argument
                      ("Host " ^ kind
                     ^ " arguments require explicit in or out transfer lists \
                        on @global.")
                | None -> None)
              arguments argument_types
      in
      {
        kernel;
        location = node.loc;
        grid;
        block;
        arguments = typed_arguments;
        argument_types;
        buffer_transfers;
      }
  | Error message -> type_error node message

and type_launch_dimensions tc kind node enclosing_class :
    Typed_ast.launch_dimensions =
  let dimension = "GPU launch " ^ kind ^ " dimension" in
  let input, input_ty = type_exp tc node enclosing_class in
  let axis source ty value =
    match ty with
    | Typed_ast.TInt int_ty -> (
        match Option.bind value integer_constant with
        | Some size ->
            if Z.sign size <= 0 || not (fits_in_int_ty size (TUnsigned Tu32))
            then type_error source (dimension ^ " must be a positive u32.");
            Typed_ast.Fixed_axis size
        | None -> Typed_ast.Checked_axis (int_ty, source.loc))
    | _ -> type_error source (dimension ^ " must be an integer.")
  in
  let axes =
    match input_ty with
    | Typed_ast.TTuple types -> (
        match (node.elt, input) with
        | Tuple elements, Typed_ast.Tuple (values, _) ->
            List.map2
              (fun source (ty, value) -> axis source ty (Some value))
              elements
              (List.combine types values)
        | _ -> List.map (fun ty -> axis node ty None) types)
    | _ -> [ axis node input_ty (Some input) ]
  in
  let axes =
    match axes with
    | [ x ] -> (x, Typed_ast.Default_axis, Typed_ast.Default_axis)
    | [ x; y ] -> (x, y, Typed_ast.Default_axis)
    | [ x; y; z ] -> (x, y, z)
    | _ ->
        type_error node (dimension ^ " must have two or three tuple elements.")
  in
  { input; axes }

and type_call ?expected tc node f args from_exp enclosing_class =
  let gpu_function =
    match f.elt with
    | Id name -> lookup_gpu_function tc enclosing_class name
    | _ -> None
  in
  let apply typed_callee ty =
    match type_func_app args ty from_exp tc enclosing_class with
    | Ok (arg_types, typed_args, ret) ->
        (typed_callee, arg_types, typed_args, ret)
    | Error message -> type_error node message
  in
  let call_id = ref None in
  let application =
    match (gpu_function, f.elt) with
    | _, Id name
      when tc.in_predicate
           && Option.is_none (Tctxt.lookup_global_option name tc) ->
        type_error f "Refinement predicates can call only pure functions."
    | _ when is_gpu_sync tc enclosing_class f ->
        require_gpu_context tc node "sync()";
        require_cuda_target tc node "sync()";
        let ty = Typed_ast.TRef (RFun ([], RetVoid)) in
        apply (Typed_ast.Id ("llvm.nvvm.barrier0", ty)) ty
    | Some (Gpu.Global _), _ ->
        type_error node "@global kernels require a GPU launch."
    | Some (Gpu.Device _), Id name ->
        if not (in_device_code tc) then
          type_error node "Host code cannot call @device functions.";
        let ty, _ = Option.get (Tctxt.lookup_global_option name tc) in
        apply (Typed_ast.Id (name, ty)) ty
    | _ when in_device_code tc ->
        type_error node "GPU code can only call @device functions directly."
    | _, Proj (_, mth) when mth = Methods.drop ->
        type_error f
          "Cannot call drop explicitly. Blink invokes destructors \
           automatically."
    | _, Proj (obj, mth) -> (
        match
          type_method_app (Proj (obj, mth)) args from_exp tc enclosing_class
        with
        | Ok result -> result
        | Error message -> type_error node message)
    | _, Id name when Option.is_some (direct_signature tc enclosing_class name)
      ->
        let spec = Option.get (direct_signature tc enclosing_class name) in
        let calls =
          match tc.calls with
          | Some calls -> calls
          | None -> type_error node "Refined calls require a function body."
        in
        let ty, _ = Option.get (Tctxt.lookup_option name tc) in
        let ((callee, _, actuals, result) as call) =
          apply (Typed_ast.Id (name, ty)) ty
        in
        if has_contract spec.contract then (
          let id = Tctxt.fresh_uid tc in
          call_id := Some id;
          let site = Tctxt.scoped tc { node with elt = callee } in
          let arguments =
            List.map2 (fun source elt -> { source with elt }) args actuals
          in
          calls :=
            Typed_ast.Invoke
              { call_id = id; callee = name; site; arguments; result }
            :: !calls)
        else
          List.iter2
            (fun (parameter, target) (source, elt) ->
              Option.iter
                (fun target ->
                  let label =
                    Printf.sprintf "Argument '%s' of %s" parameter name
                  in
                  let site = Tctxt.scoped tc { source with elt } in
                  calls := Typed_ast.Check (label, target, site) :: !calls)
                target)
            spec.inputs
            (List.combine args actuals);
        call
    | _, Id i when Option.is_some (Tctxt.lookup_generic_option i tc) ->
        let fn = Option.get (Tctxt.lookup_generic_option i tc) in
        type_generic_app expected tc node fn args from_exp enclosing_class
    | _ ->
        let typed_callee, ty = type_exp tc f enclosing_class in
        apply typed_callee ty
  in
  (application, !call_id)

and type_generic_app expected tc node (fn : Ast.fdecl Ast.node) args from_exp
    enclosing_class =
  if List.length args <> List.length fn.elt.args then
    type_error node "Invalid number of arguments supplied to generic function.";
  (* Inference may visit each argument several times and inspect conditional
     arms in isolation. Only the final application evaluates the arguments. *)
  let application_context = tc in
  let tc = { tc with calls = Option.map (fun _ -> ref []) tc.calls } in
  let bindings = ref [] in
  let rec needs_context en =
    match en.elt with
    | Int _ | Float _ | Null | Lambda _ -> true
    | (Bop _ | Uop _) when Option.is_some (eval_const_exp en) -> true
    | Id i -> Option.is_some (Tctxt.lookup_generic_option i tc)
    | Unique value -> needs_context value
    | Array (es, _) | Tuple es -> List.for_all needs_context es
    | Conditional (_, yes, no) -> needs_context yes && needs_context no
    | Call ({ elt = Id i; _ }, es)
      when Option.is_some (Tctxt.lookup_generic_option i tc) ->
        List.for_all needs_context es
    | _ -> false
  in
  let rec infer_actual en =
    match en.elt with
    | Borrow (kind, source) ->
        snd (type_borrow tc enclosing_class en kind source)
    | Array (es, _) -> (
        match List.find_opt (fun e -> not (needs_context e)) es with
        | Some e ->
            let elt_ty = infer_actual e in
            let ty = Typed_ast.TRef (RArray (elt_ty, List.length es)) in
            type_exp_as ty tc en enclosing_class |> snd
        | None -> type_exp tc en enclosing_class |> snd)
    | _ -> type_exp ~allow_unique:true tc en enclosing_class |> snd
  in
  let rec infer default ty en =
    match (ty, en.elt) with
    | TUnique (TRef (RArray _) as array), Unique value ->
        infer default array value
    | TTuple tys, Tuple es when List.length tys = List.length es ->
        List.iter2 (infer default) tys es
    | TRef (RArray (elt_ty, _)), Array (es, _) ->
        List.iter (infer default elt_ty) es
    | _, Conditional (_, yes, no) ->
        infer default ty yes;
        infer default ty no
    | _, (Null | Lambda _) -> ()
    | _, Id i when Option.is_some (Tctxt.lookup_generic_option i tc) ->
        if default then
          let callback = Option.get (Tctxt.lookup_generic_option i tc) in
          let callback_ty =
            TRef (RFun (List.map fst callback.elt.args, callback.elt.frtyp))
          in
          Generics.match_patterns
            ~implementations:(Tctxt.implemented_interfaces tc)
            ~nominals:(Option.get tc.generics).nominals
            ~convert_ty:(validate_and_convert_ty en tc)
            en bindings ty callback_ty
    | _ when (not default) && needs_context en -> ()
    | _ ->
        if (not default) || Generics.unresolved !bindings ty then
          let result =
            try
              let expected_ty =
                if Generics.unresolved !bindings ty then None
                else Some (parameter_ty en tc (Generics.subst_ty !bindings ty))
              in
              let actual =
                match expected_ty with
                | Some ty when default ->
                    type_argument tc enclosing_class ty en |> snd
                | _ -> infer_actual en
              in
              Some actual
            with Generics.CannotInfer _ -> None
          in
          Option.iter
            (Generics.match_ty
               ~convert_ty:(validate_and_convert_ty en tc)
               ~implementations:(Tctxt.implemented_interfaces tc)
               ~nominals:(Option.get tc.generics).nominals en bindings ty)
            result
  in
  List.iter2 (fun (ty, _) en -> infer false ty en) fn.elt.args args;
  Option.iter
    (fun ty ->
      Generics.match_ret_ty
        ~convert_ty:(validate_and_convert_ty node tc)
        ~implementations:(Tctxt.implemented_interfaces tc)
        ~nominals:(Option.get tc.generics).nominals ~fill:true node bindings
        fn.elt.frtyp (Typed_ast.RetVal ty))
    expected;
  let rec infer_pending () =
    let previous = List.length !bindings in
    List.iter2 (fun (ty, _) en -> infer true ty en) fn.elt.args args;
    if List.length !bindings > previous then infer_pending ()
  in
  infer_pending ();
  match (fn.elt.fname, !bindings, args) with
  | ( name,
      [
        (_, (Typed_ast.TUnique (TRef (RArray (TFloat Tf64, length))) as source));
      ],
      [ values; rows; cols ] )
    when name = matrix_symbol "from" ->
      (* A move preserves the allocation. Pass the static length separately
         so take can validate the runtime shape before storing the pointer. *)
      let take = matrix_symbol "take" in
      let target = Typed_ast.TUnique matrix_buffer in
      let u32 = Typed_ast.TInt (TUnsigned Tu32) in
      let u64 = Typed_ast.TInt (TUnsigned Tu64) in
      let types = [ target; u32; u32; u64 ] in
      let ret = Typed_ast.RetVal (TUnique (TRef (RClass matrix_class))) in
      let signature = Typed_ast.TRef (RFun (types, ret)) in
      if Tctxt.lookup_global_option take tc |> Option.map fst <> Some signature
      then type_error node "Invalid std.matrix.take signature.";
      let actuals =
        List.map2
          (fun ty arg ->
            fst (type_argument application_context enclosing_class ty arg))
          [ source; u32; u32 ] [ values; rows; cols ]
      in
      ( Typed_ast.Id (take, signature),
        types,
        actuals @ [ Typed_ast.Int (Z.of_int length, TUnsigned Tu64) ],
        ret )
  | _ -> (
      let instance = request_generic tc node fn !bindings in
      match
        type_func_app args instance.ty from_exp application_context
          enclosing_class
      with
      | Ok (arg_types, typed_args, ret) ->
          ( Typed_ast.Id (instance.fn.elt.fname, instance.ty),
            arg_types,
            typed_args,
            ret )
      | Error message -> type_error node message)

and type_borrow tc enclosing_class arg kind source =
  let value, ty = type_exp tc source enclosing_class in
  let target =
    match ty with
    | Typed_ast.TUnique t | TBorrow (_, t) -> t
    | t when stack_owner t -> t
    | _ ->
        type_error source
          "Borrow a unique class instance, a unique array, or a local array of \
           owners, or reborrow an existing borrow."
  in
  check_borrow_target tc arg target;
  (Typed_ast.Borrow (kind, value, arg.loc), Typed_ast.TBorrow (kind, target))

and type_argument tc enclosing_class expected arg =
  match (expected, arg.elt) with
  | Typed_ast.TBorrow _, Borrow (kind, source) ->
      let value, ty = type_borrow tc enclosing_class arg kind source in
      check_expected_ty (Some expected) ty arg;
      (value, ty)
  | TBorrow (kind, _), _ ->
      type_error arg
        ("Expected a borrowed argument. Use " ^ Ast.borrow_prefix kind
       ^ "object.")
  | _ -> type_exp_as expected tc arg enclosing_class

and type_func_app (args : exp node list) (ftyp : Typed_ast.ty) (from_exp : bool)
    (tc : Tctxt.t) (enclosing_class : id option) :
    (Typed_ast.ty list * Typed_ast.exp list * Typed_ast.ret_ty, string) result =
  match ftyp with
  | TRef (RFun (parameter_types, ret_ty)) -> (
      let expected_count = List.length parameter_types in
      let actual_count = List.length args in
      if expected_count <> actual_count then
        Error
          ("invalid number of arguments supplied: expected "
          ^ Int.to_string expected_count
          ^ " but got " ^ Int.to_string actual_count)
      else if from_exp && ret_ty = Typed_ast.RetVoid then
        Error "assigning void function return type to variable."
      else
        match
          map2_exact
            (fun expected_ty arg ->
              let typed_arg, _ =
                type_argument tc enclosing_class expected_ty arg
              in
              typed_arg)
            parameter_types args
        with
        | Some typed_args -> Ok (parameter_types, typed_args, ret_ty)
        | None -> Error "failed to pair function arguments")
  | _ -> Error "attempted to call a non-function type."

and type_method_app (proj : exp) (args : exp node list) (from_exp : bool)
    (tc : Tctxt.t) (enclosing_class : id option) :
    ( Typed_ast.exp * Typed_ast.ty list * Typed_ast.exp list * Typed_ast.ret_ty,
      string )
    result =
  match proj with
  | Proj (obj, mth) -> (
      let tobj, obj_ty = type_exp tc obj enclosing_class in
      let obj_ty, args =
        match obj_ty with
        | Typed_ast.(
            ( TUnique (TRef (RClass cid) as ty)
            | TBorrow (_, (TRef (RClass cid) as ty)) ))
          when matrix_reader cid mth ->
            let args =
              match (mth, args) with
              | "dot", [ { elt = Borrow _; _ } ] -> args
              | "dot", [ rhs ] -> [ { rhs with elt = Borrow (ReadOnly, rhs) } ]
              | _ -> args
            in
            (ty, args)
        | _ -> (obj_ty, args)
      in
      match obj_ty with
      | Typed_ast.(TRef (RClass cid)) -> (
          match Tctxt.lookup_method_option cid mth tc with
          | Some (rt, argheaders) -> (
              let argtypes = List.map fst argheaders in
              let temp_func = Typed_ast.(TRef (RFun (argtypes, rt))) in
              match
                type_func_app args temp_func from_exp tc enclosing_class
              with
              | Error msg -> Error msg
              | Ok (arg_types, typed_args, rt) ->
                  Ok
                    ( Typed_ast.Proj (tobj, mth, cid, TRef (RFun (argtypes, rt))),
                      arg_types,
                      typed_args,
                      rt ))
          | None -> Error ("Class " ^ cid ^ " has no member method " ^ mth))
      | Typed_ast.TRef (RInterface iname) -> (
          match Tctxt.lookup_interface_method_option iname mth tc with
          | None -> Error ("Interface " ^ iname ^ " has no member method " ^ mth)
          | Some (slot, (_, ret, headers)) -> (
              let typ = Typed_ast.TRef (RFun (List.map fst headers, ret)) in
              match type_func_app args typ from_exp tc enclosing_class with
              | Error message -> Error message
              | Ok (types, args, ret) ->
                  Ok
                    ( Typed_ast.InterfaceMethod (tobj, slot, typ),
                      types,
                      args,
                      ret )))
      | _ -> Error "Attempting to call method of non-class type.")
  | _ -> Error "Attemping to call method of non-class type."

and type_array ~owned ~allow_unique (enclosing_class : id option)
    (expected : Typed_ast.ty option) (tc : Tctxt.t) (en : exp node) :
    Typed_ast.exp * Typed_ast.ty =
  let array on_heap element length values =
    if contains_owner element then (
      check_array_element en element;
      if not allow_unique then
        type_error en "Bind the array of owners before using it.";
      if on_heap && not owned then
        type_error en "Use unique to allocate a heap array of owners.";
      if values = [] && length <> 0 then
        type_error en "Every array owner must be initialized.");
    let ty = Typed_ast.TRef (RArray (element, length)) in
    (Typed_ast.Array (values, ty, on_heap), ty)
  in
  match (en.elt, expected) with
  | Array ([], _), None ->
      type_error en
        "Could not infer type of empty array. Please provide type annotation."
  | Array ([], on_heap), Some (TRef (RArray (element, length))) ->
      array on_heap element length []
  | Array ([], _), Some other ->
      type_error en
        ("Expected " ^ Printer.show_ty other ^ " but got empty array.")
  | Array (h :: t, on_heap), exp_opt ->
      let exp_ty, exp_len =
        match exp_opt with
        | Some (TRef (RArray (ety, elen))) -> (Some ety, Some elen)
        | Some other ->
            type_error en
              ("Expected " ^ Printer.show_ty other ^ " but got an array.")
        | None -> (None, None)
      in
      let th, h_ty =
        match exp_ty with
        | Some ety -> type_exp_as ety tc h enclosing_class
        | None -> type_exp ~allow_unique tc h enclosing_class
      in
      let typed_elems =
        List.map
          (fun elem ->
            (* now that the head of the array has been typechecked 
             we can just check the rest of the array must match the head's type *)
            let te, _ = type_exp_as h_ty tc elem enclosing_class in
            te)
          t
      in
      let all_elems = th :: typed_elems in
      let len = List.length all_elems in
      (match exp_len with
      | Some elen when elen <> len ->
          type_error en
            ("Array length mismatch. Expected " ^ Int.to_string elen
           ^ " but got " ^ Int.to_string len)
      | _ -> ());
      array on_heap h_ty len all_elems
  | _ -> type_error en "Somehow reached unreachable state."

and create_default_init (stmt_n : stmt node) (tc : Tctxt.t) = function
  | Typed_ast.TBorrow _ ->
      type_error stmt_n "Borrowed values cannot be default initialized."
  | Typed_ast.TUnique _ ->
      type_error stmt_n "A Unique binding requires an initializer."
  | Typed_ast.TTuple ts as ty ->
      Typed_ast.Tuple (List.map (create_default_init stmt_n tc) ts, ty)
  | Typed_ast.TBool -> Typed_ast.Bool false
  | Typed_ast.TInt it -> Typed_ast.Int (Z.of_int 0, it)
  | Typed_ast.TFloat ft -> Typed_ast.Float (0.0, ft)
  | Typed_ast.TRef RString -> Typed_ast.Str ""
  | Typed_ast.TRef (RClass cname) ->
      let default_constructor = cname in
      let constructor =
        match Tctxt.lookup_method_option cname default_constructor tc with
        | Some (RetVal rt, []) when equal_ty rt (TRef (RClass cname)) ->
            Typed_ast.Call (Id (default_constructor, rt), [], [], rt, None)
        | Some (RetVal _, _) ->
            type_error stmt_n
              ("Default constructor for " ^ cname
             ^ " must take no arguments and return its own class.")
        | Some (RetVoid, _) ->
            type_error stmt_n
              ("Default constructor for " ^ cname ^ " cannot return void.")
        | None ->
            type_error stmt_n
              ("Must provide a default constructor for " ^ cname ^ " class.")
      in
      constructor
  | Typed_ast.TRef (RInterface iname) -> Typed_ast.Null (RInterface iname)
  | Typed_ast.TRef (RFun _) ->
      type_error stmt_n "Default functions not allowed."
  | Typed_ast.TRef (RArray (t, sz)) as array_ty ->
      let elems = List.init sz (fun _ -> create_default_init stmt_n tc t) in
      Typed_ast.Array (elems, array_ty, false)

and type_block (tc : Tctxt.t) (frtyp : Typed_ast.ret_ty)
    (stmts : stmt node list) (in_loop : bool) (enclosing_class : id option) :
    Tctxt.t * Typed_ast.stmt list * bool =
  let tc_new, rev_stmts, terminated =
    List.fold_left
      (fun (tc_acc, tstmts, terminated) s ->
        if terminated then
          type_error s "Dead code, control already leaves this block.";
        match s.elt with
        | Assert expression ->
            (* Assertions only contribute a proof step. No executable statement
               reaches ownership or lowering. *)
            if in_device_code tc_acc then
              type_error s "Assertions require host code.";
            let context =
              {
                Tctxt.empty with
                in_predicate = true;
                globals = tc_acc.pure_globals;
                locals = tc_acc.locals;
              }
            in
            let site =
              Tctxt.scoped tc_acc (type_condition context expression)
            in
            (Tctxt.record tc_acc (Assert site), tstmts, false)
        | _ ->
            let (tc', tstmt, stop), calls =
              Tctxt.collect_calls { tc_acc with verification = [] }
                (fun context ->
                  type_stmt enclosing_class context frtyp s in_loop)
            in
            let verification =
              tc'.verification @ List.rev_append calls tc_acc.verification
            in
            ( { tc' with verification; calls = tc_acc.calls },
              tstmt :: tstmts,
              stop ))
      ({ tc with verification = [] }, [], false)
      stmts
  in
  ( { tc_new with verification = List.rev tc_new.verification },
    List.rev rev_stmts,
    terminated )

and type_body ?location tc names ret body enclosing_class =
  let ((final, _, terminated) as result) =
    type_block tc ret body false enclosing_class
  in
  let rec needed = function
    | Typed_ast.Assert _ | Typed_ast.Invoke _ | Typed_ast.Check _
    | Bind ({ refined = Some _; _ }, _)
    | Write ({ refined = Some _; _ }, _, _) ->
        true
    | Branch (_, yes, no) -> List.exists needed yes || List.exists needed no
    | Loop (checks, _, body) -> checks <> [] || List.exists needed body
    | _ -> false
  in
  (match tc.refinements with
  | Some state
    when List.exists needed final.verification
         ||
         match tc.current_function with
         | Some (_, spec) -> has_contract spec.contract
         | None -> false ->
      let parameters = List.map (fun name -> List.assoc name tc.locals) names in
      let steps =
        match (location, ret, terminated) with
        | Some loc, RetVoid, false ->
            final.verification @ Option.to_list (postcondition tc loc None)
        | _ -> final.verification
      in
      state.bodies <-
        Typed_ast.
          {
            current_function = tc.current_function;
            signatures = state.signatures;
            parameters;
            steps;
          }
        :: state.bodies
  | _ -> ());
  result

and create_typed_lambda (lambda_node : exp node) (tc : Tctxt.t)
    (args : (id * Typed_ast.ty) list) (ret : Typed_ast.ret_ty) (body : block)
    (enclosing_class : id option) (scope : Typed_ast.exp list) =
  let ltc =
    List.fold_left
      (fun tc' (i, t) -> bind_parameter lambda_node tc' i t)
      tc args
  in
  let _, t_body, does_ret =
    type_body
      { ltc with current_function = None }
      (List.map fst args) ret body enclosing_class
  in
  check_body_return_completeness lambda_node ret ~does_ret ~body_kind:"lambda";
  let lambda_typ = Typed_ast.(TRef (RFun (List.map snd args, ret))) in
  let t_lambda = Typed_ast.Lambda (scope, args, ret, t_body) in
  (t_lambda, lambda_typ)

and type_lambda_scope (tc : Tctxt.t) enclosing_class (scope : exp node list) =
  (* Captures are mutable inside the lambda, so start without outer facts. *)
  List.fold_left
    (fun (context, scope_acc) en ->
      let { elt = v; loc = _ } = en in
      match v with
      | Id i -> (
          reject_function_value tc enclosing_class i en;
          check_shared_global_access tc en i;
          match Tctxt.lookup_option i tc with
          | Some (t, _) ->
              let tid = typed_id en.loc i t in
              (Tctxt.add_local context i (t, false), tid :: scope_acc)
          | None -> type_error en ("Variable " ^ i ^ "is not defined."))
      | _ -> type_error en "Only support ids for lambda scope now.")
    ({ tc with locals = [] }, [])
    scope

and type_variable_initializer ?(local = false) stmt_n tc annotation init
    enclosing_class =
  let annotated_type check_gpu_ty ty =
    let ty =
      validate_and_convert_ty ~allow_unique:local ~allow_owned_elements:local
        stmt_n tc ty
    in
    if in_device_code tc then check_gpu_ty stmt_n ty;
    ty
  in
  match (annotation, init) with
  | None, None -> type_error stmt_n "Must provide type or initial value."
  | Some ty, None ->
      let ty = annotated_type check_gpu_scalar ty in
      (create_default_init stmt_n tc ty, ty)
  | None, Some en -> type_exp ~allow_unique:local tc en enclosing_class
  | Some ty, Some en ->
      let ty = annotated_type (check_gpu_value tc) ty in
      let te, _ = type_exp_as ty tc en enclosing_class in
      (te, ty)

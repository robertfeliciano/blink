open Desugar_util
open Conversions
module Methods = Util.Constants.Methods
module Typed = Typing.Typed_ast
module Type_stmt = Typing.Type_stmt
module D = Desugared_ast
module A = Ast

let base_op = function
  | Typed.PluEq -> D.Add
  | Typed.MinEq -> D.Sub
  | Typed.TimEq -> D.Mul
  | Typed.DivEq -> D.Div
  | Typed.AtEq -> D.At
  | Typed.PowEq -> D.Pow
  | Typed.ModEq -> D.Mod
  | Typed.ShlEq -> D.Shl
  | Typed.LShrEq -> D.Lshr
  | Typed.AShrEq -> D.Ashr
  | Typed.BXorEq -> D.BXor
  | Typed.BAndEq -> D.BAnd
  | Typed.BOrEq -> D.BOr
  | Typed.Eq -> desugar_error "unreachable state"

let rec has_interface_field = function
  | Typed.InterfaceProj _ -> true
  | Typed.TupleProj (receiver, _, _) -> has_interface_field receiver
  | Typed.Tuple (elements, _) -> List.exists has_interface_field elements
  | Typed.Proj (receiver, _, _, _) -> has_interface_field receiver
  | Typed.Index (receiver, index, _, _) ->
      has_interface_field receiver || has_interface_field index
  | Typed.Call (callee, args, _, _) ->
      has_interface_field callee || List.exists has_interface_field args
  | Typed.Bop (_, left, right, _) ->
      has_interface_field left || has_interface_field right
  | Typed.Uop (_, value, _) | Typed.Cast (value, _) -> has_interface_field value
  | Typed.Conditional (test, yes, no, _) ->
      has_interface_field test || has_interface_field yes
      || has_interface_field no
  | _ -> false

(* Range and array loops advance after cleanup, on both fallthrough and
   continue. A nested while already owns its own continue targets. *)
let advance_loop step body =
  let rec insert tail = function
    | [] -> tail
    | [ D.Continue ] -> [ step; D.Continue ]
    | [ ((D.Break | D.Ret _) as exit) ] -> [ exit ]
    | D.If (cond, yes, no) :: rest ->
        let branch_tail = if rest = [] then tail else [] in
        let branch =
          D.If (cond, insert branch_tail yes, insert branch_tail no)
        in
        if rest = [] then [ branch ] else branch :: insert tail rest
    | stmt :: rest -> stmt :: insert tail rest
  in
  insert [ step ] body

let rec desugar_stmt (stmt : Typed.stmt) : D.stmt list =
  match stmt with
  | SLaunch launch ->
      let grid_setup, grid = desugar_launch_dimensions launch.grid in
      let block_setup, block = desugar_launch_dimensions launch.block in
      let arg_setup, arguments =
        List.map desugar_launch_operand launch.arguments |> flatten
      in
      let arguments =
        List.map2
          (fun exp (ty, transfer) -> (exp, convert_ty ty, transfer))
          arguments
          (List.combine launch.argument_types launch.buffer_transfers)
      in
      let location = Util.Range.string_of_range launch.location in
      grid_setup @ block_setup @ arg_setup
      @ [ D.GpuLaunch (launch.kernel, location, grid, block, arguments) ]
  | Destructure declarations ->
      List.concat_map (fun d -> desugar_stmt (Typed.Decl d)) declarations
  | Assn (lhs, op, rhs, t) when op <> Eq ->
      let op' = base_op op in
      let lhs_stmts, lhs' = desugar_exp ~lvalue:true lhs in
      let rhs_stmts, rhs' = desugar_exp ~rhs_assn:true rhs in
      let t' = convert_ty t in
      let value_stmts, previous =
        if has_interface_field lhs || rhs_stmts <> [] then
          let name = gensym "field_value" in
          ([ D.local_decl (name, t', lhs', true) ], D.Id (name, t'))
        else ([], lhs')
      in
      let bop = D.Bop (op', previous, rhs', t') in
      lhs_stmts @ value_stmts @ rhs_stmts @ [ Assn (lhs', bop, t') ]
  | Assn (lhs, _eq, rhs, t) ->
      let lhs_stmts, lhs' = desugar_exp ~lvalue:true lhs in
      let rhs_stmts, rhs' = desugar_exp rhs in
      let t' = convert_ty t in
      lhs_stmts @ rhs_stmts @ [ Assn (lhs', rhs', t') ]
  | If (cond, b1, b2) ->
      let cstmts, cond' = desugar_exp cond in
      let then_block = desugar_block b1 in
      let else_block = desugar_block b2 in
      cstmts @ [ If (cond', then_block, else_block) ]
  | For (iter, start, fin, incl, step, ty, body) ->
      let s_stmts, start' = desugar_exp start in
      let f_stmts, fin' = desugar_exp fin in
      let st_stmts, step' = desugar_exp step in
      let prelude, bounds =
        sequence_expressions
          [ (s_stmts, start'); (f_stmts, fin'); (st_stmts, step') ]
      in
      let start', fin', step' =
        match bounds with
        | [ start; finish; step ] -> (start, finish, step)
        | _ -> desugar_error "Range expression lost a bound."
      in
      let step_name = gensym "step" in
      let ty = convert_ty ty in
      let step_ = D.Id (step_name, ty) in
      let iter_ = D.Id (iter, ty) in
      let step_decl = D.local_decl (step_name, ty, step', true) in
      let iter_decl = D.local_decl (iter, ty, start', false) in
      let zero = get_zero ty in
      let up_to = if incl then D.Lte else Lt in
      let down_to = if incl then D.Gte else Gt in
      let create_cond cmp = D.Bop (cmp, iter_, fin', TBool) in
      let increment = D.Assn (iter_, Bop (Add, iter_, step_, ty), ty) in
      let body' = advance_loop increment (desugar_block body) in
      let step_dec =
        D.If
          ( Bop (Lt, step_, zero, TBool),
            [ While (create_cond down_to, body') ],
            [] )
      in
      let step_inc =
        D.If
          ( Bop (Gt, step_, zero, TBool),
            [ While (create_cond up_to, body') ],
            [ step_dec ] )
      in
      let zero_check =
        D.If
          ( Bop (Eqeq, step_, zero, TBool),
            [ SCall ("exit", [ Int ("1", TSigned Ti32) ]) ],
            [ step_inc ] )
      in
      prelude @ [ step_decl; iter_decl; zero_check ]
  | ForEach (kind, iter, collection, coll_ty, body) -> (
      let coll_stmts, coll' = desugar_exp collection in
      let cty = convert_ty coll_ty in
      match cty with
      | TRef (RArray (elem_ty, size)) as d_coll_ty ->
          let i_name = gensym "idx" in
          let c_name = gensym "arr" in
          let i32 = D.TInt (TSigned Ti32) in

          let arr_decl = D.local_decl (c_name, d_coll_ty, coll', true) in

          let idx_decl =
            D.local_decl (i_name, i32, D.Int ("0", TSigned Ti32), false)
          in

          let idx_id = D.Id (i_name, i32) in
          let arr_id = D.Id (c_name, d_coll_ty) in

          (* condition: idx < len(coll) *)
          let cond =
            D.Bop (Lt, idx_id, D.Int (string_of_int size, TSigned Ti32), TBool)
          in

          (* A borrowed iterator loads the same class pointer, with a fixed binding. *)
          let iter_setup =
            D.(
              local_decl
                ( iter,
                  elem_ty,
                  Index (arr_id, idx_id, elem_ty),
                  Option.is_some kind ))
          in

          (* incr idx *)
          let increment =
            D.(
              Assn (idx_id, Bop (Add, idx_id, Int ("1", TSigned Ti32), i32), i32))
          in

          let body' =
            iter_setup :: advance_loop increment (desugar_block body)
          in
          coll_stmts @ [ arr_decl; idx_decl; While (cond, body') ]
      | _ ->
          (* must be some kind of class that implements these methods *)
          (* TODO need to mangle these methods *)
          let cond = D.Call (Methods.hasNext, [], TBool) in
          let set_iter =
            (* todo check cty *)
            D.local_decl
              (iter, cty, D.Call (Methods.iterate, [ coll' ], cty), false)
          in
          let body' = set_iter :: desugar_block body in
          coll_stmts @ [ While (cond, body') ])
  | While (cond, body) ->
      let cstmts, cond' = desugar_exp cond in
      let body' = desugar_block body in
      [ lower_while cstmts cond' body' ]
  | SCall (InterfaceMethod (receiver, slot, _), args, types, ret) ->
      let setup, receiver, args =
        desugar_interface_application receiver args types
      in
      setup @ [ D.InterfaceSCall (receiver, slot, args, convert_ret_ty ret) ]
  | SCall (Proj (inst, pname, cname, _t), args, types, ret) ->
      let setup, name, args =
        desugar_method_application inst pname cname args types ret
      in
      setup @ [ D.SCall (name, args) ]
  | SCall (fn, args, tys, _ret) -> (
      let tys' = List.map convert_ty tys in
      let sf, fn' = desugar_exp fn in
      let sa, args' = List.map desugar_exp args |> sequence_expressions in
      match fn' with
      | D.Id (fname, _fn_ty) -> sf @ sa @ [ D.SCall (fname, args') ]
      | _ ->
          let fn_store = gensym "Fn" in
          let fn_ty = D.TRef (RFun (tys', RetVoid)) in
          let tmp_decl = D.local_decl (fn_store, fn_ty, fn', false) in
          sf @ [ tmp_decl ] @ sa @ [ D.SCall (fn_store, args') ])
  | UniqueDecl v | Decl v ->
      let estmts, v' = desugar_vdecl v in
      estmts @ [ Decl v' ]
  | Ret eo -> (
      match eo with
      | None -> [ Ret None ]
      | Some e ->
          let estmts, e' = desugar_exp e in
          estmts @ [ Ret (Some e') ])
  | Break -> [ Break ]
  | Continue -> [ Continue ]
  | Drop es | Free es ->
      let sa, des = List.map desugar_exp es |> sequence_expressions in
      sa @ [ Free des ]

and desugar_launch_operand exp =
  (* Keep evaluation and setup together, including host calls that mutate state. *)
  let setup, value = desugar_exp exp in
  let name = gensym "launch_operand" in
  let ty = expression_ty value in
  (setup @ [ D.local_decl (name, ty, value, true) ], D.Id (name, ty))

and desugar_launch_dimensions (dimensions : Typed.launch_dimensions) =
  let setup, input = desugar_launch_operand dimensions.input in
  let lower_axis = function
    | Typed.Default_axis -> D.Default_axis
    | Typed.Fixed_axis size -> D.Fixed_axis (Z.to_string size)
    | Typed.Checked_axis (ty, location) ->
        D.Checked_axis (convert_int_ty ty, Util.Range.string_of_range location)
  in
  let x, y, z = dimensions.axes in
  (setup, (input, List.map lower_axis [ x; y; z ]))

and desugar_vdecl ?(constant = false) (id, ty, storage, is_const) :
    D.stmt list * D.vdecl =
  let setup, storage =
    match storage with
    | Util.Gpu.Initialized exp ->
        let setup, value = desugar_exp ~constant ~rhs_assn:true exp in
        (setup, Util.Gpu.Initialized value)
    | Block_shared -> ([], Block_shared)
  in
  (setup, (id, convert_ty ty, storage, is_const))

and desugar_exp ?(rhs_assn = false) ?(lvalue = false) ?(constant = false)
    (e : Typed.exp) : D.stmt list * D.exp =
  match e with
  | Bool b -> ([], D.Bool b)
  | Int (i, ity) -> ([], D.Int (Z.to_string i, convert_int_ty ity))
  | Char c -> ([], D.Char c)
  | Float (f, fty) -> ([], D.Float (f, convert_float_ty fty))
  | Null t -> ([], D.Null (TRef (convert_ref_ty t)))
  | Str s -> ([], D.Str s)
  | Borrow (_, value, _) | Move (value, _) -> desugar_exp value
  | OwnerRead (id, t, _) | Id (id, t) -> ([], D.Id (id, convert_ty t))
  | Gpu_builtin builtin ->
      ([], D.Gpu_builtin (builtin, convert_ty (Typed.gpu_builtin_type builtin)))
  | Bop (op, e1, e2, ty) -> (
      let setup, operands =
        sequence_expressions [ desugar_exp e1; desugar_exp e2 ]
      in
      match operands with
      | [ left; right ] ->
          (setup, D.Bop (convert_binop op, left, right, convert_ty ty))
      | _ -> desugar_error "Binary expression lost an operand.")
  | Uop (op, e, ty) ->
      let s, e' = desugar_exp e in
      (s, D.Uop (convert_unop op, e', convert_ty ty))
  | Index (arr, idx, ty, iter_ty) -> (
      let freeze =
        lvalue || is_lvalue arr || has_interface_field arr
        || has_interface_field idx
      in
      let sa, arr' =
        if freeze then
          let stmts_arr, d_arr = desugar_exp arr in
          let lvalue_typ = convert_ty iter_ty in
          let tmp_id = gensym "lval" in
          let tmp_decl = D.local_decl (tmp_id, lvalue_typ, d_arr, true) in
          (stmts_arr @ [ tmp_decl ], D.Id (tmp_id, lvalue_typ))
        else desugar_exp arr
      in
      let si, idx' = desugar_exp idx in
      if freeze then
        let name = gensym "field_index" in
        let idx_ty = expression_ty idx' in
        ( sa @ si @ [ D.local_decl (name, idx_ty, idx', true) ],
          D.Index (arr', D.Id (name, idx_ty), convert_ty ty) )
      else
        let setup, operands = sequence_expressions [ (sa, arr'); (si, idx') ] in
        match operands with
        | [ receiver; index ] ->
            (setup, D.Index (receiver, index, convert_ty ty))
        | _ -> desugar_error "Index expression lost an operand.")
  | Tuple (elems, ty) ->
      let lower_element element =
        let setup, value = desugar_exp ~constant element in
        if constant then (setup, value)
        else
          let ty = expression_ty value in
          let name = gensym "tuple_element" in
          (setup @ [ D.local_decl (name, ty, value, true) ], D.Id (name, ty))
      in
      let setup, elems = List.map lower_element elems |> flatten in
      (setup, D.Tuple (elems, convert_ty ty))
  | TupleProj (value, index, ty) ->
      let ss, value = desugar_exp value in
      (ss, D.TupleProj (value, index, convert_ty ty))
  | Array (elems, ty, on_heap) ->
      let ss, elems' = List.map desugar_exp elems |> sequence_expressions in
      (ss, D.Array (elems', convert_ty ty, on_heap))
  | InterfaceCast (receiver, cname, iname) ->
      let ss, receiver = desugar_exp receiver in
      (ss, D.InterfaceCast (receiver, cname, iname))
  | InterfaceProj (receiver, slot, ty) ->
      let setup, receiver = desugar_exp receiver in
      let receiver_ty = expression_ty receiver in
      let name = gensym "interface_receiver" in
      ( setup @ [ D.local_decl (name, receiver_ty, receiver, true) ],
        D.InterfaceProj (D.Id (name, receiver_ty), slot, convert_ty ty) )
  | InterfaceMethod _ -> desugar_error "Interface method value requires a call."
  | Call (InterfaceMethod (receiver, slot, _), args, types, ty) ->
      let setup, receiver, args =
        desugar_interface_application receiver args types
      in
      (setup, D.InterfaceCall (receiver, slot, args, convert_ty ty))
  | Cast (e, ty) ->
      let s, e' = desugar_exp e in
      (s, D.Cast (e', convert_ty ty))
  | Proj (inst, field, cname, t) ->
      let s, inst' =
        if lvalue || is_lvalue inst || has_interface_field inst then
          let stmts_inst, d_inst = desugar_exp inst in
          let lvalue_typ = D.TRef (RClass cname) in
          let tmp_id = gensym "lval" in
          let tmp_decl = D.local_decl (tmp_id, lvalue_typ, d_inst, true) in
          (stmts_inst @ [ tmp_decl ], D.Id (tmp_id, lvalue_typ))
        else desugar_exp inst
      in
      (s, D.Proj (inst', field, convert_ty t))
  | ObjInit (cn, fields) ->
      (* Closure conversion processes declarations, but not object fields.
         Freeze every initializer in source order so nested callbacks are
         converted and later setup cannot run before an earlier field value. *)
      let setups, fields =
        List.split
          (List.map
             (fun (field, value) ->
               let setup, value = desugar_exp value in
               let ty = expression_ty value in
               let name = gensym "field_init" in
               ( setup @ [ D.local_decl (name, ty, value, true) ],
                 (field, D.Id (name, ty)) ))
             fields)
      in
      (List.concat setups, D.ObjInit (cn, fields))
  | Call (Proj (inst, pname, cname, _t), args, tys, ty) ->
      (* desugar instance method call: inst.method(a,b) → method(inst,a,b) *)
      let setup, name, args =
        desugar_method_application inst pname cname args tys (RetVal ty)
      in
      (setup, D.Call (name, args, convert_ty ty))
  | Call (fn, args, tys, ty) -> (
      let ty' = convert_ty ty in
      let tys' = List.map convert_ty tys in
      let sf, fn' = desugar_exp fn in
      let sa, args' = List.map desugar_exp args |> sequence_expressions in
      match fn' with
      | D.Id (name, D.TRef (RClass class_name)) when name = class_name ->
          (* Typing synthesizes this callee for a typed default initializer.
             Constructors are emitted as methods, not bare class symbols. *)
          let constructor =
            mangle_name ~enclosing_class:class_name name tys' (RetVal ty')
          in
          (sf @ sa, D.Call (constructor, args', ty'))
      | D.Id (fname, _t) -> (sf @ sa, D.Call (fname, args', ty'))
      | _ ->
          (* will expand chained calls: 
        ```
        let x = func(args)(moreArgs)
        ```
        becomes
        ```
        let tmpFn0 = func(args)
        let x = tmpFn0(moreArgs)
        ```
        and something like: 
        ```
        let y = arr[12](args)
        ```
        becomes
        ```
        let tmpFn1 = arr[12]
        let y = tmpFn1(args)
        ```

        we dont have to mangle these as they are locally defined functions, i.e. lambdas in a way
        *)
          let fn_store = gensym "Fn" in
          let fn_ty = D.TRef (RFun (tys', RetVal ty')) in
          let tmp_decl = D.local_decl (fn_store, fn_ty, fn', false) in
          (sf @ [ tmp_decl ] @ sa, D.Call (fn_store, args', ty')))
  | Lambda (scope, args, ret_ty, body) ->
      let converted_args = List.map (fun (i, t) -> (i, convert_ty t)) args in
      let converted_ret = convert_ret_ty ret_ty in
      let desugared_body = desugar_block body in
      let ls, scope' = List.map desugar_exp scope |> flatten in
      let s =
        List.map
          (fun v ->
            match v with
            | D.Id (i, t) -> (i, t)
            | _ ->
                desugar_error "currently only accept varnames for lambda scope")
          scope'
      in
      (* rhs_assn prevents duplication of lambdas when they are on rhs of vdecl or assn 
        it just lifts them to a new variable when they are raw lambdas in calls
      *)
      if rhs_assn then
        (ls, Lambda (s, converted_args, converted_ret, desugared_body))
      else
        (* need to create a temporary declaration *)
        let tmp_lambda = gensym "lambda" in
        let new_lambda =
          D.Lambda (s, converted_args, converted_ret, desugared_body)
        in
        let lty = D.TRef (RFun (List.map snd converted_args, converted_ret)) in
        let ldecl = D.local_decl (tmp_lambda, lty, new_lambda, true) in
        (ls @ [ ldecl ], Id (tmp_lambda, lty))
  | Conditional (cond, when_true, when_false, ty) ->
      let cond_stmts, cond' = desugar_exp cond in
      let true_stmts, when_true' = desugar_exp ~rhs_assn when_true in
      let false_stmts, when_false' = desugar_exp ~rhs_assn when_false in
      ( cond_stmts,
        D.Conditional
          ( cond',
            (true_stmts, when_true'),
            (false_stmts, when_false'),
            convert_ty ty ) )

and desugar_method_application receiver name cname args types ret =
  let setup, args =
    sequence_expressions (desugar_exp receiver :: List.map desugar_exp args)
  in
  let name =
    mangle_name ~enclosing_class:cname name
      (D.TRef (RClass cname) :: List.map convert_ty types)
      (convert_ret_ty ret)
  in
  (setup, name, args)

and desugar_interface_application receiver args types =
  (* Freeze each value before closure conversion can hoist a later argument's
     setup. Full calls preserve receiver-first, left-to-right evaluation. *)
  let setup, receiver = desugar_exp receiver in
  let receiver_ty = expression_ty receiver in
  let receiver_name = gensym "interface_receiver" in
  let arguments =
    List.map2
      (fun arg ty ->
        let setup, value = desugar_exp arg in
        let ty = convert_ty ty in
        let name = gensym "interface_arg" in
        (setup @ [ D.local_decl (name, ty, value, true) ], (name, ty)))
      args types
  in
  let argument_setup, bindings = List.split arguments in
  ( setup
    @ [ D.local_decl (receiver_name, receiver_ty, receiver, true) ]
    @ List.concat argument_setup,
    D.Id (receiver_name, receiver_ty),
    List.map (fun (name, ty) -> D.Id (name, ty)) bindings )

and desugar_block (b : Typed.block) : D.block = List.concat_map desugar_stmt b

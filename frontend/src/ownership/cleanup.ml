open Typing.Typed_ast
module Names = Set.Make (String)

let has_destructor (c : cdecl) =
  List.exists
    (fun (m : fdecl) -> m.fname = Util.Constants.Methods.drop)
    c.methods

let collect classes =
  List.fold_left
    (fun names (c : cdecl) ->
      if
        has_destructor c
        || List.exists
             (fun (f : field) -> Typing.Type_util.is_unique f.ftyp)
             c.fields
      then Names.add c.cname names
      else names)
    Names.empty classes

(* Scalar arrays and classes without a destructor or owned fields can be freed directly. *)
let cleanup_name classes = function
  | TUnique (TRef (RClass cname)) when Names.mem cname classes ->
      Some ("$drop." ^ cname)
  | _ -> None

let drop classes ty value =
  match cleanup_name classes ty with
  | Some name ->
      let fn = Id (name, TRef (RFun ([ ty ], RetVoid))) in
      SCall (fn, [ value ], [ ty ], RetVoid)
  | None -> Drop [ value ]

let helper classes (c : cdecl) =
  let ty = TUnique (TRef (RClass c.cname)) in
  Option.map
    (fun fname ->
      let self = Id ("this", ty) in
      (* Prepending in declaration order puts the last child first. The final
       drop frees just the parent's storage, without calling this helper again. *)
      let body =
        List.fold_left
          (fun acc (field : field) ->
            if Typing.Type_util.is_unique field.ftyp then
              let value = Proj (self, field.fieldName, c.cname, field.ftyp) in
              drop classes field.ftyp value :: acc
            else acc)
          [ Drop [ self ]; Ret None ]
          c.fields
      in
      (* The user method returns here, even on an early return, so it
         cannot bypass field destruction or the final free. *)
      let body =
        if has_destructor c then
          let method_ty = TRef (RFun ([], RetVoid)) in
          let destructor =
            Proj (self, Util.Constants.Methods.drop, c.cname, method_ty)
          in
          SCall (destructor, [], [], RetVoid) :: body
        else body
      in
      {
        origins = [];
        annotations = [];
        execution_space = Util.Gpu.Host;
        fname;
        args = [ (ty, "this") ];
        frtyp = RetVoid;
        body;
        inline = false;
      })
    (cleanup_name classes ty)

open Typing.Typed_ast
open Typing.Type_util
module Names = Set.Make (String)
module Helpers = Map.Make (String)

type context = { classes : Names.t; mutable aggregates : fdecl Helpers.t }

let has_destructor (c : cdecl) =
  List.exists
    (fun (m : fdecl) -> m.fname = Util.Constants.Methods.drop)
    c.methods

let collect classes =
  let classes =
    List.fold_left
      (fun names (c : cdecl) ->
        if
          has_destructor c
          || List.exists (fun (f : field) -> contains_owner f.ftyp) c.fields
        then Names.add c.cname names
        else names)
      Names.empty classes
  in
  { classes; aggregates = Helpers.empty }

let helper fname ty body =
  {
    origins = [];
    annotations = [];
    execution_space = Util.Gpu.Host;
    fname;
    args = [ (ty, "this") ];
    frtyp = RetVoid;
    body = body (Id ("this", ty)) @ [ Ret None ];
    inline = false;
    pure = false;
  }

let call name ty value =
  let fn = Id (name, TRef (RFun ([ ty ], RetVoid))) in
  SCall (fn, [ value ], [ ty ], RetVoid)

(* A helper consumes its argument once, even for discarded call results.
   Aggregate shapes are finite. Recursion through a class uses its named helper. *)
let rec drop ctx ty value =
  let aggregate body =
    let name = "$drop.aggregate." ^ Typing.Generic_types.encode_ty ty in
    (if not (Helpers.mem name ctx.aggregates) then
       let fn = helper name ty body in
       ctx.aggregates <- Helpers.add name fn ctx.aggregates);
    call name ty value
  in
  match ty with
  | TUnique (TRef (RClass cname)) when Names.mem cname ctx.classes ->
      call ("$drop." ^ cname) ty value
  | TTuple types ->
      aggregate (fun self ->
          List.mapi (fun i t -> (t, TupleProj (self, i, t))) types
          |> children ctx [])
  | TUnique (TRef (RArray (element, length)) as array)
  | (TRef (RArray (element, length)) as array)
    when contains_owner element ->
      aggregate (fun self ->
          let index = "%index" in
          let int_ty = TSigned Ti64 in
          let int n = Int (Z.of_int n, int_ty) in
          let i = Id (index, TInt int_ty) in
          let item = Index (self, i, element, array) in
          let loop =
            For
              ( index,
                int (length - 1),
                int 0,
                true,
                int (-1),
                TInt int_ty,
                [ drop ctx element item ] )
          in
          if stack_owner ty then [ loop ] else [ loop; Drop [ self ] ])
  | _ -> Drop [ value ]

(* Prepending in declaration order destroys the last child first. *)
and children ctx tail fields =
  List.fold_left
    (fun acc (ty, value) ->
      if contains_owner ty then drop ctx ty value :: acc else acc)
    tail fields

let helpers ctx classes =
  let class_helper (c : cdecl) =
    if not (Names.mem c.cname ctx.classes) then None
    else
      let ty = TUnique (TRef (RClass c.cname)) in
      Some
        (helper ("$drop." ^ c.cname) ty (fun self ->
             let body =
               List.map
                 (fun (f : field) ->
                   (f.ftyp, Proj (self, f.fieldName, c.cname, f.ftyp)))
                 c.fields
               |> children ctx [ Drop [ self ] ]
             in
             if has_destructor c then
               let method_ty = TRef (RFun ([], RetVoid)) in
               let destructor =
                 Proj (self, Util.Constants.Methods.drop, c.cname, method_ty)
               in
               SCall (destructor, [], [], RetVoid) :: body
             else body))
  in
  let functions = List.filter_map class_helper classes in
  functions @ List.map snd (Helpers.bindings ctx.aggregates)

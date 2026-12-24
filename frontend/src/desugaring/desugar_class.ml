open Typing.Typed_ast
open Desugar_stmt
open Desugar_util
open Conversions

(* open Desugar_util *)
module D = Desugared_ast

let desugar_method (m : fdecl) (cname : id) : D.fdecl =
  let desugared_body = List.map desugar_stmt m.body |> List.flatten in
  let desugared_args =
    if m.fname <> cname then
      (D.TRef (RClass cname), "this")
      :: List.map (fun (t, i) -> (convert_ty t, i)) m.args
    else []
  in
  let dfrtyp = convert_ret_ty m.frtyp in
  let mangled_name =
    mangle_name ~enclosing_class:cname m.fname
      (List.map fst desugared_args)
      dfrtyp
  in
  {
    annotations = List.map desugar_annotation m.annotations;
    frtyp = dfrtyp;
    fname = mangled_name;
    args = desugared_args;
    body = desugared_body;
    inline = m.inline;
  }

let desugar_fields fs : D.field list =
  List.map
    (fun { fieldName; ftyp; init } ->
      let stmts, init' = desugar_exp init in
      D.
        {
          prelude = stmts;
          fieldName;
          ftyp = convert_ty ftyp;
          init = Some init';
        })
    fs

let desugar_class_layout (c : cdecl) : D.cdecl =
  let fields =
    List.map
      (fun ({ fieldName; ftyp; _ } : field) ->
        D.{ prelude = []; fieldName; ftyp = convert_ty ftyp; init = None })
      c.fields
  in
  D.{ cname = c.cname; fields; annotations = []; impls = [] }

let desugar_class ~impls (c : cdecl) : D.fdecl list * D.cdecl =
  let desugared_methods =
    List.map (fun m -> desugar_method m c.cname) c.methods
  in
  ( desugared_methods,
    {
      cname = c.cname;
      fields = desugar_fields c.fields;
      annotations = List.map desugar_annotation c.annotations;
      impls;
    } )

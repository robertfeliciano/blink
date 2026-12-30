open Logic
module T = Typing.Typed_ast
module U = Typing.Type_util

type expression = {
  value : term;
  inputs : (T.id * T.refined_type) list;
  definitions : (T.id * term Ast.node) list;
}

exception Unsupported of string

let binary op x y =
  match op with
  | T.Add -> Add (x, y)
  | Sub -> Sub (x, y)
  | Mul -> Mul (x, y)
  | Div -> Div (x, y)
  | Mod -> Rem (x, y)
  | _ -> raise (Unsupported "Unsupported integer expression in refinement.")

(* Lookup also yields the scope in which the initializer was typed. In
   particular, a later iterator cannot change an earlier definition. *)
let rec lookup name = function
  | [] -> None
  | (id, local) :: rest ->
      if name = id then Some (local, rest) else lookup name rest

let translate (site : T.scoped_expression) =
  let inputs = ref [] and definitions = ref [] in
  let cache = Hashtbl.create 8 in
  let unsupported () =
    raise
      (Unsupported
         "A refined local requires a compile-time integer initializer, a \
          refined constant, or supported immutable integer arithmetic.")
  in
  let rec term scope = function
    | T.Int (n, base) -> (Int n, base)
    | Char c -> (Int (U.char_value c), T.TUnsigned Tu8)
    | Id (id, TInt _) -> local scope id
    | Cast (expr, TInt dest) as cast -> (
        let value, base = term scope expr in
        let lo, hi = U.integer_bounds base in
        if U.fits_in_int_ty lo dest && U.fits_in_int_ty hi dest then
          (value, base)
        else
          (* A narrowing conversion invalidates symbolic facts. Only use
             the exact converted value if the initializer is known. *)
          let lookup id =
            Option.bind (List.assoc_opt id scope) (fun l -> l.T.integer)
          in
          match U.integer_constant ~lookup cast with
          | Some n -> (Int n, dest)
          | None -> unsupported ())
    | Uop (Neg, x, TInt (TSigned _ as base)) ->
        let value, _ = term scope x in
        (Neg value, base)
    | Bop (op, a, b, TInt base) ->
        let x, _ = term scope a in
        let y, _ = term scope b in
        (binary op x y, base)
    | _ -> unsupported ()
  and local scope id =
    match lookup id scope with
    | Some ({ T.definition = Some expr; refined; _ }, outer) -> (
        (* Resolve the binding before consulting the cache. An iterator
           may hide a constant referenced by another definition. *)
        match Hashtbl.find_opt cache id with
        | Some result -> result
        | None ->
            let value, base = term outer expr.elt in
            let define base =
              definitions := (id, { expr with elt = value }) :: !definitions;
              (Var id, base)
            in
            let result =
              match (refined, value) with
              | Some ty, _ ->
                  (* Keep the initializer equation alongside the declared
                     predicates, even when the initializer is a literal or copy. *)
                  inputs := (id, ty) :: !inputs;
                  define ty.base
              | None, (Int _ | Var _) -> (value, base)
              | None, _ -> define base
            in
            Hashtbl.add cache id result;
            result)
    | _ -> unsupported ()
  in
  try
    let value, _ = term site.scope site.source.elt in
    Ok { value; inputs = List.rev !inputs; definitions = List.rev !definitions }
  with Unsupported msg -> Error msg

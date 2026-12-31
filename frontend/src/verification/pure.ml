open Symbolic
module T = Typing.Typed_ast

type functions = (T.id, T.fdecl) Hashtbl.t

let collect (T.Prog (_, definitions, _, _, _, _)) =
  let functions = Hashtbl.create 16 in
  List.iter
    (fun (fn : T.fdecl) -> if fn.pure then Hashtbl.add functions fn.fname fn)
    definitions;
  functions

(* Arguments and initializers run even when the result ignores their value. *)
let strict (Value (_, expr, _)) (Value (sort, body, known) as result) =
  match Logic.definedness expr with
  | [] -> result
  | facts -> Value (sort, Logic.Require (facts, body), known)

let rec call functions name _ty args =
  match Hashtbl.find_opt functions name with
  | Some fn -> expand functions fn (Lazy.force args)
  | None -> unsupported ()

and expand functions (fn : T.fdecl) args =
  let eval env =
    translate ~call:(call functions) (fun id -> List.assoc id env)
  in
  (* Both arms share the rest of the enclosing block, in its original scope.
     A return bypasses that continuation, including any unsafe expressions. *)
  let rec block env stmts next =
    match stmts with
    | [] -> Lazy.force next
    | T.Ret (Some expr) :: _ -> eval env expr
    | T.Decl (id, _, Util.Gpu.Initialized init, true) :: rest ->
        let value = eval env init in
        strict value (block ((id, value) :: env) rest next)
    | T.If (test, yes, no) :: rest ->
        let guard = boolean (eval env test) in
        let tail = lazy (block env rest next) in
        conditional guard (block env yes tail) (block env no tail)
    | _ -> unsupported ()
  in
  let env = List.map2 (fun (_, id) value -> (id, value)) fn.args args in
  List.fold_right strict args (block env fn.body (lazy (unsupported ())))

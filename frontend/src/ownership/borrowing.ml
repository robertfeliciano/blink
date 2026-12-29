open Typing.Typed_ast

exception Error of string

let error loc message =
  raise (Error (Typing.Type_util.format_error loc message))

(* A place is rooted in an owner or a borrowed binding.
   Different fields and literal indices are disjoint. A dynamic index may
   name any element of the same array. *)
type place = { path : string list; ty : ty; loc : Util.Range.t }

let place exp =
  let rec walk fields = function
    | OwnerRead (name, ty, loc) -> Some { path = name :: fields; ty; loc }
    | Proj (base, field, _, _) -> walk (field :: fields) base
    | TupleProj (base, i, _) ->
        walk (("[" ^ string_of_int i ^ "]") :: fields) base
    | Index (base, index, _, _) ->
        let key =
          match index with Int (n, _) -> "[" ^ Z.to_string n ^ "]" | _ -> "[]"
        in
        walk (key :: fields) base
    | _ -> None
  in
  walk [] exp

let rec prefix a b =
  match (a, b) with
  | [], _ -> true
  | x :: xs, y :: ys -> (x = y || x = "[]" || y = "[]") && prefix xs ys
  | _ -> false

let overlaps a b = prefix a b || prefix b a

(* Loans last for the remainder of a call or the body of a loop. Held
   addresses protect a pending store, index calculation or array loop from
   having its backing object replaced by a nested call. *)
type scope = {
  active : (Ast.borrow_kind * string list) list;
  held : string list list;
  iterated : string list list;
}

let empty = { active = []; held = []; iterated = [] }

let protect scope exp =
  match place exp with
  | None -> scope
  | Some p -> { scope with held = p.path :: scope.held }

let show_path path =
  let append base part =
    if part = "[]" then base ^ "[_]"
    else if base = "" || String.starts_with ~prefix:"[" part then base ^ part
    else base ^ "." ^ part
  in
  List.fold_left append "" path

let check_conflict scope loc path kind =
  List.iter
    (fun (previous, other) ->
      if (kind = Ast.Mutable || previous = Ast.Mutable) && overlaps path other
      then
        error loc
          ("Conflicting access to " ^ show_path path ^ " while "
         ^ show_path other ^ " is borrowed."))
    scope.active

let check_write p =
  match p.ty with
  | TBorrow (ReadOnly, _) ->
      error p.loc "Cannot mutate through a read-only borrow. Use &mut."
  | _ -> ()

let check_read scope exp =
  if scope.active <> [] then
    Option.iter
      (fun p -> check_conflict scope p.loc p.path Ast.ReadOnly)
      (place exp)

let check_transfer scope loc path =
  check_conflict scope loc path Ast.Mutable;
  if List.exists (prefix path) scope.iterated then
    error loc
      ("Cannot move or replace " ^ show_path path ^ " while iterating over it.")

let borrow ?(element = false) scope kind value loc =
  match place value with
  | None -> error loc "A borrow requires a named owner or borrowed binding."
  | Some p ->
      (* The iterator is a separate access path. Protect the original element
         against aliases through any index until the body exits. *)
      let path = if element then p.path @ [ "[]" ] else p.path in
      check_conflict scope loc path kind;
      if kind = Ast.Mutable then (
        check_write p;
        if
          List.exists (prefix path) scope.iterated
          || List.exists (prefix path) scope.held
        then
          error loc
            "Cannot mutably borrow an object while its storage is in use.");
      { scope with active = (kind, path) :: scope.active }

let iterate scope kind exp =
  match kind with
  | Some { Ast.elt; loc } -> borrow ~element:true scope elt exp loc
  | None -> (
      match place exp with
      | None -> scope
      | Some p ->
          check_conflict scope p.loc p.path Ast.ReadOnly;
          { scope with iterated = p.path :: scope.iterated })

(* The outer scope is restored by the caller when this fold returns.
   Inner calls inherit earlier arguments, never loans from a completed call. *)
let arguments evaluate scope owners args =
  let step (owners, scope) = function
    | Borrow (kind, value, loc) ->
        let owners, value = evaluate scope true owners value in
        let scope = borrow scope kind value loc in
        ((owners, scope), Borrow (kind, value, loc))
    | arg ->
        let owners, arg = evaluate scope false owners arg in
        ((owners, scope), arg)
  in
  let (owners, _), args = List.fold_left_map step (owners, scope) args in
  (owners, args)

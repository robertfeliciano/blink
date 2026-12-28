open Typed_ast
open Type_util

let unique_signature args ret =
  List.exists (function TUnique _, _ -> true | _ -> false) args
  || match ret with RetVal (TUnique _) -> true | _ -> false

let lookup tc name =
  match Tctxt.lookup_local_option name tc with
  | Some ((TUnique _ as ty), _) -> Some ty
  | _ -> None

(* A nested access keeps its named owner live through the final load or
   store. Array iteration also pins every owner along the path to the array. *)
let owner_path exp =
  let rec path fields = function
    | OwnerRead (name, _, loc) -> Some (name, loc, fields)
    | Proj (base, field, _, _) -> path (field :: fields) base
    | Index (base, _, _, _) -> path fields base
    | _ -> None
  in
  path [] exp

let check_transfer ?(fields = []) (tc : Tctxt.t) node name =
  let rec prefix path iterated =
    match (path, iterated) with
    | [], _ -> true
    | x :: xs, y :: ys -> x = y && prefix xs ys
    | _ -> false
  in
  let path = name :: fields in
  if List.exists (prefix path) tc.iterated_owners then
    type_error node
      ("Cannot move or replace " ^ String.concat "." path
     ^ " while iterating over it.")

let reject_owner tc node name message =
  match Tctxt.lookup_option name tc with
  | Some (TUnique _, _) ->
      type_error node ("Unique owner " ^ name ^ " " ^ message)
  | _ -> ()

(* Check concrete expressions in evaluation order. In particular, generic
   inference may type an argument several times without consuming it. *)
type status = Live | Moved of Util.Range.t | Maybe of Util.Range.t
type owner = { name : id; ty : ty; depth : int; status : status }

let bind depth owners (ty, name) =
  match ty with
  | TUnique _ -> { name; ty; depth; status = Live } :: owners
  | _ -> owners

let error loc = type_error Ast.{ elt = (); loc }
let binding owners name = List.find (fun owner -> owner.name = name) owners

let set_status owners name status =
  List.map (fun o -> if o.name = name then { o with status } else o) owners

let require_live owners name loc =
  let owner = binding owners name in
  match owner.status with
  | Live -> ()
  | Moved at | Maybe at ->
      let what =
        match owner.status with Maybe _ -> "possibly moved" | _ -> "moved"
      in
      error loc
        ("Use of " ^ what ^ " owner " ^ name ^ ". Moved at "
        ^ Util.Range.string_of_range at
        ^ ".")

let check_base owners exp =
  Option.iter
    (fun (name, loc, _) -> require_live owners name loc)
    (owner_path exp)

let rec evaluate ?(allow_move = true) owners exp =
  let eval = evaluate ~allow_move in
  let many = List.fold_left eval in
  match exp with
  | OwnerRead (name, _, loc) ->
      require_live owners name loc;
      owners
  | Move (name, _, loc) ->
      require_live owners name loc;
      if not allow_move then
        error loc
          "Cannot move an owner in a conditional expression or range bound.";
      set_status owners name (Moved loc)
  | Call (fn, args, _, _) -> many (eval owners fn) args
  | Index (base, index, _, _) ->
      let after = eval (eval owners base) index in
      (* The element is accessed only after evaluating its index. *)
      check_base after base;
      after
  | Bop (_, a, b, _) -> eval (eval owners a) b
  | Uop (_, v, _)
  | Cast (v, _)
  | Proj (v, _, _, _)
  | InterfaceCast (v, _, _)
  | InterfaceMethod (v, _, _)
  | InterfaceProj (v, _, _)
  | TupleProj (v, _, _) ->
      eval owners v
  | Tuple (vs, _) | Array (vs, _, _) -> many owners vs
  | ObjInit (_, fields) -> many owners (List.map snd fields)
  | Conditional (cond, yes, no, _) ->
      let owners = eval owners cond in
      ignore (evaluate ~allow_move:false owners yes);
      ignore (evaluate ~allow_move:false owners no);
      owners
  | Lambda _ | Bool _ | Int _ | Float _ | Char _ | Str _ | Id _ | Null _
  | Gpu_builtin _ ->
      owners

let slot owner = Id (owner.name, owner.ty)

let empty owner =
  match owner.ty with TUnique (TRef ref_ty) -> Null ref_ty | _ -> assert false

let clear owner = Assn (slot owner, Eq, empty owner, owner.ty)

(* Only reachable predecessors contribute. Preserve a move location for
   diagnostics, and keep the first one when the state is already stable. *)
let merge left right =
  List.map2
    (fun a b ->
      match (a.status, b.status) with
      | Maybe _, _ | Live, Live | Moved _, Moved _ -> a
      | _, Maybe at | Live, Moved at | Moved at, Live ->
          { a with status = Maybe at })
    left right

let incoming prior state =
  match prior with None -> state | Some previous -> merge previous state

(* A moved slot still holds the old pointer. Clear it on the edge that
   reaches a possibly-live state, before any guarded cleanup can see it. *)
let clears source target =
  List.fold_right2
    (fun owner dest tail ->
      match (owner.status, dest.status) with
      | Moved _, Maybe _ -> clear owner :: tail
      | _ -> tail)
    source target []

let join (yes, y) (no, n) =
  match (y, n) with
  | None, reachable | reachable, None -> (yes, no, reachable)
  | Some left, Some right ->
      let joined = merge left right in
      (yes @ clears left joined, no @ clears right joined, Some joined)

(* Only owning classes need a helper. Leaf objects and scalar arrays use
   the existing direct free, including when reached through a field. *)
let cleanup_name tc = function
  | TUnique (TRef (RClass cname)) -> (
      match Tctxt.lookup_class_option cname tc with
      | Some (fields, _) when has_owned_fields fields -> Some ("$drop." ^ cname)
      | _ -> None)
  | _ -> None

let drop tc ty value =
  match cleanup_name tc ty with
  | Some name ->
      let fn = Id (name, TRef (RFun ([ ty ], RetVoid))) in
      SCall (fn, [ value ], [ ty ], RetVoid)
  | None -> Drop [ value ]

let cleanup_function tc (c : cdecl) =
  let ty = TUnique (TRef (RClass c.cname)) in
  Option.map
    (fun fname ->
      let self = Id ("this", ty) in
      (* Prepending in declaration order puts the last child first. The final
       drop frees just the parent's storage, without calling this helper again. *)
      let body =
        List.fold_left
          (fun acc (field : field) ->
            if is_unique field.ftyp then
              let value = Proj (self, field.fieldName, c.cname, field.ftyp) in
              drop tc field.ftyp value :: acc
            else acc)
          [ Drop [ self ]; Ret None ]
          c.fields
      in
      {
        annotations = [];
        execution_space = Util.Gpu.Host;
        fname;
        args = [ (ty, "this") ];
        frtyp = RetVoid;
        body;
        inline = false;
      })
    (cleanup_name tc ty)

let drops tc owners =
  List.fold_right
    (fun owner tail ->
      let value = slot owner in
      match owner.status with
      | Moved _ -> tail
      | Live -> (
          match (drop tc owner.ty value, tail) with
          | Drop [ v ], Drop vs :: rest -> Drop (v :: vs) :: rest
          | stmt, _ -> stmt :: tail)
      | Maybe _ ->
          If
            ( Bop (Neq, value, empty owner, TBool),
              [ drop tc owner.ty value ],
              [] )
          :: tail)
    owners []

let save prefix ty value =
  let name = fresh_temporary_id prefix in
  (Decl (name, ty, Util.Gpu.Initialized value, true), Id (name, ty))

(* Each loop owns its exits. Continue and fallthrough reach the next test,
   whereas break bypasses it. Locals have already been removed on both edges. *)
type loop = {
  body_depth : int;
  mutable header : owner list;
  mutable exits : owner list option;
  mutable revisit_exits : bool;
}

let back_edge loop owners =
  loop.header <- merge loop.header owners;
  (* A failed test can reach a mixed exit even if the header is always empty. *)
  clears owners (incoming loop.exits loop.header)

let break_edge loop owners =
  let exits = incoming loop.exits owners in
  (* Only earlier empty edges can be missing a clear. A first break, or a
     new move joining a live exit, needs no second walk of nested loops. *)
  (match loop.exits with
  | Some prior when clears prior exits <> [] -> loop.revisit_exits <- true
  | _ -> ());
  loop.exits <- Some exits;
  clears owners exits

let plan tc args ret body =
  let drops = drops tc in
  (* The list is in reverse construction order. A nested block returns only
     surviving outer bindings, or None if control cannot reach its end. *)
  let rec block depth loop owners body =
    let eval = evaluate ~allow_move:true in
    let init owners (_, _, storage, _) =
      match storage with
      | Util.Gpu.Initialized e -> eval owners e
      | Block_shared -> owners
    in
    let inner owners b = block (depth + 1) loop owners b in
    let iteration ?test entry body =
      (* Replan from the original tree whenever an incoming state widens.
         Only the stable pass contributes statements to the typed program. *)
      let rec solve header exits =
        let normal =
          match test with
          | Some (Bool true) -> exits
          | Some condition ->
              Some
                (incoming exits (evaluate ~allow_move:false header condition))
          | None -> Some (incoming exits header)
        in
        let flow =
          {
            body_depth = depth + 1;
            header;
            exits = normal;
            revisit_exits = false;
          }
        in
        let planned, fallthrough = block (depth + 1) (Some flow) header body in
        let tail =
          match fallthrough with
          | None -> []
          | Some state -> back_edge flow state
        in
        if flow.header <> header || flow.revisit_exits then
          solve flow.header flow.exits
        else
          let after = Option.value flow.exits ~default:header in
          let setup = clears entry (merge header after) in
          (setup, after, planned @ tail)
      in
      solve entry None
    in
    let rec walk owners rev = function
      | [] ->
          let locals, outer =
            List.partition (fun o -> o.depth = depth) owners
          in
          (List.rev_append rev (drops locals), Some outer)
      | stmt :: rest -> (
          let next ?(before = []) owners s =
            walk owners (s :: List.rev_append before rev) rest
          in
          let stop tail = (List.rev_append rev tail, None) in
          match stmt with
          | UniqueDecl ((name, ty, _, _) as decl) ->
              next (bind depth (init owners decl) (ty, name)) stmt
          | Decl decl -> next (init owners decl) stmt
          | Destructure ds -> next (List.fold_left init owners ds) stmt
          | Assn ((Id (name, _) as lhs), Eq, rhs, (TUnique _ as ty)) -> (
              (match rhs with
              | Move (src, _, loc) when src = name ->
                  error loc ("Cannot move owner " ^ name ^ " into itself.")
              | _ -> ());
              (* The RHS may read the old value or transfer it into a call.
                 Only drop what the destination still owns after evaluation. *)
              let after = eval owners rhs in
              let cleanup = drops [ binding after name ] in
              let restored = set_status after name Live in
              match cleanup with
              | [] -> next restored stmt
              | _ ->
                  let prepare, value = save "replacement" ty rhs in
                  next ~before:(prepare :: cleanup) restored
                    (Assn (lhs, Eq, value, ty)))
          | Assn (lhs, _, rhs, _) -> (
              let after = eval (eval owners lhs) rhs in
              (* The destination must still exist when the store executes. *)
              check_base after lhs;
              match lhs with
              | Proj (base, field, cname, (TUnique _ as ty)) ->
                  let receiver, obj =
                    save "receiver" (TRef (RClass cname)) base
                  in
                  let prepare, value = save "replacement" ty rhs in
                  let dest = Proj (obj, field, cname, ty) in
                  next
                    ~before:[ receiver; prepare; drop tc ty dest ]
                    after
                    (Assn (dest, Eq, value, ty))
              | _ -> next after stmt)
          | SCall (fn, args, _, _) ->
              next (List.fold_left eval (eval owners fn) args) stmt
          | SLaunch l ->
              next
                (List.fold_left eval owners
                   (l.grid.input :: l.block.input :: l.arguments))
                stmt
          | Free es | Drop es -> next (List.fold_left eval owners es) stmt
          | Ret value -> (
              let remaining =
                match value with None -> owners | Some e -> eval owners e
              in
              let cleanup = drops remaining in
              match (value, ret, cleanup) with
              | Some result, RetVal ty, _ :: _ ->
                  let prepare, value = save "return" ty result in
                  stop ((prepare :: cleanup) @ [ Ret (Some value) ])
              | _ -> stop (cleanup @ [ stmt ]))
          | Break | Continue ->
              let flow = Option.get loop in
              let locals, outer =
                List.partition (fun o -> o.depth >= flow.body_depth) owners
              in
              let edge = if stmt = Break then break_edge else back_edge in
              stop (drops locals @ edge flow outer @ [ stmt ])
          | If (cond, yes, no) -> (
              let owners = eval owners cond in
              let yes, no, joined = join (inner owners yes) (inner owners no) in
              let stmt = If (cond, yes, no) in
              match joined with
              | None -> stop [ stmt ]
              | Some owners -> next owners stmt)
          | While (cond, b) ->
              (* If testing the condition takes ownership, its false edge
                 must observe that move too, including on the first test. *)
              let cond, b =
                if eval owners cond = owners then (cond, b)
                else (Bool true, If (Uop (Not, cond, TBool), [ Break ], []) :: b)
              in
              let before, owners, body = iteration ~test:cond owners b in
              next ~before owners (While (cond, body))
          | For (i, start, finish, incl, step, ty, b) ->
              let entry = eval (eval owners start) step in
              let setup, after, body = iteration ~test:finish entry b in
              (* Evaluate one-shot inputs before clearing any slot they move. *)
              let before, start, step =
                if setup = [] && entry = owners then ([], start, step)
                else
                  let first, start = save "start" ty start in
                  let stride, step = save "step" ty step in
                  (first :: stride :: setup, start, step)
              in
              next ~before after (For (i, start, finish, incl, step, ty, body))
          | ForEach (i, values, ty, b) ->
              let entry = eval owners values in
              let setup, after, body = iteration entry b in
              let before, values =
                if setup = [] && entry = owners then ([], values)
                else
                  let collection, values = save "collection" ty values in
                  (collection :: setup, values)
              in
              next ~before after (ForEach (i, values, ty, body)))
    in
    walk owners [] body
  in
  fst (block 0 None (List.fold_left (bind 0) [] args) body)

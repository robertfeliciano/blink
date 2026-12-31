open Typing.Typed_ast
open Typing.Type_util
open Borrowing

exception Error = Borrowing.Error

(* Check concrete expressions in evaluation order. In particular, generic
   inference may type an argument several times without consuming it. *)
type status =
  | Live
  | Destroying
  | Moved of Util.Range.t
  | Maybe of Util.Range.t

type owner = { name : id; ty : ty; depth : int; status : status }

let bind ?(status = Live) depth owners (ty, name) =
  if contains_owner ty then { name; ty; depth; status } :: owners else owners

let binding owners name = List.find (fun owner -> owner.name = name) owners

let set_status owners name status =
  List.map (fun o -> if o.name = name then { o with status } else o) owners

let require_live ?(use = `Read) owners name loc =
  let owner = binding owners name in
  match (owner.status, use) with
  | Destroying, `Move -> error loc "Cannot move this out of its destructor."
  | Destroying, `Copy ->
      error loc
        "Inside a destructor, this cannot be copied or passed as a reference."
  | Live, `Copy ->
      error loc
        ("Unique owner " ^ name
       ^ " cannot be copied or passed as a reference. Use move " ^ name
       ^ " to transfer this owner.")
  | (Live | Destroying), `Read | Live, `Move -> ()
  | (Moved at | Maybe at), _ ->
      let what =
        match owner.status with Maybe _ -> "possibly moved" | _ -> "moved"
      in
      error loc
        ("Use of " ^ what ^ " owner " ^ name ^ ". Moved at "
        ^ Util.Range.string_of_range at
        ^ ".")

let check_base owners exp =
  match place exp with
  | Some { path = name :: _; ty; loc } when contains_owner ty ->
      require_live owners name loc
  | _ -> ()

let slot owner = Id (owner.name, owner.ty)

let null_value owner =
  match owner.ty with
  | TUnique (TRef ref_ty) | TRef ref_ty -> Null ref_ty
  | _ -> assert false

let flag_name owner = "%owned." ^ owner.name
let flag owner = Id (flag_name owner, TBool)

(* Only reachable predecessors contribute. Preserve a move location for
   diagnostics, and keep the first one when the state is already stable. *)
let merge left right =
  List.map2
    (fun a b ->
      match (a.status, b.status) with
      | Destroying, Destroying | Maybe _, _ | Live, Live | Moved _, Moved _ -> a
      | Destroying, _ | _, Destroying -> assert false
      | _, Maybe at | Live, Moved at | Moved at, Live ->
          { a with status = Maybe at })
    left right

let incoming prior state =
  match prior with None -> state | Some previous -> merge previous state

(* Pointers use null on the moved edge. Tuples have no empty value, so
   record ownership on each definite edge into a mixed state. An incoming
   mixed edge already carries the correct flag. *)
let edge_updates flags source target =
  List.fold_right2
    (fun owner dest tail ->
      match (owner.status, dest.status, owner.ty) with
      | (Live | Moved _), Maybe _, TTuple _ ->
          flags := Cleanup.Names.add (flag_name owner) !flags;
          Assn (flag owner, Eq, Bool (owner.status = Live), TBool) :: tail
      | Moved _, Maybe _, _ ->
          Assn (slot owner, Eq, null_value owner, owner.ty) :: tail
      | _ -> tail)
    source target []

let join edge_updates (yes, y) (no, n) =
  match (y, n) with
  | None, reachable | reachable, None -> (yes, no, reachable)
  | Some left, Some right ->
      let joined = merge left right in
      ( yes @ edge_updates left joined,
        no @ edge_updates right joined,
        Some joined )

let drops classes owners =
  List.fold_right
    (fun owner tail ->
      let value = slot owner in
      match owner.status with
      | Moved _ | Destroying -> tail
      | Live -> (
          match (Cleanup.drop classes owner.ty value, tail) with
          | Drop [ v ], Drop vs :: rest -> Drop (v :: vs) :: rest
          | stmt, _ -> stmt :: tail)
      | Maybe _ ->
          let live =
            match owner.ty with
            | TTuple _ -> flag owner
            | _ -> Bop (Neq, value, null_value owner, TBool)
          in
          If (live, [ Cleanup.drop classes owner.ty value ], []) :: tail)
    owners []

let save prefix ty value =
  let name = Typing.Type_util.fresh_temporary_id prefix in
  (Decl (name, ty, Util.Gpu.Initialized value, true), Id (name, ty))

(* Each loop owns its exits. Continue and fallthrough reach the next test,
   whereas break bypasses it. Locals have already been removed on both edges. *)
type loop = {
  body_depth : int;
  mutable header : owner list;
  mutable exits : owner list option;
  mutable revisit_exits : bool;
}

let back_edge edge_updates loop owners =
  loop.header <- merge loop.header owners;
  (* A failed test can reach a mixed exit even if the header is always empty. *)
  edge_updates owners (incoming loop.exits loop.header)

let break_edge edge_updates loop owners =
  let exits = incoming loop.exits owners in
  (* Revisit earlier breaks if the widened exit now needs a null store
     or a tuple flag on one of their edges. *)
  (match loop.exits with
  | Some prior when edge_updates prior exits <> [] -> loop.revisit_exits <- true
  | _ -> ());
  loop.exits <- Some exits;
  edge_updates owners exits

(* Keep a borrowed method receiver live while evaluating its arguments. *)
let receiver_scope scope = function
  | Proj (obj, _, _, _) -> (
      match place obj with
      | Some p -> borrow scope Ast.ReadOnly obj p.loc
      | None -> scope)
  | _ -> scope

(* Expression checking returns the rewritten expression alongside the
   outgoing state. Each lambda has its own parameters, exits and loop scope. *)
let rec evaluate classes scope ?(allow_move = true) ?(receiver = false) owners
    exp =
  let eval owners e = evaluate classes scope ~allow_move owners e in
  let base owners e =
    evaluate classes scope ~allow_move ~receiver:true owners e
  in
  let many = List.fold_left_map eval in
  if not receiver then check_read scope exp;
  let check_projection obj ty message =
    if (not receiver) && contains_owner ty then
      Option.iter (fun p -> error p.loc message) (place obj)
  in
  match exp with
  | OwnerRead (_, TBorrow _, loc) ->
      if not receiver then
        error loc "A borrowed value cannot be copied or stored.";
      (owners, exp)
  | Borrow (_, _, loc) -> error loc "A borrow is only valid as a call argument."
  | OwnerRead (name, _, loc) ->
      require_live ~use:(if receiver then `Read else `Copy) owners name loc;
      (owners, exp)
  | Move (OwnerRead (name, _, _), loc) ->
      require_live ~use:`Move owners name loc;
      check_transfer scope loc [ name ];
      if not allow_move then
        error loc
          "Cannot move an owner in a conditional expression or range bound.";
      (set_status owners name (Moved loc), exp)
  | Move (_, loc) ->
      error loc "Cannot partially move an owner. Move the entire binding."
  | Call (fn, args, types, ret, id) ->
      let owners, fn = eval owners fn in
      let owners, args =
        call_arguments classes (receiver_scope scope fn) ~allow_move owners args
      in
      (owners, Call (fn, args, types, ret, id))
  | Index (array, index, ty, iter) ->
      let owners, array = base owners array in
      let owners, index =
        evaluate classes (protect scope array) ~allow_move owners index
      in
      check_base owners array;
      check_projection array ty
        "Cannot copy or move an array element out of its owner.";
      (owners, Index (array, index, ty, iter))
  | Proj (obj, field, cname, ty) ->
      let owners, obj = base owners obj in
      check_projection obj ty
        "Cannot copy or move an owned field out of its parent.";
      (owners, Proj (obj, field, cname, ty))
  | Bop (op, a, b, ty) ->
      let owners, a = eval owners a in
      let owners, b = eval owners b in
      (owners, Bop (op, a, b, ty))
  | Uop (op, v, t) ->
      let owners, v = eval owners v in
      (owners, Uop (op, v, t))
  | Cast (v, t) ->
      let owners, v = eval owners v in
      (owners, Cast (v, t))
  | InterfaceCast (v, c, i) ->
      let owners, v = eval owners v in
      (owners, InterfaceCast (v, c, i))
  | InterfaceMethod (v, i, t) ->
      let owners, v = eval owners v in
      (owners, InterfaceMethod (v, i, t))
  | InterfaceProj (v, i, t) ->
      let owners, v = eval owners v in
      (owners, InterfaceProj (v, i, t))
  | TupleProj (v, i, t) ->
      let owners, v = base owners v in
      check_projection v t
        "Cannot copy or move a tuple element out of its owner.";
      (owners, TupleProj (v, i, t))
  | Tuple (vs, t) ->
      let owners, vs = many owners vs in
      (owners, Tuple (vs, t))
  | Array (vs, t, heap) ->
      let owners, vs = many owners vs in
      (owners, Array (vs, t, heap))
  | ObjInit (name, fields) ->
      let owners, fields =
        List.fold_left_map
          (fun owners (field, e) ->
            let owners, e = eval owners e in
            (owners, (field, e)))
          owners fields
      in
      (owners, ObjInit (name, fields))
  | Conditional (cond, yes, no, t) ->
      let owners, cond = eval owners cond in
      let branch e = snd (evaluate classes scope ~allow_move:false owners e) in
      (owners, Conditional (cond, branch yes, branch no, t))
  | Lambda (captures, args, ret, body) ->
      List.iter
        (function
          | OwnerRead (_, TBorrow _, loc) ->
              error loc "A borrowed value cannot be captured."
          | OwnerRead (name, _, loc) ->
              error loc ("Unique owner " ^ name ^ " cannot be captured.")
          | _ -> ())
        captures;
      let params = List.map (fun (id, ty) -> (ty, id)) args in
      (owners, Lambda (captures, args, ret, plan classes params ret body))
  | Bool _ | Int _ | Float _ | Char _ | Str _ | Id _ | Null _ | Gpu_builtin _ ->
      (owners, exp)

and call_arguments classes scope ~allow_move owners args =
  Borrowing.arguments
    (fun scope receiver -> evaluate classes scope ~allow_move ~receiver)
    scope owners args

and plan ?destructor classes args ret body =
  let drops = drops classes in
  let flags = ref Cleanup.Names.empty in
  let edge_updates = edge_updates flags in
  (* A nested block returns only surviving outer bindings, or None when
     control cannot reach its end. Bindings are newest first. *)
  let rec block depth loop scope owners body =
    let eval owners exp = evaluate classes scope owners exp in
    let receiver owners exp =
      evaluate classes scope ~receiver:true owners exp
    in
    let init owners ((name, ty, storage, fixed) as decl) =
      match storage with
      | Util.Gpu.Initialized e ->
          let owners, e = eval owners e in
          (owners, (name, ty, Util.Gpu.Initialized e, fixed))
      | Block_shared -> (owners, decl)
    in
    let inner owners b = block (depth + 1) loop scope owners b in
    let iteration ?test ?(body_scope = scope) entry body =
      (* Replan from the original tree whenever an incoming state widens.
         Only the stable pass contributes statements to the typed program. *)
      let rec solve header exits =
        let normal, test' =
          match test with
          | Some (Bool true) -> (exits, test)
          | Some condition ->
              let after, condition =
                evaluate classes scope ~allow_move:false header condition
              in
              (Some (incoming exits after), Some condition)
          | None -> (Some (incoming exits header), None)
        in
        let flow =
          {
            body_depth = depth + 1;
            header;
            exits = normal;
            revisit_exits = false;
          }
        in
        let planned, fallthrough =
          block (depth + 1) (Some flow) body_scope header body
        in
        let tail =
          match fallthrough with
          | None -> []
          | Some state -> back_edge edge_updates flow state
        in
        if flow.header <> header || flow.revisit_exits then
          solve flow.header flow.exits
        else
          let after = Option.value flow.exits ~default:header in
          let setup = edge_updates entry (merge header after) in
          (setup, after, test', planned @ tail)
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
              let owners, decl = init owners decl in
              next (bind depth owners (ty, name)) (UniqueDecl decl)
          | Decl decl ->
              let owners, decl = init owners decl in
              next owners (Decl decl)
          | Destructure (temporary :: bindings) ->
              (* Only the initializer consumes the source. Its projections
                 partition the temporary, which never owns a second copy. *)
              let owners, temporary = init owners temporary in
              let discarded, named =
                List.partition (fun (name, _, _, _) -> name = "_") bindings
              in
              let owners =
                List.fold_left
                  (fun owners (name, ty, _, _) -> bind depth owners (ty, name))
                  owners named
              in
              let cleanup =
                List.rev_map
                  (function
                    | _, ty, Util.Gpu.Initialized value, _ ->
                        Cleanup.drop classes ty value
                    | _ -> assert false)
                  discarded
              in
              walk owners
                (List.rev_append cleanup
                   (Destructure (temporary :: named) :: rev))
                rest
          | Destructure [] -> invalid_arg "Missing destructuring initializer"
          | Assn ((OwnerRead (name, _, loc) as lhs), Eq, rhs, ty) -> (
              check_transfer scope loc [ name ];
              (match rhs with
              | Move (OwnerRead (src, _, _), loc) when src = name ->
                  error loc ("Cannot move owner " ^ name ^ " into itself.")
              | _ -> ());
              (* The RHS may read the old value or transfer it into a call. *)
              let after, rhs = eval owners rhs in
              let cleanup = drops [ binding after name ] in
              let restored = set_status after name Live in
              match cleanup with
              | [] -> next restored (Assn (lhs, Eq, rhs, ty))
              | _ ->
                  let prepare, value = save "replacement" ty rhs in
                  next ~before:(prepare :: cleanup) restored
                    (Assn (lhs, Eq, value, ty)))
          | Assn (lhs, op, rhs, ty) ->
              let owners, lhs = receiver owners lhs in
              let target = place lhs in
              Option.iter
                (fun p ->
                  check_write p;
                  check_transfer scope p.loc p.path)
                target;
              let after, rhs =
                evaluate classes (protect scope lhs) owners rhs
              in
              check_base after lhs;
              if contains_owner ty then
                let setup, dest =
                  match lhs with
                  | Proj (base, field, cname, _) ->
                      let receiver, obj =
                        save "receiver" (TRef (RClass cname)) base
                      in
                      ([ receiver ], Proj (obj, field, cname, ty))
                  | Index (base, index, _, array) ->
                      let receiver, obj = save "receiver" array base in
                      let it = TInt (TSigned Ti64) in
                      let offset, index = save "index" it (Cast (index, it)) in
                      ([ receiver; offset ], Index (obj, index, ty, array))
                  | _ -> invalid_arg "Expected an owned field or array element"
                in
                let prepare, value = save "replacement" ty rhs in
                next
                  ~before:(setup @ [ prepare; Cleanup.drop classes ty dest ])
                  after
                  (Assn (dest, Eq, value, ty))
              else next after (Assn (lhs, op, rhs, ty))
          | SCall (fn, args, types, ret) ->
              let owners, fn = eval owners fn in
              let owners, args =
                call_arguments classes (receiver_scope scope fn)
                  ~allow_move:true owners args
              in
              let call =
                match ret with
                | RetVal ty when contains_owner ty ->
                    Cleanup.drop classes ty (Call (fn, args, types, ty, None))
                | _ -> SCall (fn, args, types, ret)
              in
              next owners call
          | SLaunch l ->
              let dimension owners d =
                let owners, input = eval owners d.input in
                (owners, { d with input })
              in
              let owners, grid = dimension owners l.grid in
              let owners, block = dimension owners l.block in
              let owners, arguments =
                List.fold_left_map eval owners l.arguments
              in
              next owners (SLaunch { l with grid; block; arguments })
          | Free es ->
              let free owners = function
                | OwnerRead (name, _, loc) ->
                    error loc
                      ("Unique owner " ^ name ^ " is freed automatically.")
                | e -> eval owners e
              in
              let owners, es = List.fold_left_map free owners es in
              next owners (Free es)
          | Drop _ -> invalid_arg "Ownership cleanup already inserted"
          | Ret value -> (
              let remaining, value =
                match value with
                | None -> (owners, None)
                | Some e ->
                    let after, e = eval owners e in
                    (after, Some e)
              in
              let cleanup = drops remaining in
              match (value, ret, cleanup) with
              | Some result, RetVal ty, _ :: _ ->
                  let prepare, value = save "return" ty result in
                  stop ((prepare :: cleanup) @ [ Ret (Some value) ])
              | _ -> stop (cleanup @ [ Ret value ]))
          | Break | Continue ->
              let flow = Option.get loop in
              let locals, outer =
                List.partition (fun o -> o.depth >= flow.body_depth) owners
              in
              let edge =
                if stmt = Break then break_edge edge_updates
                else back_edge edge_updates
              in
              stop (drops locals @ edge flow outer @ [ stmt ])
          | If (cond, yes, no) -> (
              let owners, cond = eval owners cond in
              let yes, no, joined =
                join edge_updates (inner owners yes) (inner owners no)
              in
              let stmt = If (cond, yes, no) in
              match joined with
              | None -> stop [ stmt ]
              | Some owners -> next owners stmt)
          | While (cond, b) ->
              (* If testing the condition takes ownership, its false edge
                 must observe that move too, including on the first test. *)
              let cond, b =
                if fst (eval owners cond) = owners then (cond, b)
                else (Bool true, If (Uop (Not, cond, TBool), [ Break ], []) :: b)
              in
              let before, owners, test, body = iteration ~test:cond owners b in
              next ~before owners (While (Option.get test, body))
          | For (i, start, finish, incl, step, ty, b) ->
              let entry, start = eval owners start in
              let entry, step = eval entry step in
              let setup, after, test, body = iteration ~test:finish entry b in
              let finish = Option.get test in
              (* Evaluate one-shot inputs before clearing any slot they move. *)
              let before, start, step =
                if setup = [] && entry = owners then ([], start, step)
                else
                  let first, start = save "start" ty start in
                  let stride, step = save "step" ty step in
                  (first :: stride :: setup, start, step)
              in
              next ~before after (For (i, start, finish, incl, step, ty, body))
          | ForEach (kind, i, values, ty, b) ->
              let entry, values = receiver owners values in
              let body_scope = iterate scope kind values in
              let setup, after, _, body = iteration ~body_scope entry b in
              let before, values =
                if setup = [] && entry = owners then ([], values)
                else
                  let collection, values = save "collection" ty values in
                  (collection :: setup, values)
              in
              next ~before after (ForEach (kind, i, values, ty, body)))
    in
    walk owners [] body
  in
  (* The generated helper owns this allocation and will free it after the
     method returns. Only locals are destroyed by the method itself. *)
  let initial =
    match destructor with
    | None -> []
    | Some cname ->
        bind ~status:Destroying 0 [] (TUnique (TRef (RClass cname)), "this")
  in
  let body =
    fst
      (block 0 None Borrowing.empty (List.fold_left (bind 0) initial args) body)
  in
  Cleanup.Names.fold
    (fun name body ->
      Decl (name, TBool, Util.Gpu.Initialized (Bool true), false) :: body)
    !flags body

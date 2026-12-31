open Logic
module T = Typing.Typed_ast
module Env = Map.Make (Int)
module Facts = Map.Make (String)
module R = Refinement

(* A value owns only its transitive dependencies. Plain definitions are lazy:
   a refinement that reads one forces it in the state where it was evaluated. *)
type value = { scalar : Symbolic.value; facts : predicate list Facts.t }
type path = { active : predicate; evidence : predicate list Facts.t }
type slot = { local : T.local; stored : value Lazy.t }

type state = {
  pure : Pure.functions;
  entry : Contract.bindings;
  signatures : (T.id, T.signature) Hashtbl.t;
  env : slot Env.t;
  results : value Env.t;
  serial : int ref;
  path : path Lazy.t;
}

exception Unproved of Core.Error.t

let require = function Ok value -> value | Error e -> raise (Unproved e)
let union = Facts.union (fun _ left _ -> Some left)
let predicates facts = Facts.fold (fun _ group acc -> group @ acc) facts []

let fresh state id =
  incr state.serial;
  Printf.sprintf "%s$%d" id !(state.serial)

let input state name (ty : T.ty) refined =
  match ty with
  | TBool ->
      {
        scalar = Symbolic.Value (Boolean, Var (Boolean, name), None);
        facts = Facts.empty;
      }
  | TInt base ->
      let term = Var (Integer, name) in
      let constraints =
        match refined with
        | Some target ->
            require (R.input_assumptions ~pure:state.pure [] (name, target))
        | None ->
            let lo, hi = Typing.Type_util.integer_bounds base in
            [ Ge (term, Int lo); Ge (Int hi, term) ]
      in
      {
        scalar = Symbolic.Value (Integer, term, None);
        facts = Facts.singleton name constraints;
      }
  | _ -> Symbolic.unsupported ()

let unknown state name (local : T.local) =
  input state name (fst local.binding) local.refined

let forget state (local : T.local) =
  let name = fresh state local.name in
  {
    state with
    env =
      Env.add local.uid
        { local; stored = lazy (unknown state name local) }
        state.env;
  }

let read state facts (local : T.local) =
  match Env.find_opt local.uid state.env with
  | None -> Symbolic.unsupported ()
  | Some { stored; _ } ->
      let v = Lazy.force stored in
      facts := union !facts v.facts;
      v.scalar

let lookup state facts (site : T.scoped_expression) id =
  match List.assoc_opt id site.scope with
  | None -> Symbolic.unsupported ()
  | Some local -> read state facts local

(* Only direct pure calls expand. Ordinary calls get fresh results with their
   declared refinements. Local callbacks can shadow either kind of function. *)
let translate state deps (site : T.scoped_expression) =
  let call name ty args =
    let lookup table =
      if List.mem_assoc name site.scope then None
      else Hashtbl.find_opt table name
    in
    match lookup state.pure with
    | Some fn -> Pure.expand state.pure fn (Lazy.force args)
    | None ->
        let output =
          Option.bind (lookup state.signatures) (fun (spec : T.signature) ->
              spec.output)
        in
        let result = input state (fresh state name) ty output in
        deps := union !deps result.facts;
        result.scalar
  in
  let invocation id =
    match Env.find_opt id state.results with
    | None -> Symbolic.unsupported ()
    | Some result ->
        deps := union !deps result.facts;
        result.scalar
  in
  Symbolic.translate ~invocation ~call (lookup state deps site)

let assumptions state deps =
  let path = Lazy.force state.path in
  path.active :: predicates (union path.evidence deps)

(* A guard is evidence only if its operations were defined on entry. In
   particular a divisor cannot justify its own nonzero assumption. *)
let condition state (site : T.scoped_expression) =
  let deps = ref Facts.empty in
  try
    let test = Symbolic.boolean (translate state deps site site.source.elt) in
    require (R.check_divisors (assumptions state !deps) site.source.loc test);
    Some (test, !deps)
  with Symbolic.Unsupported _ | Unproved _ -> None

let guarded path fact =
  match path.active with Bool true -> fact | active -> Implies (active, fact)

let flag name = Var (Boolean, name)

(* One choice per branch preserves the correlation between all its writes.
   An unsupported test leaves the choice unconstrained. *)
let split state guard =
  let name = fresh state "" in
  let choice = flag name in
  let evidence =
    lazy
      (let incoming = Lazy.force state.path in
       match Option.bind guard (condition state) with
       | None -> incoming.evidence
       | Some (test, deps) ->
           Facts.add name
             [ guarded incoming (Eq (choice, test)) ]
             (union incoming.evidence deps))
  in
  let branch test =
    let path =
      lazy
        {
          active = And ((Lazy.force state.path).active, test);
          evidence = Lazy.force evidence;
        }
    in
    { state with path }
  in
  (branch choice, branch (Not choice))

(* Restrict counterexamples to visible bindings at the failing operation.
   Never force an unrelated initializer just to print its value. A saved copy
   may be the only remaining name for a previous version. *)
let display_scope state scope model =
  let visible =
    List.fold_left
      (fun names (id, (local : T.local)) ->
        if Facts.mem id names then names else Facts.add id local.uid names)
      Facts.empty scope
  in
  let names =
    Env.fold
      (fun uid slot names ->
        if
          Facts.find_opt slot.local.name visible = Some uid
          && Lazy.is_val slot.stored
        then
          match (Lazy.force slot.stored).scalar with
          | Symbolic.Value (_, Var (_, key), _) when not (Facts.mem key names)
            ->
              Facts.add key slot.local.name names
          | _ -> names
        else names)
      state.env Facts.empty
  in
  List.filter_map
    (fun (symbol, n) ->
      Option.map (fun id -> (id, n)) (Facts.find_opt symbol names))
    model

let display state (site : T.scoped_expression) = display_scope state site.scope

let evaluate state (local : T.local) name op (site : T.scoped_expression) =
  let loc = site.source.loc in
  let deps = ref Facts.empty in
  let old () = read state deps local in
  let rhs = translate state deps site site.source.elt in
  let (Symbolic.Value (_, expr, _) as value) = Symbolic.assignment op old rhs in
  let facts = assumptions state !deps in
  let display = display state site in
  require (R.check_divisors ~display facts loc expr);
  let define extra =
    let scalar = Symbolic.version name value in
    let path = Lazy.force state.path in
    let equations = Symbolic.equation scalar value :: extra in
    {
      scalar;
      facts =
        Facts.add name
          (List.map (guarded path) equations)
          (union path.evidence !deps);
    }
  in
  match local.refined with
  | Some target ->
      require
        (R.check_expression ~pure:state.pure ~display target loc facts
           (Symbolic.integer value));
      define (require (R.input_assumptions ~pure:state.pure [] (name, target)))
  | None -> (
      match expr with
      | (Int _ | Bool _ | Var _) when snd local.binding ->
          { scalar = value; facts = !deps }
      | _ -> define [])

let unreachable state =
  match (Lazy.force state.path).active with
  | Bool true -> false
  | _ ->
      Z3_solver.prove
        { assumptions = assumptions state Facts.empty; goal = Bool false }
      = Verified

let boundary_value state deps context target (site : T.scoped_expression) =
  let source = site.source in
  let loc = source.loc in
  let (Symbolic.Value (_, expr, _) as value) =
    try translate state deps site source.elt
    with Symbolic.Unsupported _ ->
      let kind = if Option.is_some target then "integer" else "scalar" in
      require
        (R.failure loc
           (context ^ " requires a supported " ^ kind ^ " expression."))
  in
  let facts = assumptions state !deps in
  let display = display state site in
  require (R.check_divisors ~display facts loc expr);
  Option.iter
    (fun target ->
      require
        (R.check_expression ~pure:state.pure ~display ~context target loc facts
           (Symbolic.integer value)))
    target;
  value

(* A boundary proof uses the current path and bindings without creating a
   local or strengthening the caller's knowledge of the checked value. *)
let rec check state context target (site : T.scoped_expression) =
  match site.source.elt with
  | T.Conditional (guard, yes, no, _) ->
      let at elt = { site with source = { site.source with elt } } in
      let left, right = split state (Some (at guard)) in
      check left context target (at yes);
      check right context target (at no)
  | _ -> (
      try
        ignore
          (boundary_value state (ref Facts.empty) context (Some target) site)
      with Unproved _ when unreachable state -> ())

let check_clauses state bindings ~display ~loc facts label clauses =
  List.iter
    (fun clause ->
      let elt = require (Contract.translate state.pure bindings clause) in
      require (Contract.prove ~display ~loc ~label facts { clause with elt }))
    clauses

let check_post state name (spec : T.signature)
    (result : T.scoped_expression option Ast.node) =
  let deps = ref Facts.empty in
  let bindings, scope =
    match result.elt with
    | None -> (state.entry, [])
    | Some site ->
        let value =
          boundary_value state deps ("Return value of " ^ name) spec.output site
        in
        (("result", value) :: state.entry, site.scope)
  in
  let display values =
    let frozen =
      List.filter_map
        (fun (param, value) ->
          match value with
          | Symbolic.Value (_, Var (_, id), _) ->
              Option.map (fun v -> (param, v)) (List.assoc_opt id values)
          | _ -> None)
        state.entry
    in
    let locals = display_scope state scope values in
    frozen @ List.filter (fun (id, _) -> not (List.mem_assoc id frozen)) locals
  in
  check_clauses state bindings ~display ~loc:result.loc
    (assumptions state !deps)
    ("Postcondition of " ^ name)
    spec.contract.ensures

(* A guarantee belongs to the path on which its call returned. A conditional
   expression can join that path with one where the call never ran. *)
let assume state deps facts =
  match facts with
  | [] -> state
  | _ ->
      let path = Lazy.force state.path in
      let evidence =
        Facts.add (fresh state "proof")
          (List.map (guarded path) facts)
          (union path.evidence deps)
      in
      { state with path = lazy { path with evidence } }

let assertion state (site : T.scoped_expression) =
  let deps = ref Facts.empty in
  let loc = site.source.loc in
  try
    let elt = Symbolic.boolean (translate state deps site site.source.elt) in
    require
      (Contract.prove ~display:(display state site) ~label:"Assertion" ~loc
         (assumptions state !deps) { site.source with elt });
    assume state !deps [ elt ]
  with
  | Symbolic.Unsupported _ when not (unreachable state) ->
      require (R.failure loc "Unsupported expression in assertion.")
  | Symbolic.Unsupported _ -> state
  | Unproved _ when unreachable state -> state

let invoke state (call : T.invocation) =
  let spec = Hashtbl.find state.signatures call.callee in
  let deps = ref Facts.empty in
  let argument (name, target) source =
    let context = Printf.sprintf "Argument '%s' of %s" name call.callee in
    (name, boundary_value state deps context target { call.site with source })
  in
  let state, result =
    match call.result with
    | RetVoid -> (state, None)
    | RetVal ty ->
        let value = input state (fresh state call.callee) ty spec.output in
        ( { state with results = Env.add call.call_id value state.results },
          Some value )
  in
  try
    let bindings = List.map2 argument spec.inputs call.arguments in
    check_clauses state bindings ~display:(display state call.site)
      ~loc:call.site.source.loc (assumptions state !deps)
      ("Precondition of " ^ call.callee)
      spec.contract.requires;
    let bindings =
      match result with
      | None -> bindings
      | Some result ->
          deps := union !deps result.facts;
          ("result", result.scalar) :: bindings
    in
    let guarantees =
      List.map
        (fun clause -> require (Contract.translate state.pure bindings clause))
        spec.contract.ensures
    in
    assume state !deps guarantees
  with Unproved _ when unreachable state -> state

let store state (local : T.local) op site =
  let name = fresh state local.name in
  let stored =
    lazy
      (try evaluate state local name op site with
      | Symbolic.Unsupported message ->
          if Option.is_some local.refined && not (unreachable state) then
            require (R.failure site.source.loc message)
          else unknown state name local
      | Unproved _ when unreachable state -> unknown state name local)
  in
  if Option.is_some local.refined then ignore (Lazy.force stored);
  { state with env = Env.add local.uid { local; stored } state.env }

(* At an arbitrary iteration only untouched bindings retain exact values.
   Include writes in nested loops, keyed by declaration to exclude shadows. *)
let rec writes acc block =
  List.fold_left
    (fun acc -> function
      | T.Write (local, _, _) -> Env.add local.uid local acc
      | Branch (_, yes, no) -> writes (writes acc yes) no
      | Loop (_, _, body) -> writes acc body
      | _ -> acc)
    acc block

let forget_writes state block =
  Env.fold
    (fun uid local state ->
      if Env.mem uid state.env then forget state local else state)
    (writes Env.empty block) state

(* Project back to the enclosing lexical scope. A terminated arm has no
   fallthrough value, so the surviving arm keeps its path condition. *)
let project incoming state =
  {
    state with
    env = Env.mapi (fun uid _ -> Env.find uid state.env) incoming.env;
  }

let join ?(complete = false) incoming left right =
  match (left, right) with
  | None, None -> None
  | None, Some state | Some state, None -> Some (project incoming state)
  | Some yes, Some no ->
      let paths =
        lazy
          (let a = Lazy.force yes.path and b = Lazy.force no.path in
           (a.active, b.active, union a.evidence b.evidence))
      in
      (* Give the joined condition its own name so consecutive branches
         share their prefix instead of expanding all paths. *)
      let path =
        if complete then incoming.path
        else
          lazy
            (let a, b, evidence = Lazy.force paths in
             let id = fresh incoming "" in
             let active = flag id in
             {
               active;
               evidence = Facts.add id [ Eq (active, Or (a, b)) ] evidence;
             })
      in
      let merge uid original =
        let a = Env.find uid yes.env and b = Env.find uid no.env in
        if a == b then a
        else
          let name = fresh incoming original.local.name in
          let stored =
            lazy
              (* A plain value can be overwritten on every reachable path.
               If forcing it fails, discard its arm only after proving
               that arm unreachable. Reachable reads keep the original
               obligation, including the original check for division. *)
              (try
                 let x = Lazy.force a.stored in
                 let y = Lazy.force b.stored in
                 let left, right, evidence = Lazy.force paths in
                 let scalar = Symbolic.merged name x.scalar y.scalar in
                 let cases =
                   [
                     Implies (left, Symbolic.equation scalar x.scalar);
                     Implies (right, Symbolic.equation scalar y.scalar);
                   ]
                 in
                 let facts =
                   Facts.add name cases (union evidence (union x.facts y.facts))
                 in
                 { scalar; facts }
               with Unproved _ as error ->
                 if unreachable yes then Lazy.force b.stored
                 else if unreachable no then Lazy.force a.stored
                 else raise error)
          in
          { original with stored }
      in
      (* Calls in distinct conditional arms have distinct identities.
         A loop test can replace a result from the previous iteration. *)
      let results =
        Env.union
          (fun id a b ->
            match Env.find_opt id incoming.results with
            | Some old when old == a -> Some b
            | _ -> Some a)
          yes.results no.results
      in
      Some { incoming with env = Env.mapi merge incoming.env; path; results }

let bind_input state (local : T.local) =
  if T.symbolic_scalar (fst local.binding) then forget state local else state

let rec block breaks state = function
  | [] -> Some state
  | step :: rest -> (
      let next =
        match step with
        | T.Assert site -> Some (assertion state site)
        | T.Post (name, spec, result) ->
            (try check_post state name spec result
             with Unproved _ when unreachable state -> ());
            Some state
        | T.Invoke call -> Some (invoke state call)
        | T.Check (context, target, site) ->
            check state context target site;
            Some state
        | T.Bind (local, site) -> Some (store state local Eq site)
        | Write (local, op, site) -> Some (store state local op site)
        | Branch (guard, yes, no) ->
            let left, right = split state (Some guard) in
            let a = block breaks left yes in
            let b = block breaks right no in
            (* With two intact fallthrough paths the incoming condition
               still holds. Only reads of merged values need the decision. *)
            let complete =
              match (a, b) with
              | Some a, Some b -> a.path == left.path && b.path == right.path
              | _ -> false
            in
            join ~complete state a b
        | Loop (checks, kind, body) -> loop state checks kind body
        | Exit `Break ->
            breaks := state :: !breaks;
            None
        | Exit (`Continue | `Return) -> None
      in
      match next with None -> None | Some state -> block breaks state rest)

and loop state checks kind body =
  let test state guard =
    (* Check calls before assuming the test, including at a later iteration. *)
    let checked = Option.get (block (ref []) state checks) in
    split checked guard
  in
  let guard =
    match kind with T.While_guard test -> Some test | Iterate _ -> None
  in
  (* Keep the zero-iteration path separate. Fallthrough and continue are
     covered by the arbitrary loop head, including the final failed test. *)
  let entered, skipped = test state guard in
  let head = forget_writes entered body in
  let iteration, finished = test head guard in
  let iteration =
    match kind with
    | While_guard _ -> iteration
    | Iterate iterator -> bind_input iteration iterator
  in
  let breaks = ref [] in
  ignore (block breaks iteration body);
  (* A break leaves without rechecking the guard. Only the innermost
     loop receives it, and no loop-local names escape the join. *)
  List.fold_left
    (fun acc exit -> join state acc (Some exit))
    (Some skipped) (finished :: !breaks)

let start pure (body : T.verification_body) =
  let state =
    List.fold_left bind_input
      {
        pure;
        entry = [];
        signatures = body.signatures;
        env = Env.empty;
        results = Env.empty;
        serial = ref 0;
        path = lazy { active = Bool true; evidence = Facts.empty };
      }
      body.parameters
  in
  match body.current_function with
  | Some (_, spec) when Ast.has_contract spec.contract ->
      let deps = ref Facts.empty in
      let entry =
        List.map
          (fun (p : T.local) -> (p.name, read state deps p))
          body.parameters
      in
      let requirements =
        List.map
          (fun clause -> require (Contract.translate pure entry clause))
          spec.contract.requires
      in
      let evidence = Facts.add "requires" requirements !deps in
      { state with entry; path = lazy { active = Bool true; evidence } }
  | _ -> state

let check_body pure (body : T.verification_body) =
  ignore (block (ref []) (start pure body) body.steps)

let check_program ((program : T.program), bodies) =
  try
    List.iter (check_body (Pure.collect program)) bodies;
    Ok program
  with Unproved e -> Error e

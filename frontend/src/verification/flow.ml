open Logic
module T = Typing.Typed_ast
module Env = Map.Make (Int)
module Facts = Map.Make (String)
module R = Refinement

(* A value owns only its transitive dependencies. Plain definitions are lazy:
   a refinement that reads one forces it in the state where it was evaluated. *)
type value = { term : term; known : Z.t option; facts : predicate list Facts.t }
type path = { active : predicate; evidence : predicate list Facts.t }
type slot = { local : T.local; stored : value Lazy.t }
type state = { env : slot Env.t; serial : int ref; path : path Lazy.t }

exception Unproved of Core.Error.t

let require = function Ok value -> value | Error e -> raise (Unproved e)
let union = Facts.union (fun _ left _ -> Some left)
let predicates facts = Facts.fold (fun _ group acc -> group @ acc) facts []

let fresh state id =
  incr state.serial;
  Printf.sprintf "%s$%d" id !(state.serial)

let unknown name (local : T.local) =
  let lo, hi =
    match fst local.binding with
    | TInt base -> Typing.Type_util.integer_bounds base
    | _ -> assert false
  in
  let term = Var name in
  {
    term;
    known = None;
    facts = Facts.singleton name [ Ge (term, Int lo); Ge (Int hi, term) ];
  }

let forget state (local : T.local) =
  let name = fresh state local.name in
  {
    state with
    env =
      Env.add local.uid { local; stored = lazy (unknown name local) } state.env;
  }

let read state facts (local : T.local) =
  match Env.find_opt local.uid state.env with
  | None -> Symbolic.unsupported ()
  | Some { stored; _ } ->
      let v = Lazy.force stored in
      facts := union !facts v.facts;
      (v.term, v.known)

let lookup state facts (site : T.scoped_expression) id =
  match List.assoc_opt id site.scope with
  | None -> Symbolic.unsupported ()
  | Some local -> read state facts local

let assumptions state deps =
  let path = Lazy.force state.path in
  path.active :: predicates (union path.evidence deps)

(* A guard is evidence only if its operations were defined on entry. In
   particular a divisor cannot justify its own nonzero assumption. *)
let condition state (site : T.scoped_expression) =
  let deps = ref Facts.empty in
  let translate expr =
    let value = Symbolic.term (lookup state deps site) expr in
    require (R.check_divisors (assumptions state !deps) site.source.loc value);
    value
  in
  try
    let test = Symbolic.predicate translate site.source.elt in
    Some (test, !deps)
  with Symbolic.Unsupported _ | Unproved _ -> None

let guarded path fact =
  match path.active with Bool true -> fact | active -> Implies (active, fact)

let flag name = Eq (Var name, Int Z.one)
let equivalent a b = Not (Xor (a, b))

(* One choice per branch preserves the correlation between all its writes.
   An unsupported test leaves the choice unconstrained. *)
let split state guard =
  let name = fresh state "" in
  let choice = flag name in
  let evidence =
    lazy
      (let incoming = Lazy.force state.path in
       match condition state guard with
       | None -> incoming.evidence
       | Some (test, deps) ->
           Facts.add name
             [ guarded incoming (equivalent choice test) ]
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

let evaluate state (local : T.local) name op (site : T.scoped_expression) =
  let loc = site.source.loc in
  let deps = ref Facts.empty in
  let get = lookup state deps site in
  let old () = fst (read state deps local) in
  let rhs = Symbolic.term get site.source.elt in
  let term = Symbolic.assignment op old rhs in
  let known =
    match op with
    | T.Eq ->
        Typing.Type_util.integer_constant
          ~lookup:(fun id -> snd (get id))
          site.source.elt
    | _ -> None
  in
  let facts = assumptions state !deps in
  require (R.check_divisors facts loc term);
  let define extra =
    let symbol = Var name in
    {
      term = symbol;
      known;
      facts =
        (let path = Lazy.force state.path in
         Facts.add name
           (List.map (guarded path) (Eq (symbol, term) :: extra))
           (union path.evidence !deps));
    }
  in
  match local.refined with
  | Some target ->
      require (R.check_expression target loc facts term);
      define (require (R.input_assumptions [] (name, target)))
  | None -> (
      match term with
      | (Int _ | Var _) when snd local.binding -> { term; known; facts = !deps }
      | _ -> define [])

let unreachable state =
  match (Lazy.force state.path).active with
  | Bool true -> false
  | _ ->
      Z3_solver.prove
        { assumptions = assumptions state Facts.empty; goal = Bool false }
      = Verified

let store state (local : T.local) op site =
  let name = fresh state local.name in
  let stored =
    lazy
      (try evaluate state local name op site with
      | Symbolic.Unsupported message ->
          if Option.is_some local.refined && not (unreachable state) then
            require (R.failure site.source.loc message)
          else unknown name local
      | Unproved _ when unreachable state -> unknown name local)
  in
  if Option.is_some local.refined then ignore (Lazy.force stored);
  { state with env = Env.add local.uid { local; stored } state.env }

(* Until a control-flow join establishes more, a possible write kills the
   incoming value. In a loop it also kills it before an arbitrary iteration. *)
let rec writes acc block =
  List.fold_left
    (fun acc -> function
      | T.Write (local, _, _) -> Env.add local.uid local acc
      | Branch (_, yes, no) -> writes (writes acc yes) no
      | Loop (_, body) -> writes acc body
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

let join incoming left right =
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
        lazy
          (let a, b, evidence = Lazy.force paths in
           let id = fresh incoming "" in
           let active = flag id in
           {
             active;
             evidence = Facts.add id [ equivalent active (Or (a, b)) ] evidence;
           })
      in
      let merge uid original =
        let a = Env.find uid yes.env and b = Env.find uid no.env in
        if a == b then a
        else
          let name = fresh incoming original.local.name in
          let stored =
            lazy
              (let x = Lazy.force a.stored and y = Lazy.force b.stored in
               let left, right, evidence = Lazy.force paths in
               let term = Var name in
               let cases =
                 [
                   Implies (left, Eq (term, x.term));
                   Implies (right, Eq (term, y.term));
                 ]
               in
               let facts =
                 Facts.add name cases (union evidence (union x.facts y.facts))
               in
               let known = if x.known = y.known then x.known else None in
               { term; known; facts })
          in
          { original with stored }
      in
      Some { incoming with env = Env.mapi merge incoming.env; path }

let rec block state = function
  | [] -> Some state
  | step :: rest -> (
      let next =
        match step with
        | T.Bind (local, site) -> Some (store state local Eq site)
        | Write (local, op, site) -> Some (store state local op site)
        | Branch (guard, yes, no) ->
            let left, right = split state guard in
            let a = block left yes in
            let b = block right no in
            join state a b
        | Loop (_, body) ->
            let state = forget_writes state body in
            ignore (block state body);
            Some state
        | Exit _ -> None
      in
      match next with None -> None | Some state -> block state rest)

let check_body (body : T.verification_body) =
  let parameter state (local : T.local) =
    match fst local.binding with TInt _ -> forget state local | _ -> state
  in
  let state =
    List.fold_left parameter
      {
        env = Env.empty;
        serial = ref 0;
        path = lazy { active = Bool true; evidence = Facts.empty };
      }
      body.parameters
  in
  ignore (block state body.steps)

let check_program ((program : T.program), bodies) =
  try
    List.iter check_body bodies;
    Ok program
  with Unproved e -> Error e

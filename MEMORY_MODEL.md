# Blink memory model implementation plan

**Goal** — deterministic host-side RAII with compile-time move checks.
Managed values need no manual `free`. Move checking prevents reuse of a
transferred owner. It cannot guarantee the lifetime of arbitrary aliases.
General borrow checking is outside the initial scope.

## First — unique ownership and automatic destruction

Start with host locals, parameters and returns for heap classes with scalar
fields and flat heap arrays. Ship move checking and cleanup together.

```blink
fun choose(flag: bool) => Unique<User> {
    let a = unique User { age = 20 };
    let b = unique User { age = 30 };
    if flag { return move a; } // preserve a, destroy b
    return move b;             // preserve b, destroy a
}
```

1. **Represent ownership.** In `lexer.mll`, `parser.mly` and `ast.ml`, extend
   the class and array allocation forms of `new` with `unique` and later
   `shared`. Parse `move x` as a prefix transfer of a named owner. Keep `move`
   contextual so `move(point, position)` in `examples/tuples.bl` remains a
   function call. Preserve source ranges and carry ownership through
   `typed_ast.ml`, aliases, generic specialization and function signatures.
   Only fresh heap allocations create owners. Never adopt an arbitrary `TRef`,
   stack array or string literal. Keep legacy `new` and `free` for unmanaged
   code during migration. Reject `free` on owners and implicit raw aliases.
2. **Check moves.** `compiler.ml` runs `Ownership.check_program` from
   `frontend/src/ownership/` after typing and before the `-check-only` exit.
   It consumes and returns `Typing.Typed_ast.program`. Require `move x` to transfer
   a named unique owner by assignment, call or return. Track empty, owned or
   possibly owned per binding ID. Join reachable branches and iterate loop
   back edges to a fixed point. Reject reads and moves unless definitely owned.
   Report the use and earlier move ranges. Reassignment restores ownership.
   Reject partial moves. Initially keep managed values out of captures,
   globals (including tuple elements), C signatures and CUDA transfers.
3. **Plan cleanup once.** The ownership pass inserts cleanup in reverse
   construction order for the scopes exited by fallthrough, `return`, `break`
   or `continue`. It also handles owned parameters and discarded results.
   At a join with path-dependent ownership, clear the pointer on the moved
   path and guard cleanup with a null check. For a tuple, set a hidden boolean
   on incoming paths with known ownership and guard cleanup with that flag.
4. **Preserve evaluation order.** Evaluate a return expression once before
   cleanup and transfer its result to the caller. Evaluate an assignment
   destination once, prepare the replacement, destroy the previous value if
   still owned, then install the replacement. For example, read the old
   age before dropping `a` in `a = unique User { age = a.age + 1 };`.
5. **Lower explicitly.** Use the existing heap pointer for a unique owner.
   The typed AST carries cleanup calls and `Drop` statements. Desugaring
   lowers these to ordinary calls and `Free`. Keep new tags and fields synchronized with
   `backend/{include,src}/bridge/`. Emit planned cleanup before LLVM terminators
   in `backend/src/codegen/`. Keep ownership decisions in the frontend.

## Call-scoped borrowing

Host function parameters support read-only and mutable borrows for concrete
classes and unique fixed-size scalar arrays. Use `&[T; N]` to read an array
and `&mut [T; N]` to also update its elements.
The caller keeps ownership. A borrow covers the remaining argument
evaluations and the call, including nested calls. Shared reads can overlap.
A mutable borrow excludes overlapping accesses. The ownership pass checks
these paths before lowering borrows to the existing class or array pointer.
Borrowed references cannot escape through storage, results, or captures.

## Next — extend the same rules in order

1. **Fields and destructors.** Required owned fields
   and user-defined destructors are implemented. The ownership pass generates
   a cleanup function for each concrete class with owned fields or a destructor.
   It calls the optional `fun drop()` while all fields are live, recursively
   destroys owned fields in reverse declaration order, then frees the parent.
   Replacing a field drops its old subtree. Partial moves remain prohibited.
   Tuples and fixed-size arrays containing owners are move-only. Destructuring
   consumes the tuple and immediately drops discarded owners. Generated helpers
   destroy elements in reverse order. Stack arrays of owners stay local and
   release only their elements. Heap arrays also free their storage.
   Next, dispatch interface cleanup through the concrete type's destructor.
2. **Shared and weak handles.** Infer `Shared<User>` for
   `let x = shared User { age = 20 };`. Reuse the existing `SHARED` token.
   In `primary`, parse a host allocation. In `vdecl`, keep `shared tile: [u32; 64];`
   as uninitialized CUDA block storage. Use distinct AST nodes and type checks.
   Give `Shared<T>` and `Weak<T>` one runtime
   control block with strong and weak counts and a concrete destructor.
   Copies retain before replacing the destination. Moves transfer without
   incrementing. The last strong release destroys the payload. Free the
   block when both counts reach zero. A weak upgrade returns a
   strong owner or reports expiration. Strong cycles require explicit teardown
   or a weak edge in every cycle.
3. **Closures.** In `desugar_lambdas.ml`, replace manual environment cleanup
   with a value pair of code pointer and shared environment pointer. Use a
   null environment for captureless functions. Closure copies retain the
   environment. Its last release runs a generated destructor for the captures.
   Copy scalars, retain shared captures and require `fn[move x]` for a unique
   capture. A repeatable callback cannot consume a unique
   capture. Preserve returned closures and support weak captures for cycles.
4. **Migrate callers.** Update `runtime/stdlib/`, examples and documentation.
   Let `LinkedList<T>` own its nodes and preserve caller-owned payloads. Tear
   down the ring in its destructor. Weakening only `prev` leaves a strong
   `next` cycle. Retire manual cleanup as each API migrates.

## Eventually — stronger guarantees

- Consider implicit method receivers separately from explicit function
  borrows. Revisit general lifetime inference and partial moves separately.
- Explore linear handles for resources requiring explicit completion,
  `defer` for scoped actions and contracts or refinement types for bounds
  and collection invariants. Define C and CUDA ownership contracts before
  allowing managed values across those boundaries.

## Validation for each stage

Pair every change with tests in `frontend/test/`. Test both meanings of
`shared` in one CUDA-enabled program, plus `let y = move x;` alongside an
ordinary `move(...)` call. Cover parsing, diagnostics
under `-check-only`, branch joins, loop exits and cleanup order in the frontend
suites. Exercise each new bridge layout in `backend_tests.ml`. In `e2e.ml` and
`stdlib_collections_tests.ml`, count destructions and check returned owners,
self-assignment, weak expiration, closure copies and list teardown.
Run `make` and `make test`. Verify LLVM IR and execute at `-O0` and `-O2`.
Check native fixtures for leaks and invalid frees with sanitizers.

# AGENTS.md

## Purpose

This file is the working guide for agents and contributors changing Blink.
It describes the repository as it exists on this branch.
Keep it aligned with the build files and implementation when the layout changes.

## Project overview

Blink is a small ahead-of-time compiled programming language.
The compiler is split between an OCaml frontend and a C++/LLVM backend.
Source programs use the `.bl` extension.
The frontend parses a program, checks types and ownership, then desugars it.
The lowered OCaml AST crosses a native FFI boundary into C++.
The backend converts that value into C++ data structures and emits LLVM IR.
The normal compiler output is `new_output.ll` in the current directory.
The `compile` helper then lowers and links that IR into `new_output.o`.
Despite its `.o` name, `new_output.o` is the final native executable.

The primary implementation languages and tools are:

- OCaml 4.14.2 for the frontend.
- Dune for OCaml builds and tests.
- ocamllex for lexing.
- Menhir for parsing.
- C++20 for the native bridge and backend.
- CMake for the backend build.
- LLVM 16 for IR construction, optimization, and native lowering.
- OUnit2 for tests.
- Z3 OCaml bindings for the verification library.
- Docker Compose for a reproducible development toolchain.

## Compiler pipeline

The end-to-end flow is:

1. `frontend/src/blink.ml` parses command-line options and selects module roots.
2. `frontend/src/compiler.ml` loads and resolves the source graph, then coordinates
   the frontend phases once for the combined program.
3. `frontend/src/parsing/` turns each source file into `Ast.program`;
   `frontend/src/modules/` loads dependencies and resolves export-aware names.
4. `frontend/src/typing/` validates and annotates the source AST.
5. `frontend/src/verification/` checks host integer refinements and writes.
6. `frontend/src/ownership/` checks transfers and plans automatic cleanup.
7. `frontend/src/desugaring/` lowers high-level constructs.
8. `Desugared_ast.convert_caml_ast` calls the C++ OCaml FFI entry point.
9. `backend/src/bridge/` converts OCaml runtime values into C++ values.
10. `backend/src/codegen/` creates and optionally optimizes an LLVM module.
11. `backend/main.cpp` writes the module to `new_output.ll`.
12. `compile` uses `llc` and `clang` to create a native executable.

The frontend supports `-O0`, `-O1`, `-O2`, and `-O3`.
The selected level is stored in the desugared program and consumed in C++.
`-O0` is the default.
AST debugging flags are `-print-ast`, `-print-typed-ast`, and
`-print-desugared-ast`.
`-check-only` stops after ownership checking. `-print-typed-ast` shows the
typed program including planned cleanup.

## Repository map

### Root

- `README.md` contains user-facing setup, build, test, and usage notes.
- `makefile` is the main local build and test entry point.
- `compile` wraps `blink`, `llc`, and `clang` for native compilation.
- `Dockerfile` defines the Debian, OCaml, Clang, and LLVM 16 toolchain.
- `compose.yaml` mounts the checkout at `/workspace` in the dev container.
- `examples/` contains consolidated standalone feature demonstrations and
  `classes/`, `generics/`, `lambdas/`, `modules/`, and `interfaces/` topic folders.
  `examples/README.md` indexes the runnable programs and expected results.
- `tests/` contains additional `.bl` fixtures not wired into Dune directly.
- `runtime/stdlib/` contains importable standard modules.
  `matrix.bl` exports `Matrix`, `from`, `zeros`, `ones` and `ident`.
  Typing rewrites `a @ b` to `a.dot(b)`
  for the resolved `std.matrix.Matrix` class. Both operands are borrowed.
  `inverse()` and `det()` borrow their receivers and share the partial-pivoted
  LU step in `factorColumn`. A missing pivot makes `det()` return zero and
  `inverse()` exit with status 1.
  Direct `from` calls with unique f64 arrays use the private `take` helper
  with the static length. The private `allocate` wrapper supplies fresh
  storage for `zeros`. Matrices own their buffers and return by move.
  `collections/list.bl` defines `List<T>` and `collections/linked_list.bl`
  implements a circular doubly linked `LinkedList<T>` with caller-owned payloads.
- `LICENSE` contains the project license.

Generated root artifacts include `blink`, `new_output.ll`, `new_output.s`,
`new_output.o` and `new_output.ptx`.
They are ignored and should not be committed.

### Frontend entry points

- `frontend/src/blink.ml` defines the CLI and optimization flags.
- `frontend/src/compiler.ml` sequences parse, type, desugar, and FFI phases.
- `frontend/src/dune` builds the CLI executable and public compiler library.
- `frontend/dune-project` holds Dune project and package metadata.
- `frontend/blink.opam` describes OCaml dependencies.
- `frontend/.ocamlformat` contains frontend formatting configuration.

### Source AST

- `frontend/src/ast/ast.ml` defines the parser-facing AST.
- AST nodes carry `Util.Range.t` source locations.
- This tree preserves source-level constructs and optional annotations.
- Top-level variables use the `Global` declaration variant with the same
  variable declaration payload as local `Decl` statements and the same export
  wrapper as functions and classes.
- `frontend/src/ast/dune` exposes the AST library.

### Parsing

The module implementation lives in `frontend/src/modules/` as the standalone
`blink.modules` library. DFS loads a dependency-first graph with cycle detection.
Per-file name resolution enforces exports and lexical scope before combining
declarations for typing. Module-owned symbols, classes, interfaces, and globals
have stable internal identities; entry `main` and `@C` symbols retain exact names.
Shared C signatures are reconciled by typing. Import/export metadata stays in the
frontend; globals cross the native FFI as ordinary resolved declarations.
Imports support module namespaces (`import helper as h;`) and selected exports
(`import answer, Box, from helper;`), with an optional trailing comma in named
lists. Named imports are validated eagerly and reuse defining-module identities;
locals may shadow them. Import names cannot collide with top-level declarations
or module aliases. Imported names are not re-exported. `from` is reserved in
imports but allowed as a function name and after a dot.
See `frontend/src/modules/README.md` for implementation notes, `examples/modules/`
for a runnable example, and `runtime/stdlib/io.bl` for bootstrap `std.io` using libc.
Module interfaces are inferred from `.ml`, without module `.mli` files.

- `frontend/src/parsing/lexer.mll` defines keywords, literals, and tokens.
- `frontend/src/parsing/parser.mly` defines syntax and precedence.
- `frontend/src/parsing/parse.ml` drives the incremental Menhir parser, splits
  closing type angles from compound operators when required by parser state, and
  wraps lexer and parser error handling. The parser uses the menhirLib runtime.
- `frontend/src/parsing/dune` configures ocamllex and Menhir.

Single-quoted character literals are byte values. The `char` type spelling
aliases `u8`, so characters use ordinary integer promotion. The desugared
`Char of char` constructor is appended to the expression variants and crosses
the bridge as an immediate byte code, lowered through the existing `u8` path.

Named refinements such as `type Natural = { v: i32 | v >= 0 };` store the
base in the alias target and the located binder and predicate in the optional
`refinement` field. The parser checks binder use. Alias expansion checks
integer bases and Boolean predicates, preserving each inherited predicate's
binder and source location. Alias targets use `AliasType`, `AliasNot` and
`AliasBinary`. Resolve names in all operands with `map_alias_target`.
Compositions require named refinements with identical integer bases.
Each reference in a typed formula groups the operand's inherited clauses
before applying `not`, `xor`, `and` or `or`. See `FORMAL_VERIFICATION.md`.

When adding syntax, update the lexer, parser, AST, and parser tests together.
Preserve source ranges on newly constructed parser nodes.
Check operator precedence explicitly for new unary or binary operators.

### Typing

- `frontend/src/typing/typed_ast.ml` defines the typed representation.
- `frontend/src/typing/type.ml` builds contexts and types declarations.
- `frontend/src/typing/type_stmt.ml` types statements and expressions.
- `frontend/src/typing/type_util.ml` provides type rules and helpers.
- `frontend/src/typing/type_aliases.ml` expands transparent top-level aliases
  after module resolution and before generic specialization. Alias declarations
  retain located names and targets in the source AST; none reach the typed AST.
- `frontend/src/typing/tctxt.ml` stores locals, globals, classes, interfaces,
  prototypes, and compilation-local generic state.
- `frontend/src/typing/generics/nominal_generics.ml` specializes generic classes
  and interfaces before typing concrete declarations; newly discovered instances rebuild compilation
  contexts.
- `frontend/src/typing/generics/generic_types.ml` shares specialization identities
  and parameter/array validation between nominal types and functions.
- `frontend/src/typing/generics/generics.ml` owns generic signature matching,
  substitution, specialization identities, and pending instances.
- `frontend/src/typing/conversions.ml` converts source AST types.
- `frontend/src/typing/pprint_typed_ast.ml` prints typed trees for diagnostics.
- `frontend/src/typing/dune` exposes the typing library and includes the
  `generics/` subdirectory without adding another module namespace, so base typing
  files can use `Generics`, `Nominal_generics`, and `Generic_types` directly.

Type failures are reported with source locations through `type_error` helpers.
Host code supports `Unique<T>` for classes with scalar or owned fields and
fixed-size arrays of scalars or owners in locals, required fields, parameters,
and results. `Type_util.contains_owner` recognizes owners recursively inside
tuples and arrays. Stack arrays containing owners are restricted to locals.
The parser recognizes the unqualified type constructor and keeps `unique`
and `move` contextual.
Source and typed trees use `TUnique`.
`unique [1, 2]` wraps an ordinary heap array in the source AST's `Unique` node.
A separating space distinguishes it from indexing a variable named `unique`.
The expected owner type supplies the element type and length for `unique []`.
Typing records owner references and move operands with source ranges. It
checks types, valid ownership targets, binding declarations, and signatures.
`TBorrow` distinguishes read-only and mutable parameters for concrete classes,
unique scalar arrays, and stack or heap arrays of uniquely owned class instances.
It also represents iterators over uniquely owned class elements.
Source and typed `ForEach` retain the optional located borrow
prefix. `Borrow` records an explicit call argument. The lexer reserves `mut`
and the parser reuses the bitwise `&` token. Desugaring erases the borrow types.

Type aliases use `type Callback = (i32) -> i32;` and support exports, imports,
forward references, and concrete generic targets, without alias type parameters.
Typing validates unused declarations and expansion rejects cycles. Nominal targets
keep their defining-module identities and share ordinary generic instances.
Keep constness and class context intact when extending context operations.
Function prototypes and definitions are collected before bodies are checked.
The GPU frontend records execution space for `@device` helpers and
`@global` kernels. Both can read the execution-configuration built-ins and call
`@device` helpers directly. Host launches use `kernel<<<grid, block>>>(args)`.
Typing checks the target, geometry, and kernel arguments. GPU programs stop at
the typed AST in `-check-only` mode. GPU code generation lowers device
definitions and built-in reads to LLVM's NVPTX target. A CUDA program with a
host `main` also lowers launch statements into the native program. CUDA kernels
can index fixed-size arrays and read and write scalar fields of concrete class
instances. Supported class fields include scalars, concrete class references,
and fixed-size arrays of supported types. CUDA launches from Blink host code require
explicit transfer directions for arrays and classes. Use parameter names in
`@global(in=[a, b], out=[result])`. Bare `@global` marks a kernel entry point
for scalar launches and device-image generation. See `examples/cu/`.
Modules and CUDA `@global` and `@device` function bodies can declare block
shared scalars and flat fixed-size arrays as `shared name: Type;`. A module
can export these declarations for use in CUDA device code. Typing checks the
CUDA target, the storage type, and the execution space of accesses. Each block
gets its own uninitialized instance, with the scope of the declaration.
CUDA device code can call `sync()` to synchronize a block and make earlier
shared and global memory accesses visible within that block. The parser treats
`sync` as an identifier. Call typing checks the execution space, CUDA target,
and signature, then resolves the call to `llvm.nvvm.barrier0`. The CUDA backend
declares the intrinsic before lowering function bodies.
Classes track fields and method headers in a separate class context.
Generic top-level functions use `fun identity<T>(value: T) => T` syntax. The source
AST binds located `TParam` types before module resolution. Calls and function
values infer concrete type arguments from arguments and expected signatures;
there is no explicit call-site specialization syntax. Typing registers concrete
headers before checking queued instance bodies, including recursive instances.
The final typed program contains only concrete functions; the desugared AST and
native bridge contract are unchanged. Instances are cached per compilation, with
limits of 4096 instances and 128 entries in a requesting chain. Generic prototypes
require matching definitions; generic methods, main and @C declarations
are unsupported. Dependent bodies are checked only when instantiated. Generic classes use
`class Box<T>` declarations, `Box<i32>` types, and `new Box<i32> { ... }`.
Class type arguments are explicit and invariant. Function inference matches
parameters inside class applications. Class parameters bind before module
resolution and apply to fields, methods, constructors, and nested annotations.
Specializations register before recursively expanding their members and reuse
concrete class layouts; the typed/desugared AST and bridge contract stay concrete.
Classes may implement ordinary or generic interfaces. Generic classes and
interfaces share a compilation-local specialization coordinator and the same
specialization limits as generic functions. Generic interfaces use
`interface Value<T>` and `class Box<T> impl Value<T>`. Interface type arguments
are explicit and invariant; generic function inference follows both interface
values and concrete classes' validated implementation arguments. Each class
can implement at most one specialization of an interface template. Source
interface declarations carry `iparams`, and source class `impls` are located
types traversed by binding, resolution, and substitution. Only concrete
interfaces and implementation names reach the typed AST and backend.
Generic parameters on functions, prototypes, classes, and interfaces may carry
one interface bound, such as `<T impl Value<U>, U>`. Source parameters store a
located `pname` and optional located `bound`. AST traversal and module resolution
preserve these bounds. `Generic_types.check_constraints` is shared by function
requests and nominal specialization validation; actual class types must explicitly
implement the exact required interface, while interface types match exactly.
Bounds validate arguments without contributing to inference. Typed/desugared
representations and the backend remain concrete. See `examples/generics/README.md`
for user-facing generics documentation.

Language interfaces declare required fields and method prototypes; classes opt
in with `impl` and must supply same-name, exactly typed fields and methods with
exactly matching ordered parameter and return types. Interface fields have
explicit types and no initializers. Mutable requirements need mutable fields;
read-only requirements can match mutable or constant fields. Validate field
requirements after class field types are inferred. Interfaces support `export`
and qualified imported names. Typing inserts class-to-interface conversions,
and lowering supplies ordered method tables and
interface calls. See `examples/interfaces/`.
Runtime interface values contain an object pointer and a shared method-table
pointer, passed as an LLVM aggregate. Shared tables contain ordered method
pointers and field byte offsets for each concrete class/interface pair.
Conversions preserve object identity and
do not allocate a wrapper. Keep interface value types distinct from class and
array types whose LLVM values are pointers.

Tuples use `(value, position)` expressions and `(string, i32)` types, with two
or three elements per tuple. `TTuple` is a value type distinct from `TRef` in
each AST. Local `let` and `const` destructuring put the optional annotation
after the whole pattern: `let (value, position): (string, i32) = result;`.
Patterns nest and `_` discards a value. Typing checks the initializer before
binding any names, rejects duplicate bindings, and lowering evaluates the
initializer once. Tuple indices are compile-time integers; positions are
read-only, while ordinary mutable tuple bindings can be reassigned. Tuples without owners
copy values and preserve reference-element identity. Owning tuples are move-only. Defaults
are constructed element by element. Tuples integrate with aliases, generic
specialization, fields, arrays, interfaces, and closure conversion. Module
globals support tuples whose elements have supported global types. Tuple
equality, tuple types in C ABI signatures, destructuring assignment, and
patterns in loop headers are unsupported. Function type argument lists retain their
meaning: `((i32, i32)) -> i32` takes one tuple argument.

### Verification

`frontend/src/verification/` defines the `blink.verification` library.
`logic.ml` defines solver-independent expressions indexed by integer or
Boolean sort. Equality requires matching sorts and obligations have Boolean
goals. `Symbolic.value` packages an expression with its sort and optional
known constant for storage in a common environment.
`Z3_solver.prove` checks one obligation in a fresh context and returns a proof
status or counterexample. `Typing.Type.type_prog` returns the typed program
and structured verification steps for each relevant concrete body. Typing
allocates stable local identities and retains source scopes and locations.
It isolates nested lambdas and discards steps from specialization retries.
Alias expansion registers refined signatures for named, non-generic host
functions by resolved name. Typing records checks for direct call arguments
and returned expressions, including calls whose results are unused. Keep
conditional calls in their selected arms and loop tests at the loop head.
Functions with refined signatures or contracts require direct calls.

Source `fdecl` and `proto` share a contract payload of located expressions.
`typing/type_aliases.ml` checks predicates in the pure function context and
stores typed contracts with refined signatures. `verification/contract.ml`
substitutes scalar bindings and reports failed conditions. `Flow` freezes
entry parameter values for postconditions. Each contracted `Invoke` step and
its typed call expression share a compilation-local identity. Prove requirements
using the actual arguments before assuming path-guarded guarantees for the
fresh result. Check explicit returns and void fallthrough. An assertion
produces only a verification step and is proved before becoming a fact.

`Verification.Flow.check_program` runs before ownership in both normal and
`-check-only` modes. `flow.ml` tracks versioned integers and Booleans,
branch facts and loop exits. A saved comparison refers to the versions
read when the comparison ran. Evaluate plain definitions on demand in the
state where they were written. Prove every refined initializer and write before assuming
its equation and inherited predicates. Branches share one decision across all
merged values. Loops forget exact values of changed locals at an arbitrary
iteration and preserve checked refinements. Keep break exits separate from
failed loop tests. Assume parameter refinements on entry and verify their
writes. Model each ordinary call result as a fresh value with its declared bounds
and predicates. Keep ordinary callee bodies out of caller proofs.

`pure fun` shares the regular function declaration and lowering path.
`typing/purity.ml` registers scalar headers for refinement predicates, checks
the body before constant folding, and rejects cycles in direct pure calls.
`verification/pure.ml` indexes typed pure definitions by resolved name and
expands direct calls in a fresh lexical scope. Keep shadowed callbacks opaque.
`Logic.definedness` guards divisor checks by the selected conditional arm
and preserves checks for evaluated arguments and local initializers.

`symbolic.ml` translates typed arithmetic and predicates. `refinement.ml`
constructs obligations, checks divisors, and reports failures. Verification
and desugaring share `Typed_ast.compound_operator` for assignments including
`%=`. Proofs assume arithmetic stays in range. Only ordinary base types reach
ownership and lowering. See `FORMAL_VERIFICATION.md`.

### Ownership

The compiler calls `Ownership.check_program` once after `Typing.Type.type_prog`
has finished generic specialization. The Dune library `blink.ownership` depends
on `blink.typing`. Both sides use `Typing.Typed_ast.program`. Ownership needs
only the concrete AST, so typing contexts stay in the type checker.

`frontend/src/ownership/ownership.ml` visits functions, methods, field defaults
and annotations. `analysis.ml` checks each body, including nested lambdas.
It tracks located reads and moves, joins reachable branches, saves return
values before cleanup, and inserts drops or calls to cleanup functions.
`borrowing.ml` tracks overlapping access paths for calls and loops. Both statement
and expression calls evaluate arguments left to right. Nested calls inherit
active borrows and release their own borrows on return. A mutable borrow
cannot invalidate a pending store, index operation or array iteration.
For arrays of uniquely owned class instances, `for &user in users` and
`for &mut user in users` borrow a dynamically indexed element for the body
of each iteration. Borrowed bindings never enter the set of owners scheduled
for cleanup.
`cleanup.ml` generates one typed function for each concrete class
with owned fields or a `fun drop()` method. It calls the destructor while the
fields are live, destroys the children in reverse declaration order, then
frees the parent. Only the generated helper may invoke the destructor.
Inside the method, `this` allows field access and cannot be transferred.
Explicit `free` on an unmanaged allocation skips the destructor.
Classes with owned fields require `unique` construction and all owned fields.
Tuple and array cleanup helpers are shared per concrete type. Tuple projections
and reverse index loops destroy elements before freeing any heap storage.
Stack arrays never free their storage. Destructuring transfers each named
element and drops discarded owners. Partial moves are unsupported.
Field and element replacement preserve the receiver, index and replacement
in temporaries. Mixed ownership uses a null pointer for moved classes and
arrays or a compiler-generated boolean for a tuple.
Mutable owner assignments evaluate the replacement once and drop any remaining
old value before restoring the binding. Loop analysis joins initial entry,
fallthrough and `continue` to a fixed point. It joins `break` with normal exits
separately. Each loop tracks only its own edges, after dropping the locals of
exited scopes. A consuming `while` test lowers to a guard with an explicit
`break` so both outcomes see the transfer. Desugaring erases the owner type
and reuses ordinary declarations, class and array pointers, and `Free`,
keeping the bridge unchanged.
During array iteration the analysis protects the array and each owning
ancestor from moves and reassignment until the loop releases its pointer.

### Desugaring

- `frontend/src/desugaring/desugared_ast.ml` defines the backend-facing AST.
- `frontend/src/desugaring/desugar.ml` coordinates the lowering pass.
- `frontend/src/desugaring/desugar_stmt.ml` lowers statements and expressions.
- `frontend/src/desugaring/desugar_class.ml` lowers classes and methods.
- `frontend/src/desugaring/desugar_lambdas.ml` lifts lambdas and environments.
- `frontend/src/desugaring/desugar_util.ml` contains shared lowering helpers.
- `frontend/src/desugaring/conversions.ml` converts typed AST types.
- `frontend/src/desugaring/pprint_desugared_ast.ml` prints lowered trees.
- `frontend/src/desugaring/dune` links the native backend archive.

Desugaring removes constructs the backend does not understand directly.
For example, methods are extracted into functions and lambdas are lifted.
The final program includes the selected optimization level and global
declarations. Host globals support scalars, strings, and tuples of supported
types with constant initializers. Typing resolves dependencies and rejects
cycles before lowering. CUDA shared module declarations go into the device image. The
desugared program's fifth field holds module variable declarations. Locals and
module variables share the `vdecl` payload, which carries either an initializer
or the block shared storage tag. The sixth field is the interface `idecl` list.
Each desugared class owns an `impls`
list of interface names and ordered method symbols. Classes without interfaces,
including generated closure and environment structs, use `impls = []`.
Interface `idecl` records carry their field requirements after the name and
method prototypes. Field slots and method slots are independent. Interface
projections lower to a receiver, field slot, and value type, with receiver
evaluation preserved through assignments and lambda lifting.
The external `convert_caml_ast` declaration is the OCaml side of the FFI.
Desugared class fields carry an optional initializer. CUDA device class
layouts carry field types and names without host initializers or methods.
Array expressions carry an `on_heap` boolean: `new [...]` sets it, while ordinary
literals and default initializers clear it. The desugared `Array` fields are
elements, array type, and `on_heap`, in that order; the bridge preserves the flag
and codegen selects heap allocation or stack storage without changing array types.
The appended tuple constructors are `TTuple of ty list`,
`Tuple of exp list * ty`, and `TupleProj of exp * int * ty`. Their C++ bridge
counterparts preserve the element order. LLVM represents tuples as inline
struct values, constructs them in source evaluation order, and extracts tuple
positions with aggregate operations. Class and array elements remain pointers;
nested tuples and interface values remain aggregates.

### Utilities

- `frontend/src/util/range.ml` and `.mli` implement source ranges.
- `frontend/src/util/constants.ml` and `.mli` hold shared constants.
- `frontend/src/util/optimization_level.ml` and `.mli` define optimization levels.
- `frontend/src/util/gpu.ml` defines execution spaces and GPU built-in names.
- `frontend/src/util/dune` builds the utility library.

### Backend bridge

- `backend/main.cpp` exposes the FFI entry points for native and GPU emission.
- `backend/include/bridge/` declares C++ AST types and converters.
- `backend/src/bridge/` implements conversions from OCaml runtime values.
- Bridge files are divided into `types`, `exp`, `stmt`, `decl`, and `prog`.

The bridge depends on the concrete OCaml runtime representation of variants,
records, tuples, lists, and booleans.
Constructor order and field order are therefore part of the FFI contract.
Changing `desugared_ast.ml` usually requires a matching bridge change.
Do not assume the C++ compiler will detect a mismatched OCaml layout.
Exercise every changed constructor through a backend or end-to-end test.

### LLVM code generation

- `backend/include/codegen/` declares the generator and visitor helpers.
- `backend/src/codegen/` implements type, expression, statement, declaration,
  and lvalue lowering.
- `backend/include/codegen/generator.h` defines lowering state and visitors
  for one LLVM module.
- `backend/src/codegen/module.cpp` configures each module's target machine and
  data layout, runs the optimization pipeline, and writes textual IR.
- `backend/src/codegen/native.cpp` registers the native target, declares the
  host runtime, and runs the native module pipeline.
- `backend/src/codegen/gpu.cpp` registers LLVM's NVPTX target, lowers GPU
  built-in reads, and emits PTX.
- `backend/src/codegen/shared.cpp` lowers CUDA block shared declarations.
- `backend/src/codegen/class_transfer.cpp` checks host and CUDA layouts and
  emits buffer descriptors with the offsets and types of reference fields.
- `runtime/cuda_launch.c` loads embedded PTX, executes synchronous launches,
  and copies array and class arguments through temporary device buffers.
  It follows the reference descriptors from `runtime/cuda_launch_abi.h`,
  combines transfer directions for aliases and cycles, and copies data ranges
  directly around reference slots. It writes the corresponding device
  addresses into those slots before launch.
- `backend/include/util/` and `backend/src/util/` provide debug and print tools.
- `backend/CMakeLists.txt` discovers OCaml and LLVM and builds `libbackend.a`.

`CompilationModule` owns its LLVM context, module, and target machine.
The pipeline registers the requested LLVM target before constructing the
module and can configure its triple, CPU, features, and relocation model.
`Generator` borrows the configured module and owns its lowering visitors.
It also tracks local variable storage, class/struct metadata, and loop branch
targets.
Program codegen declares classes and function prototypes, then emits function
bodies. The native pipeline declares its runtime functions before lowering
and runs the requested LLVM optimization pipeline after lowering.
Global storage is declared before function bodies and kept separately from local
variable storage. Reads and assignments share local-first address lookup.
Exported globals have one module-owned identity and storage location across
every import; source exports do not require LLVM external linkage.
The native module targets the build host and uses position-independent code.

### Tests

- `frontend/test/test_support.ml` checks diagnostic text across test suites.
- `frontend/test/frontend_test_support.ml` parses and type-checks source fixtures
  for frontend and module tests.
- `frontend/test/frontend_tests.ml` gathers parser, typer, and desugar suites.
- `frontend/test/module_{ast,loader,resolver}_tests.ml` test module phases.
- `frontend/test/stdlib_collections_tests.ml` runs the actual collections modules
  at O0/O2, checking circular links, indexed mutations against a model, payload
  ownership, interface inference, and exit(1) on invalid operations.
- `frontend/test/module_e2e.ml` tests multi-file native programs and CLI/wrapper
  behavior; `module_test_support.ml` provides reusable source fixtures.
- `frontend/test/test_parsing.ml` contains parser unit tests.
- `frontend/test/test_typing.ml` contains typing unit tests.
- `frontend/test/test_ownership.ml` covers call-scoped borrows, unique objects and
  arrays, invalid transfers, iteration, lexical cleanup, and lowering. Native tests in `e2e.ml`
  observe destruction order with the linker's `--wrap=free` at O0.
- `frontend/test/test_gpu.ml` covers GPU annotations, built-ins, and typing rules.
- `frontend/test/test_type_aliases.ml` covers alias syntax, source ranges,
  expansion, generic interactions, diagnostics, and transparent lowering.
- `frontend/test/test_contracts.ml` covers contract typing, calls, returns and assertions.
- `frontend/test/test_purity.ml` covers pure signatures, restrictions and call cycles.
- `frontend/test/test_verification.ml` checks Blink's proof obligations, symbolic
  arithmetic, refinement subtyping, control flow, writes, and counterexamples.
- `frontend/test/test_tuples.ml` covers tuple parsing, typing, destructuring,
  source ranges, diagnostics, inference, and lowering.
- `frontend/test/test_desugaring.ml` contains lowering unit tests.
- `frontend/test/test_interfaces.ml` tests interface parsing, typing and lowering.
- `frontend/test/test_generic_interfaces.ml` tests generic interface specialization,
  implementation inference, conformance, diagnostics, and concrete lowering.
- `frontend/test/e2e.ml` compiles source text through the complete pipeline.
- `frontend/test/backend_tests.ml` tests bridge/codegen with constructed ASTs.
- `frontend/test/backend_fixture_compiler.ml` builds those backend fixtures.
- `frontend/test/native_test_support.ml` builds compiler commands, checks CLI errors,
  and links and runs generated native code.
- `frontend/test/dune` defines all test and helper executables.

Native tests run in OUnit-managed temporary directories.
They verify generated files and expected process exit codes.
They require `llc`, `clang`, the standard `timeout` utility, and a previously
built native backend. Module native cases verify IR and execute at O0 and O2.

## Build and development

The most reproducible setup is the development container:

```sh
docker compose build
docker compose run --rm dev
```

Inside the container, or on a correctly provisioned host, build everything:

```sh
make
```

The build order matters.
The backend target creates `frontend/lib/libbackend.a`.
Dune then links that archive into the native OCaml executable.
The root `make` target already enforces this order.

Build only the backend with:

```sh
make backend
```

Build only the frontend after the backend archive exists with:

```sh
make frontend
```

For a direct frontend development loop:

```sh
cd frontend
dune build ./src/blink.exe
```

Clean generated CMake, Dune, LLVM, assembly, and native artifacts with:

```sh
make clean
```

The clean target is intentionally broad over generated build artifacts.
Do not place hand-written `.ll`, `.s`, or `.o` files at the repository root.

## Running programs

Compile a source file to LLVM IR:

```sh
./blink -O0 examples/basics.bl
```

Compile and link a runnable native program:

```sh
./compile -O2 examples/basics.bl
./new_output.o
```

The optimization flag may appear before or after the filename.
Only one input file and one optimization flag are accepted.
The wrapper validates `.bl` filenames and rejects unknown options.
`-module-root DIR` sets the project import root (default: entry directory).
`-stdlib-root DIR` sets the root containing `io.bl` for `std.io` imports.
The wrapper finds `blink` beside itself and forwards root paths as quoted
arguments, so compilation from a different working directory is supported.
All generated output is written relative to the current working directory.
GPU programs generate `new_output.ptx` with `enable cuda;`. Place the CUDA
directive alongside imports, before declarations. One directive anywhere in
the import graph enables CUDA for the whole program. Blink loads the NVIDIA
driver during CUDA code generation
to detect the first visible GPU's architecture. Use `--cuda-arch` to override
detection or generate PTX without a visible CUDA device.
`./compile examples/cu/vector_add.bl` links a runnable host
executable when the CUDA Toolkit is installed. Device buffers that persist
across launches are future work.

## Test commands

Run the complete Dune test alias from the repository root:

```sh
make test
```

Run only fast frontend unit tests:

```sh
make test-unit
```

Run source-to-native integration tests:

```sh
make test-e2e
```

Run bridge and backend-focused native tests:

```sh
make test-backend
```

From `frontend/`, `dune runtest` is equivalent to the full test alias.
After a clean checkout, run `make` before native test suites.
When changing one phase, run its focused tests first, then `make test`.

## Change guidelines

Prefer small changes that preserve phase boundaries.
Do not bypass typing by teaching codegen to recover missing type information.
Do not send source-only constructs through the desugared AST without a plan.
Keep diagnostics attached to the most specific available source range.
Use existing AST conversion helpers instead of duplicating type mappings.
Keep OCaml and C++ representations synchronized at the FFI boundary.
Avoid committing generated compiler output or build directories.
Prefer full, deep fixes rather than band-aid fixes to specific problems.

Follow KISS and DRY principles throughout the project.
Before adding logic, search for an existing implementation that can be reused.
If the same new behavior would be implemented in multiple files, extract it
into an appropriately scoped shared function, module, visitor helper, or test
utility and call that implementation from each site.
Keep abstractions focused on actual reuse; do not add indirection for logic that
is simple, isolated, and unlikely to be repeated.
There should be one authoritative implementation of each shared rule or
conversion so later fixes do not need to be synchronized across copies.

OCaml code should follow `frontend/.ocamlformat`.
Run `dune fmt` from `frontend/` when formatting frontend changes.
C++ code should follow `backend/.clang-format`.
Format touched C++ files with `clang-format` when available.
Match existing naming and visitor patterns in nearby backend code.

### Adding a language feature

Typical touch points are:

1. Add tokens in `lexer.mll` if the syntax introduces new lexical forms.
2. Add grammar and precedence rules in `parser.mly`.
3. Extend `ast.ml` and parser tests.
4. Extend `typed_ast.ml`, type rules, contexts, and typing tests.
5. Extend `desugared_ast.ml` and the appropriate lowering modules.
6. Update every affected C++ bridge converter.
7. Add LLVM lowering in the matching codegen visitor.
8. Add desugaring, backend, and end-to-end coverage as appropriate.
9. Run formatting, `make`, and `make test`.

### Changing the desugared AST

Treat this as a cross-language interface change.
Compare each modified OCaml constructor with its converter in
`backend/src/bridge/`.
Verify constructor tags, record fields, tuple positions, and optional values.
Update C++ types in `backend/include/bridge/` before changing codegen users.
Add a native test that forces the changed value across the boundary.
A frontend-only unit test is not sufficient for this class of change.

### Changing LLVM codegen

Check generated IR validity as well as runtime behavior.
Use a backend fixture when parsing and typing are irrelevant to the case.
Use an end-to-end test when source syntax or frontend lowering is involved.
Remember to maintain `breakTargets` and `continueTargets` for nested loops.
Keep allocas and environment state scoped consistently with existing visitors.
Test at `-O0` first; optimized builds can hide malformed or unstable IR.

### Changing dependencies or build configuration

OCaml dependencies originate in `frontend/dune-project`.
`frontend/blink.opam` is generated by Dune; edit the project metadata first.
If dependencies change, update the Docker image setup as needed.
LLVM component linkage is declared in `backend/CMakeLists.txt`.
Keep LLVM assumptions compatible with version 16 unless upgrading deliberately.
Rebuild the Docker image after Dockerfile or dependency changes.

## Validation checklist

Before handing off a code change:

- Inspect `git diff` for accidental generated files.
- Format all touched OCaml and C++ sources.
- Build the backend before linking a fresh frontend.
- Run the narrowest relevant unit test while iterating.
- Run `make test` for changes that can affect compiler behavior.
- Compile and run a representative file from `examples/` when appropriate.
- Confirm failures include useful source locations when diagnostics changed.
- Confirm new desugared variants have matching bridge coverage.
- Note any required toolchain or test limitation in the handoff.

## Known constraints and sharp edges

The frontend and backend are linked into one native executable.
This makes the backend archive a prerequisite even for some frontend builds.
The OCaml/C++ bridge is positional and lacks a versioned schema.
The compiler writes a fixed `new_output.ll` filename.
Parallel compiler invocations in the same directory will collide.
The `compile` script also uses fixed assembly and executable filenames.
Run concurrent compilations in separate working directories.
Native tests depend on host execution and expected process exit codes.
The project currently targets the native host rather than cross-compiling.
Class references are already pointers; collections use those references for
node links. Freeing is shallow: clear a linked list before freeing its object,
and free caller-owned stored objects separately. Invalid collection indices
and empty-end access terminate with exit(1). Negative list indices count from
the tail (-1 is last); insertion is before the selected element, with size()
reserved for appending.
Generic methods, interface inheritance, and several prospective
language features remain unsupported.
Use implemented examples and tests as the source of truth for syntax.

## Where to start

For CLI behavior, start at `frontend/src/blink.ml`.
For pipeline behavior, start at `frontend/src/compiler.ml`.
For syntax, start at `lexer.mll`, `parser.mly`, and `ast.ml`.
For type errors, start at `type.ml`, `type_stmt.ml`, and `type_util.ml`.
For lowering, start at `desugar.ml` and follow the specialized modules.
For FFI bugs, compare `desugared_ast.ml` with `backend/src/bridge/`.
For bad LLVM IR, start at the relevant visitor in `backend/src/codegen/`.
For build or link failures, inspect `makefile`, Dune files, and CMake together.
For expected behavior, search `frontend/test/` before relying on examples alone.

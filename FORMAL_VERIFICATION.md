# Formal verification in Blink

This roadmap proposes compile-time refinement types and function contracts.
The first release targets partial correctness for scalar host functions.
If a function's preconditions hold and it returns normally, its postconditions
must hold. Termination proofs come later.

## Current parser support

Blink parses named refinements and displays them with `-print-ast`. Typing
requires an integer base and a Boolean predicate, even for unused aliases.

```blink
type Natural = { v: i64 | v >= 0 };
type Positive = { n: Natural | n > 0 };
type Even = { x: i64 | x % 2 == 0 };
type SmallEven = { x: i64 | x % 2 == 0 and x <= 100 };
```

The name before `:` binds the value within the predicate. The predicate must
use that name at least once and cannot refer to other variables. For example,
`{ n: i64 | v > 0 }` fails at `v`. Predicates currently support scalar literals,
the bound name, parentheses, and Blink's unary and binary operators.

Alias expansion retains every predicate in a chain, including through ordinary
aliases. Each predicate keeps its own binder, so `Positive` above means
`{ n: i64 | n >= 0 and n > 0 }`.

## Reading order

1. [Hoare Logic I](https://softwarefoundations.cis.upenn.edu/plf-current/Hoare.html)
   and [II](https://softwarefoundations.cis.upenn.edu/plf-current/Hoare2.html) —
   derive proof obligations for assignments, branches, and loops.
2. [Dafny tutorial](https://dafny.org/dafny/OnlineTutorial/guide) —
   practice writing contracts, invariants, and termination measures.
3. [Refinement Types: A Tutorial](https://arxiv.org/abs/2010.07763) —
   learn how logical implication establishes refinement subtyping.
4. [Programming Z3](https://theory.stanford.edu/~nikolaj/programmingz3.html)
   and [OCaml examples](https://github.com/Z3Prover/z3/blob/master/examples/ml/ml_example.ml) —
   practice checking formulas and extracting counterexamples.
5. [LLVM 16 Language Reference](https://releases.llvm.org/16.0.0/docs/LangRef.html) —
   review integer overflow, poison, and the `nsw` and `nuw` flags before modeling arithmetic.

## Additional references

- [Why3 documentation](https://www.why3.org/doc/) — how a verifier generates proof obligations and sends them to provers.
- [Liquid Haskell tutorial](https://ucsd-progsys.github.io/liquidhaskell-tutorial/) — examples of refinement types in real programs.
- [Z3 Guide](https://microsoft.github.io/z3guide/) — solver examples and supported theories.
- [SMT-LIB](https://smt-lib.org/) — the standard syntax for inspecting and replaying solver queries.

## Z3 setup

The `blink.verification` library uses the [Z3 OCaml bindings](https://opam.ocaml.org/packages/z3/).
`Verification.Z3_solver.prove` checks a `Verification.Logic` obligation and
returns `Verified`, `Counterexample` with integer assignments, or `Unknown`
with a reason. The logic uses mathematical integers. `Verification.Refinement`
translates integer comparisons, Boolean connectives, and remainder with a
positive constant divisor. Remainder follows the sign of the dividend.
The [Z3 OCaml API](https://github.com/Z3Prover/z3/blob/master/src/api/ml/z3.mli)
lists the types and functions for constructing formulas and reading models.

```sh
eval "$(opam env)"
(cd frontend && opam install . --deps-only --with-test)
ocamlfind query z3
make
```

Dune generates `frontend/blink.opam` from `frontend/dune-project`. The Docker
image used for development and CI installs dependencies from that same file.

Keep the logical AST independent of Z3. Isolate the bindings in
`frontend/src/verification/z3_solver.ml` and support SMT-LIB dumps for debugging.
For each goal, ask Z3 whether the assumptions and the negated goal can both hold.
Only `unsat` proves the goal. For `sat`, report a counterexample. Treat
`unknown`, timeouts, and solver errors as unverified.

## Implementation milestones

| Stage | Deliverable | Acceptance test |
| --- | --- | --- |
| M1 | Standalone OCaml logic AST and Z3 adapter | Prove `a >= b ⇒ a - b >= 0` over integers. Remove the premise and get a counterexample. |
| M2 | Function contracts, assertions, and arithmetic safety | Check `requires` at calls and `ensures` at every return. Reject possible overflow in `x + 1`. |
| M3 | Named, anonymous, and dependent refinements | Accept a positive value as a natural number. Reject a negative initializer. |
| M4 | Mutable locals and path-sensitive reasoning | Verify both branches of the example below and invalidate stale facts after reassignment. |
| M5 | Loop invariants and termination measures | Prove invariant preservation and a decreasing, bounded measure for loops and recursion. |
| M6 | Array bounds | Prove safe fixed-size indexing and reject an index equal to the length. |
| M7 | Ownership-aware heap reasoning | Track which facts survive mutable borrows, method calls, and field updates. |
| M8 | Refinement inference | Infer simple predicates and check them with the existing verifier. |

For M2–M4, run verification after typing and generic specialization, before
ownership inserts cleanup. Preserve source locations for diagnostics. Model
integers with explicit range checks because Blink emits LLVM no-wrap flags.
Erase specifications before desugaring so the native bridge and ABI stay unchanged.

## First release target (M1–M4)

The proposed syntax below exercises refinement checking and modular calls.
Each branch must establish the precondition of `subtract`.

```blink
type Natural = { v: i32 | v >= 0 };

fun subtract(a: Natural, b: Natural) => Natural
    requires a >= b
    ensures result == a - b
{
    return a - b;
}

fun distance(a: Natural, b: Natural) => Natural {
    if a >= b {
        return subtract(a, b);
    }
    return subtract(b, a);
}
```

Swap the arguments in the final call to test that the verifier reports the
failed precondition at the call site and points back to its declaration.

Future work could let refinements with the same base type compose.

```blink
type PositiveEven = Positive and Even;
type NonZero = Positive or Negative;
type Odd = not Even;
type PositiveXorEven = Positive xor Even;
```

## Future research on integer overflow and wrapping

Compare how C++ and Rust handle signed and unsigned overflow in addition,
subtraction, and multiplication. Should Blink require proof that ordinary
arithmetic stays in range, check at runtime, or allow wrapping? Should wrapping
require an explicit operation such as `wrapping_add`?

Use `u32` addition at the maximum value as a test case. If adding one wraps to
zero, the verifier cannot assume `x + 1 > x`. Compare Z3 bit-vectors with
mathematical integers and explicit bounds or modular arithmetic. Check that
LLVM's `nsw` and `nuw` flags agree with the chosen rules at every optimization
level.

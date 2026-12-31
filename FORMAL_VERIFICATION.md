# Formal verification in Blink

Blink checks integer refinements, function contracts and assertions at compile time.
Normal compilation and `-check-only` run the same proofs. Specifications erase
before code generation and add no runtime checks.

After [building Blink](README.md#how-to-build-this-project), try these from the repository root.

```sh
./blink -check-only examples/verification/contracts.bl       # passes
./blink -check-only examples/verification/invalid_assert.bl  # fails for n = 0
```

## Implemented through M9

```blink
type Natural = { v: i32 | v >= 0 };
type Positive = { n: Natural | n > 0 };
type Even = { x: i32 | x % 2 == 0 };
type PositiveEven = Positive and Even;

fun subtract(a: Natural, b: Natural) => Natural
    requires { a >= b }
    ensures { result == a - b }
{
    return a - b;
}

fun main() => i32 {
    const answer: PositiveEven = subtract(50, 8);
    assert answer == 42;
    return answer;
}
```

The precondition lets Blink prove that subtraction returns a `Natural`.
The postcondition gives the caller the exact value 42, which proves both
`PositiveEven` and the assertion. Swapping the arguments fails at the call.

### Refinements and control flow

- A refinement binds a name to an integer value and requires a Boolean predicate
  that uses that name. Refining an alias preserves all inherited predicates.
  Combine refinements of the same integer base with `not`, `xor`, `and` and `or`.
- Blink checks initializers and every write to a refined binding, including
  compound assignments. It accepts a value when the known facts imply the
  target predicate. Unannotated arithmetic keeps its ordinary inferred type.
- The verifier tracks integer and Boolean values across assignments and branches.
  A saved comparison describes the values it read, even after a later write.
- Loops retain checked refinements but forget exact values of modified locals
  between iterations. Blink distinguishes `break` from a failed loop condition.
  It does not infer range bounds or general loop invariants.

### Contracts, assertions and pure functions

| Construct | What Blink checks |
| --- | --- |
| `requires { ... }` | The caller proves each condition. The function assumes it on entry. |
| `ensures { ... }` | The function proves each condition on every normal return, including void fallthrough. The caller can then use it. |
| `assert condition;` | Blink proves the condition using current values and retains it on that path. |

Each contract block is optional and accepts comma-separated conditions.
In postconditions, parameters refer to their **entry values** and `result`
refers to the returned value. Calls use the declared guarantees of the callee.

Refined signatures and contracts support direct calls to named, non-generic
Blink host functions across modules. Callers must prove refined arguments
and functions must prove refined returns. Contracts support integers, `char`,
Booleans and void returns. `main` cannot require preconditions or refined inputs.

A [`pure fun`](examples/verification/pure.bl) can supply reusable predicates.
Blink expands it during proofs. It may use scalar parameters, initialized local
`const` bindings, branches, returns and direct calls to other pure functions.
Recursion, mutation, loops, globals, lambdas and heap operations are excluded.

### How proofs work and where they stop

After typing and specialization, the [verifier](frontend/src/verification/)
runs before ownership checking. It asks Z3 whether the current assumptions
can hold while the goal is false. Only an unsatisfiable query proves the goal.
A failing proof can report a counterexample. An unknown result remains unverified.

Proofs assume integer arithmetic stays in range. Division truncates toward zero,
and divisors used in proofs must be provably nonzero. Blink proves partial
correctness and does not check termination or overflow. Wrapping semantics
and a possible `-check-overflow` flag remain open research questions.

## Future work

Array elements and class fields cannot yet carry refinements or supply
symbolic values to proofs. The following milestones are proposals.

### Fixed-size arrays

Start with one-dimensional host arrays of integers, characters and Booleans.

| Milestone | Goal |
| --- | --- |
| M10 — Bounds | Prove `0 <= i < length` for reads and writes using constants, guards, contracts and range-loop bounds. Decide when bounds checks are mandatory. |
| M11 — Values | Model literals, reads and writes with Z3 arrays. Track shared storage across aliases and discard stale facts after possible mutations. |
| M12 — Refined elements | Support `[Natural; 4]`. Check initialization and every write, including through aliases. Preserve the element guarantee on reads. |
| M13 — Contracts | Allow indexed reads in assertions and contracts. Snapshot parameter contents on entry and check refined array arguments and returns. |

### Class fields

Start with scalar fields such as `let balance: Natural = 0;`. Check defaults,
object construction and subsequent writes. Track fields by object identity
so a write through one reference updates what is known through every alias.

Extend assertions and contracts to field reads. Use ownership and borrowing
to identify which facts survive a call. When a call may mutate an object,
discard any field facts it could invalidate.

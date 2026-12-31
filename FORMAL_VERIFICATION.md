# Formal verification in Blink

Blink checks refinement types, function contracts and assertions at compile time.
The first release targets partial correctness for scalar host functions.
If a function's preconditions hold and it returns normally, its postconditions
must hold. Termination proofs come later.

## Checking local integers

Both `./blink -check-only main.bl` and normal compilation verify refined
`const` and `let` bindings in host functions. Save this example as `main.bl`. It passes with
`42`. Change the initializer to `-1` to see the failing value and the location
of the predicate. Check-only mode produces no LLVM output.

```blink
type Natural = { v: i32 | v >= 0 };

fun main() => i32 {
    const x: Natural = 42;
    return x;
}
```

Initializers may be integer literals, expressions Blink folds to integers,
copies of local integers, or arithmetic on those values. Blink retains
known initializer values and the predicates of verified annotations.
Direct calls can also supply a value with a declared refinement.
Refinement annotations on globals, fields, and nested types such as array
elements remain unsupported.
Successful checks leave ordinary integers in the program with no runtime cost.

## Named refinements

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
`{ n: i64 | v > 0 }` fails at `v`. The parser accepts a broader set of operators
than the verifier. Unsupported expressions fail verification when used.

Alias expansion retains every predicate in a chain, including through ordinary
aliases. Each predicate keeps its own binder, so `Positive` above means
`{ n: i64 | n >= 0 and n > 0 }`.

## Logical composition

Combine named refinements in a type alias. Every operand must resolve to a
refinement with the same integer width and signedness. For example, two
`i32` refinements can compose, while mixing `i32` and `u32` is a type error.

```blink
type Natural = { v: i32 | v >= 0 };
type Positive = { p: Natural | p > 0 };
type Negative = { n: i32 | n < 0 };
type Even = { e: i32 | e % 2 == 0 };

type PositiveEven = Positive and Even;
type NonZero = Positive or Negative;
type Odd = not Even;
type PositiveXorEven = Positive xor Even;
type NonZeroEven = (Positive or Negative) and Even;
type SmallPositiveEven = { x: PositiveEven | x <= 100 };

fun halve(n: PositiveEven) => Positive {
    return n / 2;
}
```

Operators appear below in decreasing precedence. Use parentheses to group
a combination explicitly.

| Operator | Requirement | Examples |
| --- | --- | --- |
| `not` | The operand is false. | `Odd` accepts `-3` and rejects `0`. |
| `xor` | Exactly one operand is true. | `PositiveXorEven` accepts `-2` and `3` and rejects `4`. |
| `and` | Both operands are true. | `PositiveEven` accepts `42` and rejects `3`. |
| `or` | At least one operand is true. | `NonZero` accepts both signs and rejects `0`. |

Each operand includes all inherited predicates. For example, if
`type Small = { s: Natural | s <= 10 };`, then `not Small` includes
negative integers as well as values above ten. Negation stays within the
base integer type. Every predicate must be defined, so a zero divisor
still fails under `not` or when the other side of `or` is true.

Use a composed alias anywhere a named refinement is supported. For example,
`halve` accepts a `SmallPositiveEven` argument. Its declared return follows
because the smallest positive even integer is two. Passing `3` fails at the
call and points back to the definition of `PositiveEven`.

## Refinement subtyping

A subtype relationship holds when every value of the source type satisfies
the target predicates. Every `Positive` is a `Natural`. The converse fails
because `Natural` includes zero.

An assignment concerns one specific value. Blink can use its initializer
and every previously verified predicate to prove the assignment.

```blink
type Natural = { n: i32 | n >= 0 };
type Positive = { p: i32 | p > 0 };

fun main() => i32 {
    const n: Natural = 42;
    const p: Positive = n;     // Passes because n equals 42.
    const zero: Natural = 0;
    // const q: Positive = zero;  // Fails because zero equals 0.
    return p;
}
```

When checking `p`, Z3 knows both `n = 42` and `n >= 0`. The target predicate
becomes `n > 0`. The annotation on `p` adds a guarantee while preserving
`p = n`. Copies and intermediate arithmetic retain these relationships.

Each source symbol carries its integer bounds and inherited predicates.
Ordinary integer conversion rules still apply. A cast that can change a source
value drops the predicates and requires a known converted value for checking.

## Symbolic arithmetic

Verification begins at an explicit refinement annotation. Blink follows
the local values and conditions needed for that proof. Other arithmetic receives
the usual type and constant-expression checks.

```blink
type Natural = { n: i32 | n >= 0 };
type Small = { v: Natural | v <= 100 };

fun main() => i32 {
    const a: Small = 10;
    const b: Small = 20;
    const c = a + b;
    const d: Natural = c * 2;
    return d;
}
```

Blink infers `i32` for `c`. The verifier remembers `c = a + b` without
synthesizing a refinement. Both inputs satisfy `Small` and retain the
equations `a = 10` and `b = 20`. Blink can therefore prove that `c * 2`
is positive and equals `60`. It can also prove that `a` is a safe divisor
even though the type `Small` alone permits zero.

Initializers and predicates support integer `+`, `-`, `*`, `/`, `%`, and
signed unary negation. Division truncates toward zero. A nonzero remainder
has the dividend's sign. Divisors must be provably nonzero, including in
intermediate expressions. A later guard cannot justify an earlier division.
Unsupported expressions such as field reads cannot directly establish a refinement.
An unsupported write to an ordinary integer discards its previous value.

**Overflow is outside the proof.** Arithmetic uses mathematical integers
and assumes each operation stays in range. Existing typing rules for literals
and constant folding still apply. Verification inserts no runtime checks.

## Path-sensitive reasoning and mutable locals

Every write to a refined integer must satisfy all its predicates. The check
uses the values available immediately before the write. After it succeeds,
Blink retains the new equation alongside the declared refinement. A copy
continues to refer to the value it read.

```blink
type Natural = { n: i32 | n >= 0 };
type Positive = { p: Natural | p > 0 };

fun example() {
    let x: Natural = 10;
    x -= 1;                     // x is 9
    const saved = x;
    x = 0;
    const p: Positive = saved;  // saved is still 9
    // x -= 1;                  // Fails because x is now 0
}
```

Plain assignment and `+=`, `-=`, `*=`, `/=`, and `%=` are supported.
A declaration without an initializer checks the usual default integer
value of zero. A later write cannot repair an earlier failed check.

Ordinary integer parameters start with the bounds of their base type.
Supported comparisons and Boolean combinations narrow possible values on
each branch. After a return, the verifier uses only paths that continue.

```blink
fun decrement(n: i32) {
    if n < 0 { return; }
    let count: Natural = n;
    if count > 0 {
        count -= 1;
    }
}
```

Without the second guard, `n = 0` would be a counterexample. When both
branches continue, the verifier relates changed values to the same branch
choice. If one path assigns `(x, y)` the values `(1, 2)` and the other
assigns `(2, 1)`, Blink can still prove `x + y == 3`. Unsupported guards
leave both alternatives possible.

### Loops

A loop may run zero times. For an arbitrary iteration, Blink preserves
unchanged bindings and saved copies. For outer locals the loop can write,
it retains base bounds and verified refinements. The starting value alone
cannot justify a decrement on every iteration.

Inside `while count > 0`, a `Natural` counter can safely be decremented.
Normal exit establishes that the condition was false. A `break` can leave
with a positive counter, so Blink considers it separately. A `continue`
returns to the next iteration. Each nested loop handles its own exits.
Range and collection iterators have fresh bindings. Blink does not infer
range limits, iteration counts, or general loop invariants, so some valid
programs require stronger evidence than this analysis can establish.

### M6 implementation

| Step | What the verifier records or checks |
| --- | --- |
| 6.1 | Per-body declarations, writes, conditions, exits, and lexical scopes from the final typing pass. |
| 6.2 | A new symbolic value for each write. Copies keep the version they read. |
| 6.3 | The condition in the true branch and its negation in the false branch. |
| 6.4 | Equations for values on paths that reach the next statement. |
| 6.5 | Refined mutable initializers, defaults, and every reachable update. |
| 6.6 | Arbitrary loop iterations, zero iterations, and separate break exits. |
| 6.7 | Source-level diagnostics and identical lowering for refined and plain integers. |

Run the [countdown](examples/verification/mutable.bl) and the
[failing decrement](examples/verification/invalid_write.bl) with `-check-only`.
The latter should report `count = 0` at the second decrement.

## Function parameters and return refinements

A direct call must establish each refined parameter using the facts available
at the call site. Each function must establish its declared result on every
reachable return, even if no caller uses the result.

```blink
type Natural = { n: i32 | n >= 0 };
type Positive = { p: Natural | p > 0 };

fun decrement(n: Positive) => Natural {
    return n - 1;
}

fun previousOrZero(n: i32) => Natural {
    if n > 0 {
        return decrement(n);
    }
    return 0;
}
```

The guard proves that the argument to `decrement` is positive. Inside
`decrement`, the parameter starts with the predicates of both `Positive`
and `Natural`. Reassigning it must preserve both. Widening the parameter
to `Natural` would allow `n = 0` and make the return invalid.

Blink verifies ordinary functions independently. Each invocation produces a fresh
symbolic value with the declared result's bounds and predicates. For example,
`const p: Positive = decrement(43);` fails because the signature permits a
result of zero. Saving the result in a local lets later reads refer to the
same value. Calling the function twice creates two independent values.
Recursive calls use the same rule. Termination and relationships between
the input and output are outside this milestone.

Direct calls to named, non-generic Blink host functions work across modules.
Prototypes must agree with definitions after transparent aliases expand.
A refined function cannot be used as a callback. Refined signatures on
methods, lambdas, generic functions, GPU functions and `@C` declarations
are unsupported. The entry point cannot require refined arguments.

### M7 implementation

| Step | What the verifier records or checks |
| --- | --- |
| 7.1 | Keep inherited predicates for signature annotations alongside the ordinary integer types. |
| 7.2 | Assume parameter refinements at entry and prove them again on each write. |
| 7.3 | Check each reachable return expression using the current branch and variable values. |
| 7.4 | Check arguments when calls execute, including ignored calls and repeated loop tests. |
| 7.5 | Give each call a fresh result constrained by its declared type. |
| 7.6 | Test diagnostics across modules, run native programs, and compare LLVM output with plain integer signatures. |

Try the [working example](examples/verification/functions.bl),
[invalid argument](examples/verification/invalid_argument.bl), and
[invalid return](examples/verification/invalid_return.bl) with `-check-only`.

### M8 implementation

| Step | What Blink checks |
| --- | --- |
| 8.1 | Parse alias expressions with grouping, precedence, qualified names and source ranges. |
| 8.2 | Preserve each predicate's binder and declaration in a recursive formula. |
| 8.3 | Resolve forward references and imported aliases, reject cycles, and check integer bases. |
| 8.4 | Translate the complete formula for assumptions and proof obligations, including divisor checks. |
| 8.5 | Use the formula for subtyping, mutable writes, branch facts, arguments and return values. |
| 8.6 | Check cross-module diagnostics, native execution and identical LLVM output for ordinary and composed signatures. |

Try the [composition example](examples/verification/composition.bl) and
[failed exclusive choice](examples/verification/invalid_composition.bl)
with `-check-only`.

### M8.5 — Typed symbolic values

Blink tracks integer and Boolean expressions in the same verification
environment. A saved comparison refers to the versions of its operands
that existed when it ran.

```blink
type Positive = { v: i32 | v > 0 };

fun choose(n: i32, enabled: bool) => i32 {
    const ok = enabled and n > 0;
    if ok {
        const checked: Positive = n;
        return checked;
    }
    return 0;
}
```

The true branch establishes both `enabled` and `n > 0`. Inserting `n = 0;`
between the declaration and the branch makes the refinement fail. The
saved Boolean still describes the original input. Each ordinary Boolean
call has a fresh result, so testing the same call twice need not produce
the same answer.

The solver-independent expression type enforces operand sorts. Equality
accepts two values of the same sort, arithmetic requires integers, and
obligations require Boolean goals. Branch choices use Boolean variables.
The verifier checks divisors before using a comparison as evidence.
Refinement aliases still require an integer base. String contents and
object fields have no symbolic model yet.

### M8.6 — Pure functions

A direct call to a `pure fun` can appear in a refinement or supply evidence
for a proof in ordinary code. The helper can appear after its first use.

```blink
type Digit = { c: char | isDigit(c) };

pure fun isDigit(c: char) => bool {
    return c >= '0' and c <= '9';
}

fun use(c: char) {
    if isDigit(c) {
        const digit: Digit = c;
    }
}
```

Blink expands the same typed function body for both calls above. The guard
establishes the two comparisons on the current value of `c`. Assigning a new
value to `c` would invalidate that evidence. A call written in executable
code runs normally. Calls that appear only in a refinement generate no
runtime checks.

- Use a top-level, non-generic Blink host function. Parameters and the result
  must be integers, `char` or `bool`, including transparent aliases. Refined
  signatures, methods, external declarations and GPU functions are excluded.
  A prototype and its definition must agree on `pure`.
- Use parameters, initialized local `const` bindings, `if`/`else`, and value
  returns. Assignments, loops, globals, lambdas and heap operations are
  rejected, even in unused helpers.
- Use arithmetic, comparisons, Boolean operations, conditional expressions
  and direct calls to other pure functions. Named and qualified imports
  work. Blink rejects direct and indirect recursion. Arithmetic follows the
  verifier's existing in-range assumption and integer conversion rules.
- The verifier evaluates arguments once and models branches with typed
  if-then-else expressions. A division in one arm needs a nonzero divisor
  only when that arm runs. An argument or initializer that executes still
  needs a safe divisor even if the result goes unused.

Try [the digit example](examples/verification/pure.bl) and
[the rejected character](examples/verification/invalid_pure.bl).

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
returns `Verified`, `Counterexample` with integer and Boolean assignments,
or `Unknown` with a reason. The logic uses mathematical integers and Booleans. `Verification.Symbolic`
translates integer comparisons, arithmetic, and Boolean connectives.
`Verification.Flow` tracks value versions and path conditions.
`Verification.Refinement` builds and checks obligations for those values.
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
| M2 | Named refinement typing and expansion | Preserve inherited predicates and reject non-Boolean constraints. |
| M3 | Immutable local verification and compiler integration | Accept `const x: Natural = 42;` and reject `-1` with `-check-only`. |
| M4 | Refinement subtyping and known values | Prove that every positive integer is a natural number. Accept a known `Natural` of `42` as `Positive` and reject `0`. |
| M5 | Refinement-driven symbolic arithmetic | Prove `(a + b) * 2` is a natural number for two `Small` inputs. |
| M6 | Mutable locals and path-sensitive reasoning | Invalidate stale facts after reassignment. |
| M7 | Refined parameters and results | Verify arguments and return values. |
| M8 | Logical composition | Combine compatible predicates with `and`, `or`, `not`, and `xor`. |
| M8.5 | Typed symbolic values | Use a saved Boolean comparison to prove a refinement and reject a stale proof after a write. |
| M8.6 | Non-recursive pure functions | Use `isDigit(c)` in a guard and a refinement. Reject a non-digit. |
| M9 | Function contracts and assertions | Check `requires` at calls, `ensures` at every return and `assert` on the current path. |

Later work includes anonymous and dependent refinements, loop invariants and
termination, array bounds, ownership-aware heap reasoning, and inference.

Run verification after typing and generic specialization, before
ownership inserts cleanup. Preserve source locations for diagnostics.
Erase specifications before desugaring so the native bridge and ABI stay unchanged.

## Function contracts and assertions

Each function may have one `requires` block and one `ensures` block between
the signature and the body, in that order. Both are optional. Use commas
between Boolean conditions. A trailing comma is allowed. Each block must
contain at least one condition. Blink checks each condition separately
and preserves its source location.

```blink
type Natural = { v: i32 | v >= 0 };

fun subtract(a: Natural, b: Natural) => Natural
    requires { a >= b }
    ensures { result == a - b }
{
    return a - b;
}

fun main() => i32 {
    const answer = subtract(50, 8);
    assert answer == 42;
    return answer;
}
```

The caller proves `50 >= 8` as well as both parameter refinements.
Inside `subtract`, Blink assumes these facts and verifies that `a - b`
satisfies both the return refinement and the postcondition. At the call
site the postcondition gives `answer == 50 - 8`, which proves the assertion.
Swapping the arguments fails at the call and points back to `a >= b`.

| Construct | In the function | At a direct call |
| --- | --- | --- |
| `requires` | Assume on entry | Prove before using any guarantees |
| `ensures` | Prove on every reachable return | Assume for the specific arguments and fresh result |
| `assert condition;` | Prove here and retain the fact on this path | No additional obligation |

### Parameter values and scope

Conditions can use scalar expressions and direct calls to `pure fun` helpers.
Preconditions see the parameters. Postconditions see the **entry values**
of the parameters and, for value returns, the contextual name `result`.
Local assertions see current local and parameter values. Proof expressions
cannot read globals or invoke ordinary functions. Save an ordinary call's
result in a local before asserting something about it.

```blink
fun increment(x: i32) => i32
    requires { x >= 0, x < 100 }
    ensures { result == x + 1, result <= 100 }
{
    x += 1;
    assert x > 0;
    return x;
}
```

Here `assert` reads the updated `x` and `ensures` reads the original `x`.
A function with postconditions cannot name a parameter `result`. Local
variables named `result` remain valid. A void function can make guarantees
about its inputs and must establish them even when it falls through.

### Scope and execution

Use contracts on named, non-generic Blink host functions with integer,
`char` or Boolean parameters and a scalar or void return. Integer refinements
remain available. Contracts on pure functions, methods, GPU functions and
external declarations are unsupported. The entry point cannot require
preconditions. A prototype and definition must agree on the parameter
names and ordered typed conditions when declaring a contract. Call these
functions directly, including through imports.

Each call evaluates its arguments once. The verifier checks preconditions
even when the return value is ignored. Guarantees apply only on paths
where the call returns. Recursive functions may use their declared contracts
at recursive calls. This proves partial correctness and assumes arithmetic
stays in range. It does not prove termination or detect overflow.

`requires`, `ensures` and `assert` are reserved words. Both normal compilation
and `-check-only` run the proofs. Conditions and assertions generate no
runtime checks, and calls written only in proof expressions never run.

The [working example](examples/verification/contracts.bl) verifies a distance
calculation across two branches. The [precondition](examples/verification/invalid_requires.bl),
[postcondition](examples/verification/invalid_ensures.bl) and
[assertion](examples/verification/invalid_assert.bl) examples each fail
at a different boundary.

## Future research on integer overflow and wrapping

Step 5.3 is deferred. A future `-check-overflow` flag could request proofs
that every intermediate result fits its machine integer type. Blink currently
has no such flag.

Compare how C++ and Rust handle signed and unsigned overflow in addition,
subtraction, and multiplication. Should Blink require proof that ordinary
arithmetic stays in range, check at runtime, or allow wrapping? Should wrapping
require an explicit operation such as `wrapping_add`?

Use `u32` addition at the maximum value as a test case. If adding one wraps to
zero, the verifier cannot assume `x + 1 > x`. Compare Z3 bit-vectors with
mathematical integers and explicit bounds or modular arithmetic. Check that
LLVM's `nsw` and `nuw` flags agree with the chosen rules at every optimization
level.

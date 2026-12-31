# Blink examples

| File | Topic | Exit code |
| --- | --- | --- |
| [basics.bl](basics.bl) | Types, inference, casts, operators, conditionals, and ternaries | 42 |
| [chars.bl](chars.bl) | Character literals, ASCII case conversion, and output with `putchar` | 0 |
| [functions.bl](functions.bl) | Parameters, nested calls, and recursion | 42 |
| [type_aliases.bl](type_aliases.bl) | Transparent aliases for scalars, callbacks, arrays, and generic classes | 42 |
| [tuples.bl](tuples.bl) | Pairs, triples, tuple types, nested destructuring, copying, and iteration | 42 |
| [loops.bl](loops.bl) | While, ranges, steps, foreach, nesting, break, and continue | 42 |
| [arrays.bl](arrays.bl) | Empty arrays, indexing, mutation, matrices, and nested arrays | 19 |
| [matrix.bl](matrix.bl) | Row-major matrices and the `@` operator in `std.matrix` | 42 |
| [owned_aggregates.bl](owned_aggregates.bl) | Move an owner through a tuple, destructure it, and use stack and heap arrays of owners | 42 |
| [unique_arrays.bl](unique_arrays.bl) | Fixed-size heap arrays, ownership transfers, iteration, and automatic cleanup | 42 |
| [annotations.bl](annotations.bl) | C interop and inline functions and methods | 20 |
| [collections.bl](collections.bl) | Named imports, standard-library generic lists, circular linked storage, and interface inference | 42 |
| [classes/main.bl](classes/main.bl) | Fields, defaults, mutation, and method calls | 52 |
| [classes/unique.bl](classes/unique.bl) | Owner reassignment, reinitialization after a move, and automatic cleanup | 42 |
| [classes/unique_fields.bl](classes/unique_fields.bl) | Nested owned fields, replacement, and recursive cleanup | 42 |
| [classes/destructor.bl](classes/destructor.bl) | A destructor releases reservations on replacement and scope exit | 42 |
| [classes/unique_transfer.bl](classes/unique_transfer.bl) | Borrowed and owning parameters, conditional returns, and caller cleanup | 42 |
| [classes/arrays.bl](classes/arrays.bl) | Array fields and arrays of objects | 7 |
| [classes/nested.bl](classes/nested.bl) | Nested objects and default field initializers | 44 |

- [cu/](cu/README.md): CUDA matrix multiplication, vector addition, and block
  synchronization with shared memory.
- [generics/](generics/README.md): generic functions, classes, interfaces, and
  interface constraints.
- [lambdas/](lambdas/README.md): basic calls, unnamed arguments, captures,
  returned closures, function values, and left folds.
- [modules/](modules/README.md): named and qualified imports, exports, shared globals, and `std.io`.
- [interfaces/](interfaces/README.md): interface contracts and dynamic dispatch;
  [fields.bl](interfaces/fields.bl) demonstrates interface field access and
  [generic.bl](interfaces/generic.bl) demonstrates generic contracts and inference (exit `42`).

Run examples from the repository root:

```sh
./compile -O0 examples/loops.bl
./new_output.o
echo $?
```

The character example prints `BLINK!` followed by a newline.

[Refined arithmetic](verification/arithmetic.bl) verifies an intermediate
sum and returns `42` when compiled. The [failing example](verification/invalid_arithmetic.bl)
requires a strictly positive result. With `a = 10` and `b = 20`, the expression
`b - a * 2` equals zero, so verification fails with exit code `1`.

```sh
./blink -check-only examples/verification/arithmetic.bl
./blink -check-only examples/verification/invalid_arithmetic.bl
```

The [refinement example](verification/subtyping.bl) copies a `Natural` into
a `Positive`. Blink remembers that the value is `42`. The
[failing copy](verification/invalid_subtype.bl) uses `0`, which fails the
`Positive` predicate and produces exit code `1`.

```sh
./blink -check-only examples/verification/subtyping.bl
./blink -check-only examples/verification/invalid_subtype.bl
```

[Mutable refinements](verification/mutable.bl) checks an early return, saves
the initial count, and decrements a `Natural` in a loop. It returns `42`.
The [invalid write](verification/invalid_write.bl) decrements twice under
one guard. The second write fails with `count = 0` and exit code `1`.

```sh
./blink -check-only examples/verification/mutable.bl
./blink -check-only examples/verification/invalid_write.bl
```

[Refined function signatures](verification/functions.bl) uses a branch to
prove that a call to `decrement` is safe. The program returns `42`.
The [invalid argument](verification/invalid_argument.bl) passes zero to a
`Positive` parameter. The [invalid return](verification/invalid_return.bl)
fails for `n = 0`, even though the only call passes `43`. Both failures exit
with status `1`.

```sh
./blink -check-only examples/verification/functions.bl
./blink -check-only examples/verification/invalid_argument.bl
./blink -check-only examples/verification/invalid_return.bl
```

[Contracts and assertions](verification/contracts.bl) proves that the
distance between `8` and `50` is `42`. The three invalid programs fail
at a call, a return and a local assertion, respectively.

```sh
./blink -check-only examples/verification/contracts.bl
./blink -check-only examples/verification/invalid_requires.bl
./blink -check-only examples/verification/invalid_ensures.bl
./blink -check-only examples/verification/invalid_assert.bl
```

[Pure functions](verification/pure.bl) uses `isDigit` in a refinement
and verifies that the digits `'4'` and `'2'` produce `42`.
The [failing example](verification/invalid_pure.bl) assigns `'a'` to a `Digit`.

```sh
./blink -check-only examples/verification/pure.bl
./blink -check-only examples/verification/invalid_pure.bl
```

[Logical composition](verification/composition.bl) combines named refinements
and passes a `SmallPositiveEven` to `halve`. The program returns `42`.
The [failing example](verification/invalid_composition.bl) rejects `42`
because it satisfies both `Positive` and `Even`, while `xor` requires exactly
one to hold.

```sh
./blink -check-only examples/verification/composition.bl
./blink -check-only examples/verification/invalid_composition.bl
```

The module example also needs the standard library root:

```sh
./compile -O0 -stdlib-root runtime/stdlib examples/modules/main.bl
```

The collections example uses the standard-library root as well:

```sh
./compile -O2 -stdlib-root runtime/stdlib examples/collections.bl
./new_output.o
echo $?
```

See the [collections API](../runtime/stdlib/collections/README.md) for indexed
operations and ownership rules.

Tuple annotations follow the complete pattern: `let (value, position):
(string, i32) = parseToken(text);`. Omit the annotation to infer both types.
Each tuple contains two or three elements; patterns can nest and `_` discards
an element. `const` makes every named binding constant. Tuples containing owners
require a move. Other tuples copy their elements and preserve reference identity. Read elements
with constant indices such as `pair[0]`; reassign a mutable tuple as a whole.
Function types keep their existing parameter-list syntax: `(i32, i32) -> i32`
takes two arguments, while `((i32, i32)) -> i32` takes one tuple argument.

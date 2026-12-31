# Blink

#### ...and you'll miss it

Blink is a small, statically typed language that compiles to native code through
LLVM. It combines type inference, generic functions, classes and interfaces,
and explicit lambda captures. Each source file is a module, and `@C` declarations
let you call C functions directly. Use `unique` for automatic cleanup of heap
objects and fixed-size arrays. Tuples and arrays can own their elements. Allocations made
with `new` still use manual `free`.

### Unique ownership

`Unique<T>` gives a local, parameter, or field sole ownership of a heap object.
Use `unique` to allocate it and `move` to transfer a named owner.

```blink
class User { let age: i32; }

fun birthday(user: Unique<User>) => Unique<User> {
    user.age += 1;
    return move user;
}

fun main() => i32 {
    let first: Unique<User> = unique User { age = 41 };
    let current = birthday(move first);
    return current.age;
}
```

The caller loses access to `first` when it calls `birthday`. The function
transfers the same object back to the caller. Blink infers `Unique<User>` for
`current`, saves the returned age, and frees the object. Fresh allocations and
owning call results can go directly into a binding, argument, or return.
Discarding an owning call result frees it immediately.

A mutable local or parameter can take a fresh allocation, an explicit move,
or a call result of the same owner type. Assignment evaluates the right-hand
side once, frees the old object if the destination still owns it, then stores
the replacement.

```blink
let a = unique User { age = 20 };
a = unique User { age = a.age + 1 }; // Read the age before freeing the old object.
let b = move a;
a = birthday(move b);               // Reinitialize a. Now b is empty.
a = birthday(move a);               // The call takes and returns the object.
```

A moved binding can receive a new value. Reading it or moving it again
requires a live value on every path. An unconditional assignment restores
that guarantee after a conditional move. Assigning only inside a loop may
leave the binding empty if the loop never runs. Blink rejects direct
self-moves (`a = move a`) and reassignment of `const` bindings.

Blink frees live owners in reverse binding order on normal block exit,
`return`, `break`, and `continue`. A function frees any parameters it still
owns after its locals. If only one branch consumes a value, Blink prevents
reads until reassignment and frees the object on the path that still owns it.

On the host, `Unique<T>` supports classes with scalar or owned fields and
fixed-size arrays of scalars or owners. Scalars include booleans, integers, and
floating-point values. You cannot copy, manually free, or capture an owner.
Method calls on an owned receiver and ownership transfers through C or CUDA
signatures are unsupported.

A loop can move an outer owner into a call or a nested local. For example,
each iteration here returns ownership to `user` before the next one starts.

```blink
let user = unique User { age = 32 };
for i in 0..10 {
    user = birthday(move user);
}
return user.age; // 42
```

Blink checks every path to the next iteration, including `continue`. If a
path leaves a binding empty, assign a new value before reading or moving it
again. A `break` affects ownership after the loop. A `return` exits the
function and does not affect other iterations. A `while` condition can
consume an owner even when the body never runs. Moves in the upper bound
of a range and in the arms of a conditional expression remain unsupported.

See [local moves](examples/classes/unique.bl).

### Borrowed function parameters

Use `&User` for read-only access or `&mut User` to let a function update a
unique instance. The caller keeps ownership throughout the call.

```blink
class User { let age: i32; }

fun age(user: &User) => i32 { return user.age; }
fun birthday(user: &mut User) { user.age += 1; }

fun main() => i32 {
    let user = unique User { age = 40 };
    birthday(&mut user);
    birthday(&mut user);
    return age(&user); // The caller still owns user and destroys it here.
}
```

Each borrow lasts from argument evaluation until the call returns.
Multiple readers may share an object. A mutable borrow needs exclusive
access, including while later arguments are evaluated. For example,
`update(&mut parent, &parent.child)` is rejected because the function
could replace the child while the second argument still refers to it.
Distinct owned fields and different literal array indices can be borrowed
separately. Blink treats a dynamic index as potentially overlapping any
element of that array.

A function can pass a parameter on with `&user` or, for a mutable parameter,
`&mut user`. It cannot store, return, capture, free, or move the borrow.
Concrete class instances owned by `Unique` can be borrowed through fields,
tuples, and array indices.
See [borrowing and transferring ownership](examples/classes/unique_transfer.bl).

Use `&[T; N]` to read a fixed-size array and `&mut [T; N]` to also update its
elements. The element type and length must match the
parameter. The callee can index, iterate, or reborrow the array. The caller
keeps ownership. Scalar arrays require `unique` storage. Arrays of uniquely
owned class instances can use stack or heap storage. `mut` is a reserved keyword.

```blink
fun sum(values: &[i32; 2]) => i32 {
    let total = 0;
    for value in values { total += value; }
    return total;
}

fun bump(values: &mut [i32; 2]) { values[1] += 1; }

fun main() => i32 {
    let values = unique [20, 21];
    bump(&mut values);
    return sum(&values);
}
```

### Owned class fields

A class with a `Unique` field must be constructed with `unique`. Give each
owned field an explicit type and supply its value at construction using a
fresh allocation, a move, or a call that returns an owner.

```blink
class Address { let zip: i32; }
class User {
    let address: Unique<Address>;
    let scores: Unique<[i32; 2]>;
}

let address = unique Address { zip = 19 };
let user = unique User { address = move address, scores = unique [10, 12] };
user.address = unique Address { zip = user.address.zip + 1 };
user.scores[0] += 1;
```

Replacement evaluates the new value once before destroying the old one.
Moving `user` transfers all its fields together. You can read and update
`user.address.zip`, but you cannot copy `user.address` or move it out separately.

Blink destroys owned fields recursively in reverse declaration order, then
frees the parent. Here it frees the scores array, the current address, and
finally the user. See the [nested ownership example](examples/classes/unique_fields.bl).

### Class destructors

Define `fun drop()` on a class to run code when Blink destroys a unique
instance. The method takes no arguments and returns no value.

```blink
let released = 0;

class Reservation {
    let seats: i32;

    fun drop() {
        released += this.seats;
    }
}
```

Blink calls `drop()` once while all fields are live. When the method returns,
even through an early `return`, Blink destroys owned fields in reverse
declaration order and frees the instance. You can read and update fields in
`drop()`. You cannot move, copy, capture, reassign, or free `this`.

Moving an owner transfers responsibility for cleanup. Replacing a live owner
destroys its previous value. See the [reservation example](examples/classes/destructor.bl).

The method name `drop` is reserved for automatic destruction. You cannot call
it directly or require it in an interface. Top-level functions named `drop`
remain ordinary functions. Explicit `free` on an unmanaged `new` allocation
does not call the destructor.

### Fixed-size unique arrays

```blink
let values = unique [20, 21];
let pair: Unique<[i32; 2]> = move values;
pair[1] += 1;
return pair[0] + pair[1]; // Blink frees the array after computing 42.
```

The length is part of the type. Moving the owner transfers the heap pointer
without copying elements. A typed empty literal such as
`let buffer: Unique<[u8; 64]> = unique [];` reserves uninitialized storage.
Write each element before reading it. Use a space before the opening bracket
in `unique [1]`. The spelling `unique[1]` indexes a variable named `unique`.

For scalar arrays, indexing and `for value in array` leave ownership with the binding. During
iteration you can update elements, but Blink rejects moves or replacements
of the array or any parent that owns it. Ordinary array literals and
`new` arrays cannot be adopted as owners. See [unique arrays](examples/unique_arrays.bl).

### Owned aggregates

A tuple or fixed-size array containing an owner is itself move-only. You can
construct elements directly or transfer existing owners into the aggregate.

```blink
let first = unique User { age = 20 };
let pair: (Unique<User>, i32) = (move first, 22);
let (user, age) = move pair;
let users = unique [move user, unique User { age = age }];
```

Move the entire binding to transfer it. Destructuring distributes ownership
to the names in the pattern and immediately destroys owners matched by `_`.
Reading `users[0].age` leaves ownership in place. Copying or moving an
individual owner out of a tuple or array is an error.

- `Unique<[Unique<User>; 2]>` owns a heap array and both objects. You can
  transfer it through a function parameter, return value, or owned field.
- `[Unique<User>; 2]` uses stack storage. Initialize it with an ordinary
  literal such as `[unique User { age = 20 }, unique User { age = 22 }]`.
  You can move it between locals in the same function and lend it to a
  function for the duration of a call.

Both forms can be passed to `users: &[Unique<User>; 2]` for reading or
`users: &mut [Unique<User>; 2]` for mutation. A mutable borrow lets the callee
update fields or replace an entire element. Replacing an element destroys
its old value. The caller owns the replacement when the call returns.

Initialize every owner. For arrays of uniquely owned class instances,
`for &user in users` gives read-only access and
`for &mut user in users { user.age += 1; }` updates each object in place.
Each [borrow](MEMORY_MODEL.md#borrowing-array-elements-in-loops) ends when
the iteration exits. Use an index to replace an element or visit an owning
tuple. Replacing `users[i]` evaluates the
index and replacement once, then destroys the old element. Cleanup visits
elements from last to first and frees only heap storage. Arrays can contain
owning tuples. Direct arrays of independently owned arrays are unsupported.

See the [owned aggregates example](examples/owned_aggregates.bl).

### Language examples

Character literals use single quotes, as in `'A'`, `'\n'`, and `'\xff'`.
`char` is another spelling for `u8`. Character literals have values from 0 to
255 and compare with integers using Blink's usual numeric promotion, so
`'A' == 65` is true. A literal contains one printable ASCII character or one
escape. The supported escapes are `\n`, `\r`, `\t`, `\\`, `\'`, `\"`, `\0`,
and `\xHH`, where `HH` is exactly two hexadecimal digits. See
[the runnable character example](examples/chars.bl).

Top-level type aliases give existing types readable names:
`type Callback = (i32) -> i32;`, `type Counts = [i32; 4];`, and
`type IntList = LinkedList<i32>;` (after importing `LinkedList`). Aliases are
interchangeable with their underlying types and add no runtime representation.
They support forward references, `export type`, and named or qualified imports.
Alias cycles are rejected, including unused declarations. Aliases do not have
their own type parameters; they can name concrete generic applications.
`type` is a reserved keyword. See [the runnable example](examples/type_aliases.bl).

Pairs and triples return several values without a class:

```blink
fun coordinates() => (i32, i32) {
    return (20, 22);
}

fun main() => i32 {
    let point: (i32, i32) = coordinates();
    const (x, y): (i32, i32) = point;
    return x + y;
}
```

Tuple annotations follow the whole binding or destructuring pattern. They can
be omitted when inferred. Patterns can nest, and `_` discards an element:
`let ((x, y), _) = ((20, 22), true);`. Read positions with a compile-time integer
index, such as `point[0]`. Tuple elements are read-only; mutable bindings can be
reassigned as a whole. Each tuple has two or three elements, and tuples can nest.
`(x)` remains a grouped expression.

Tuples without owners copy on assignment, argument passing, and return.
Copying preserves the identity of reference elements. Tuples containing
owners follow the [move rules](#owned-aggregates). A tuple itself needs no `free`. Tuples compose with arrays,
classes, interfaces, generics, aliases, and closures. Loops over arrays
of copyable tuples can destructure their current element inside the body. Function types
retain their argument-list syntax: `(i32, i32) -> i32` takes two arguments, while
`((i32, i32)) -> i32` takes one tuple argument.

Module-level declarations such as `const point = (10, 20);` support tuples
of booleans, numbers, strings, and nested tuples of those types. Their
initializers follow the usual compile-time rules for globals.

Tuple equality and ordering, tuples in C ABI signatures, destructuring
assignment, and destructuring directly in a loop header are unsupported. See
[the tuple example](examples/tuples.bl).

```blink
import println from std.io;

@C fun abs(value: i32) => i32;

interface Reading {
    fun read() => i32;
}

class Sensor impl Reading {
    let value: i32 = 0;

    fun read() => i32 { return this.value; }
}

fun measure(source: Reading, transform: (i32) -> i32) => i32 {
    return transform(abs(source.read()));
}

fun main() => i32 {
    let offset = 2;
    let transform = fn[offset](value: i32) -> i32 {
        return value * 10 + offset;
    };
    let sensor = new Sensor { value = -4 };
    let result = measure(sensor, transform);
    println("Blink!");
    free sensor, transform;
    return result;
}
```

Save this as `main.bl`, then run from the repository root:

```sh
./compile -O2 -stdlib-root runtime/stdlib main.bl
./new_output.o
echo $?
```

It prints `Blink!` and exits with `42`. The `compile` helper compiles and links
an executable named `new_output.o` in the current directory.

Browse the [examples](examples/README.md) for more:
[modules](examples/modules/README.md), [lambdas](examples/lambdas/README.md),
[interfaces](examples/interfaces/README.md),
[generics and interface constraints](examples/generics/README.md), and
[standard-library lists](runtime/stdlib/collections/README.md).

For a container-based toolchain, run `docker compose build` followed by
`docker compose run --rm dev`. Run `make` and `make test` inside the container.

## Matrices

Move a unique `f64` array into `matrix.from(values, rows, cols)` to reuse its
heap allocation. The matrix owns the buffer and Blink frees both automatically.

```blink
import std.matrix;

fun main() => i32 {
    let left = unique [3.0, 4.0];
    let right = unique [6.0, 6.0];
    let a = matrix.from(move left, 1, 2);
    let b = matrix.from(move right, 2, 1);
    let product = a @ b;
    return product.data[0] as i32;
}
```

Ordinary arrays are copied. Other numeric element types require conversion
to `f64`, even when moved. The input length must equal `rows * cols` or the
program exits with status 1.

These constructors take `u32` dimensions and return a fresh `Unique<Matrix>`.

| Constructor | Result |
| --- | --- |
| `matrix.zeros(rows, cols)` | All entries are `0.0` |
| `matrix.ones(rows, cols)` | All entries are `1.0` |
| `matrix.ident(size)` | A square matrix with `1.0` on the main diagonal and `0.0` elsewhere |

The flat buffer uses row-major order, so element `(r, c)` is
`m.data[r * m.cols + c]`. Blink represents the runtime-sized buffer with
a zero-length array type. Use the dimensions for iteration and keep indices
in bounds.

Bind each operand before multiplying. `a @ b` calls `a.dot(b)`, borrowing
both inputs and returning a fresh `Unique<Matrix>` with `a.rows` rows and
`b.cols` columns. If `a.cols != b.rows`, the program exits with status 1.
See [the runnable example](examples/matrix.bl).

### Determinants and inverses

`a.det()` returns the determinant of a square matrix as an `f64` and leaves
the input unchanged. It uses the same LU factorization with partial pivoting
as `inverse()`. It multiplies the diagonal entries of U and flips the sign
for each row swap. This takes O(n³) time and one O(n²) working copy.
Each call computes its own factors.

A zero pivot after row selection gives a determinant of `0.0`. The empty
0 × 0 matrix has determinant `1.0`. Non-square inputs exit with status 1.

`a.inverse()` borrows a square matrix and returns a new `Unique<Matrix>`.
It leaves `a` unchanged.

```blink
let values = unique [4.0, 7.0, 2.0, 6.0];
let a = matrix.from(move values, 2, 2);
let determinant = a.det(); // 10.0
let inverse = a.inverse(); // Approximately [0.6, -0.7, -0.2, 0.4]
let check = a @ inverse;   // Approximately matrix.ident(2)
```

The method uses LU factorization with partial pivoting. At each step it
chooses the largest absolute entry in the remaining pivot column and
swaps rows. It then solves `L Y = P` and `U X = Y` for all columns of the
inverse together. This takes O(n³) time and O(n²) extra storage.

For `inverse()`, a non-square input or an exactly zero pivot after row
selection causes exit status 1. Nearly singular matrices can still produce inaccurate
results because the calculation uses `f64` arithmetic.

## How to build this project

### Dependencies

The frontend uses OCaml libraries for parsing, type checking, ownership analysis, and desugaring.

Before we install any of them, first 
I recommend creating a custom opam switch to compile our OCaml code using Clang rather than GCC. I have a short Github gist [here](https://gist.github.com/robertfeliciano/5f650d0c9d73707b22e2ec2a1003433b) explaining how to do this. 

Run `opam install . --deps-only --with-test` in `frontend/` to install the
compiler dependencies, including the Z3 OCaml bindings and OUnit2. The first
install can take several minutes while opam compiles Z3. Check that the
bindings are available in the active switch with `ocamlfind query z3`.

To build the backend of the langauge (LLVM codegen) we need to install LLVM. This project currently uses LLVM 16.0.0; I have plans to update to a newer version soon. I specifically used LLVM 16.0.0 installed to my machine from the Github repo. 

Here are some steps to install LLVM: 

```
sudo apt install -y cmake ninja-build build-essential python3-dev libz-dev libxml2-dev

git clone --depth 1 --branch llvmorg-16.0.0 https://github.com/llvm/llvm-project.git

cd llvm-project

mkdir build && cd build

cmake -G Ninja -S ../llvm -B . \
  -DCMAKE_BUILD_TYPE=Release \
  -DLLVM_ENABLE_PROJECTS="clang;clang-tools-extra" \
  -DLLVM_TARGETS_TO_BUILD="AArch64;ARM;NVPTX;X86;XCore;RISCV" \
  -DCMAKE_CXX_STANDARD=17 \
  -DLLVM_ENABLE_ASSERTIONS=OFF \
  -DCMAKE_INSTALL_PREFIX=/usr/local/llvm16

ninja  # might need to specify parallel jobs with -j <cores>

sudo ninja install
```

### Build

Running `make` in the root directory of this project builds the entire compiler. This produces the `blink` executable. Running this on a `.bl` file will produce an LLVM-IR file called `new_output.ll`. The compiler accepts `-O0`, `-O1`, `-O2`, and `-O3`; when omitted, `-O0` is used.

Use `./blink -check-only example.bl` to resolve imports and check types,
[refinements, contracts and assertions](FORMAL_VERIFICATION.md), and ownership without emitting code.
Add `-print-typed-ast` to inspect the cleanup
inserted by the ownership pass.

Programs with `@device` helpers or `@global` kernels
require `enable cuda;` alongside imports before declarations, including in
check-only mode. A directive in the entry file or any imported module enables
CUDA for the whole program. Repeating the directive has the same effect as
writing it once.

```sh
./compile examples/cu/vector_add.bl
./new_output.o
./blink --cuda-arch sm_87 examples/cu/vector_add.bl
```

For CUDA programs, `blink` and `compile` write `new_output.ptx` in the current
directory. Blink queries the NVIDIA driver for the first visible GPU's CUDA
architecture. Use `--cuda-arch ARCH` to select a specific target or generate
PTX on a machine without a visible NVIDIA GPU. Device code generation requires
LLVM's NVPTX target and support for the selected architecture.

When a CUDA program has a host `main`, `blink` also emits host LLVM IR and
`compile` links it as `new_output.o`. The executable embeds the PTX and waits
for each kernel launch to finish. Linking requires the CUDA Toolkit. Set
`CUDA_HOME` if it is installed outside `/usr/local/cuda`. Running requires
an NVIDIA GPU and a working driver. [GPU example](examples/cu/README.md)

To build the frontend, you can simply run `dune build` in `frontend/`. 

### Formatting and commit hooks

Run `make fmt` from the repository root to run `dune fmt` in `frontend/`
and `clang-format -i -style=file` on all `.cpp`, `.h`, `.hpp`, and `.cc`
files under `backend/`. Both `dune` (with its formatter dependencies) and
`clang-format` must be available on your PATH.

Run `make install-hooks` once per clone to enable the versioned pre-commit
hook in `.githooks/`. This sets the clone's `core.hooksPath`, replacing any
previous hook-directory setting. The hook runs `make fmt` before each commit
and stops on formatter failures or any remaining unstaged changes under
`frontend/` or `backend/`, including changes that existed before formatting.
Review and stage the desired changes, then retry the commit. The hook never
stages files automatically.

## CUDA interface arguments (proposed)

The proposal would let a CUDA kernel accept an interface value selected at run
time. It uses the existing launch syntax and transfer lists:

```blink
interface Counter {
    let value: i32;
}

@global(in=[counter], out=[counter])
fun increment(counter: Counter) {
    counter.value += 1;
}
```

The host value already contains an object pointer and a table pointer unique
to the concrete class and interface pair. At launch, look up that table pointer
to obtain the concrete class's buffer layout and an implementation ID. Pass the
device object pointer and ID to the kernel. Reuse the current graph transfer
path so a concrete argument and an interface argument that refer to the same
object share one device allocation and combine their transfer directions.

1. **Fields.** Use the implementation ID to select the field's byte offset
   in the concrete device layout. Apply copy-back to the original host object.
   Report an unsupported concrete layout at the launch site. Test two
   implementations with different field offsets, choose between them at run
   time, and verify both field updates and aliasing.
2. **Methods.** Let implementations opt into device compilation and type-check
   their bodies under GPU rules. Lower each interface call to a switch on the
   implementation ID that calls the selected device method directly. Test
   dispatch to each implementation and diagnostics for unavailable methods.

Interface-typed CUDA arguments are pending. The current compiler accepts
supported instances passed as concrete classes.

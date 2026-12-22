# Blink

#### ...and you'll miss it

Blink is a small, statically typed language that compiles to native code through
LLVM. It combines type inference, generic functions, classes and interfaces,
and explicit lambda captures. Each source file is a module, and `@C` declarations
let you call C functions directly. Memory management is explicit with `free`.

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

Tuples are values copied on assignment, argument passing, and return. Copying a
tuple preserves the identity of reference elements; it does not copy or free
their objects. A tuple itself needs no `free`. Tuples compose with arrays,
classes, interfaces, generics, aliases, and closures. Existing loops over arrays
of tuples can destructure their current element inside the body. Function types
retain their argument-list syntax: `(i32, i32) -> i32` takes two arguments, while
`((i32, i32)) -> i32` takes one tuple argument.

Tuple equality and ordering, tuple globals, tuples in C ABI signatures,
destructuring assignment, and destructuring directly in a loop header are not
supported. See [the tuple example](examples/tuples.bl).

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

## How to build this project

### Dependencies

To build the frontend of the language (parser, typechecker, desugarer) we need a few OCaml libraries. 

Before we install any of them, first 
I recommend creating a custom opam switch to compile our OCaml code using Clang rather than GCC. I have a short Github gist [here](https://gist.github.com/robertfeliciano/5f650d0c9d73707b22e2ec2a1003433b) explaining how to do this. 

Next, run `opam install . --deps-only` in `frontend/` which will install all the necessary dependencies listed in `blink.opam`. I've seen issues where `ounit2` won't be installed with this, but installing it separately should work. 

The backend needs LLVM 16 and matching Clang and LLD development libraries.
The development container installs `llvm-16-dev`, `libclang-16-dev`,
`libclang-cpp16-dev`, and `liblld-16-dev`.

Here are some steps to install LLVM: 

```
sudo apt install -y cmake ninja-build build-essential python3-dev libz-dev libxml2-dev

git clone --depth 1 --branch llvmorg-16.0.0 https://github.com/llvm/llvm-project.git

cd llvm-project

mkdir build && cd build

cmake -G Ninja -S ../llvm -B . \
  -DCMAKE_BUILD_TYPE=Release \
  -DLLVM_ENABLE_PROJECTS="clang;lld;clang-tools-extra" \
  -DLLVM_LINK_LLVM_DYLIB=ON \
  -DLLVM_TARGETS_TO_BUILD="AArch64;AMDGPU;ARM;NVPTX;X86;XCore;RISCV" \
  -DCMAKE_CXX_STANDARD=17 \
  -DLLVM_ENABLE_ASSERTIONS=OFF \
  -DCMAKE_INSTALL_PREFIX=/usr/local/llvm16

ninja  # might need to specify parallel jobs with -j <cores>

sudo ninja install
```

### Build

Running `make` in the root directory builds the `blink` executable. By default,
`blink` writes host LLVM IR to `new_output.ll`. `blink --emit-exe` builds a
Linux executable called `new_output.o` using the embedded LLD linker. The
`compile` command forwards its arguments to `blink --emit-exe`. The compiler
accepts `-O0`, `-O1`, `-O2`, and `-O3`, with `-O0` as the default.

Use `./blink -check-only example.bl` to resolve imports and type-check a program
without emitting code. Programs with `@device` helpers or `@global` kernels
require `--cuda`, `--hip`, or both, including in check-only mode.

```sh
./compile --cuda examples/cu/kernels.bl
./new_output.o
./blink --hip --hip-arch gfx1100 examples/cu/kernels.bl
```

For GPU programs, `blink` and `compile` write `new_output.ptx` for NVIDIA
and `new_output.hsaco` for AMD in the current directory. The default CUDA
architecture is `sm_53` for the Jetson Nano. The default AMD architecture is
`gfx1100`. Device code generation requires the corresponding LLVM target.

When a CUDA program has a host `main`, `blink` also emits host LLVM IR or builds
`new_output.o` in executable mode. The executable embeds the PTX and waits for
each kernel launch to finish. Building it requires the CUDA Toolkit. Set
`CUDA_HOME` if it is installed outside `/usr/local/cuda`. Running it requires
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

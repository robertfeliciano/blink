# GPU examples

## Run a Blink GPU kernel on NVIDIA

From the repository root, build and run the example on a Jetson Nano:

```sh
./compile --cuda examples/cu/kernels.bl
./new_output.o
```

The executable embeds the PTX and prints a confirmation after the CUDA kernel
finishes. Linking uses the CUDA Toolkit at `/usr/local/cuda` by default. Set
`CUDA_HOME` for another installation. Running requires access to the GPU through
the NVIDIA driver. Use `--cuda-arch sm_86` for a GeForce RTX 3070 Ti.

## Pass host arrays to a CUDA kernel

```sh
./compile --cuda examples/cu/vector_add.bl
./new_output.o
```

Passing fixed-size arrays from Blink host code requires explicit transfer
lists. Use `@global(in=[a, b], out=[result])` to upload `a` and `b` and copy
back `result`. List each array parameter at least once. Put a parameter in
both lists when the kernel needs its original contents and the host needs the
result. Output-only device storage starts uninitialized.

Stack arrays and arrays allocated with `new` use the same launch syntax.
When two arguments share a host array, they use one device buffer with the
combined transfer directions. The runtime rejects null arrays and partially
overlapping ranges. The vector addition example checks both a separate output
array and an in-place addition.

## Pass host class instances to a CUDA kernel

```sh
./compile --cuda examples/cu/class_buffer.bl
./new_output.o
```

A class with boolean, integer fields up to 64 bits, `f32`, `f64`, concrete
class references, or fixed-size arrays of supported types can use the same
`in` and `out` transfer lists as arrays. CUDA code can pass instances to
`@device` helpers, read reference fields, and update scalar fields and array
elements. Reference fields and array slots that hold references keep their
host links. Constructors, methods, and interface values are host-only.

The example passes one input, one output, and one input/output object. Its
second launch passes the same host instance as both input and output, so
both parameters use one device allocation.

```sh
./compile --cuda examples/cu/class_graph.bl
./new_output.o
```

The graph example transfers linked objects, a fixed array of class references,
and nested scalar arrays. The runtime follows existing host links and copies
each reachable allocation according to the combined directions of its roots.
Aliases, cycles, and null links are preserved. The runtime transfers the
contiguous data ranges around reference slots directly between host and device.
It writes device addresses into the reference slots and leaves the original
host links in place on copy-back. Output-only objects receive their device
links while their scalar contents start uninitialized.

## Naive matrix multiplication

```sh
./compile --cuda examples/cu/matmul.bl
./new_output.o
```

`matmul.bl` multiplies a row-major 2-by-3 matrix by a 3-by-4 matrix. Each
in-bounds GPU thread computes one output element by taking a row-column dot
product. The launch uploads the two inputs and copies back the product.
The host checks all eight values after the automatic copy-back and
prints `Blink CUDA matrix multiplication passed` on success.

## Block shared memory

```sh
./compile --cuda examples/cu/shared_memory.bl
./new_output.o
```

Declare CUDA block shared storage with `shared name: Type;` at module scope or
inside an `@global` kernel or `@device` helper. Each block gets its own
uninitialized storage for each declaration. Shared scalars and array elements
are writable. Use booleans, integers up to 64 bits, `f32`, `f64`, or flat
fixed-size arrays of those types. Module declarations follow the usual import
and export rules, with access limited to CUDA device code.

The example launches two blocks of four threads. Each thread writes and reads
its own shared array slot, which requires no block synchronization. The host
checks all eight copied-back results and prints `Blink CUDA shared memory passed`.

To share one declaration across a kernel and helper, run the module-scope
example. The kernel writes the imported array, calls `sync()`, and then reads
the last slot through a helper from the same module.

```sh
./compile --cuda examples/cu/module_shared.bl
./new_output.o
```

## Synchronize threads in a CUDA block

```sh
./compile --cuda examples/cu/block_sync.bl
./new_output.o
```

Call `sync()` in a CUDA kernel or device helper to wait at a block barrier.
Shared and global memory writes before the call are visible to threads in the
block after the barrier. All threads in the block must reach the same barrier.
Place the call on a path that is uniform across the block.

The example launches two blocks of 64 threads. In each block, thread 0 reads
the value written by thread 63 after `sync()`. The host checks for 63 and 127.

## Compile Blink GPU kernels

From the repository root, compile the portable Blink kernel example into a
device image:

```sh
./blink --cuda examples/cu/kernels.bl                  # new_output.ptx for Jetson Nano
./blink --cuda --cuda-arch sm_86 examples/cu/kernels.bl  # new_output.ptx for RTX 3070 Ti
./blink --hip examples/cu/kernels.bl                   # new_output.hsaco for AMD gfx1100
```

Pass both backend flags in one invocation to produce both images. The host
executable uses CUDA when both are selected. Select the AMD target with
`--hip-arch`. Image generation requires LLVM's NVPTX or AMDGPU target and
`ld.lld` for AMD code objects. `blink` emits these images without GPU hardware
or CUDA or ROCm installations. The PTX `.entry` declarations and the AMD code
object symbol table show each kernel's module-qualified symbol.

`@global` marks a `void` kernel entry point. `@device` marks a helper callable
from GPU code. Both can use the read-only `u32` components `.x`, `.y`, and `.z`
of `threadIdx`, `blockIdx`, `blockDim`, and `gridDim`. `warpSize` is an `i32`
whose value depends on the target. Device-image code generation supports
booleans, integers up to 64 bits, `f32`, `f64`, scalar control flow, and direct
calls to `@device` helpers. CUDA kernels and helpers can use fixed-size arrays,
including nested arrays and arrays of concrete class references.
Floating-point exponentiation requires device math
libraries and `i128` and `u128` require wider integer lowering. Both are pending.

The source shows a host launch with `inspect_threads<<<blocks, threads>>>(4096)`.
The two configuration expressions give the grid and block dimensions. Each
accepts an integer or a two- or three-element integer tuple. Omitted axes have
size `1`. CUDA launches evaluate grid, block, and arguments in order and
wait for the kernel to finish before the next Blink statement. Use
`-check-only -print-typed-ast` to inspect launch typing without generating a
device image.

## CUDA interop

The CUDA work in this repo is a proof-of-concept.
Not that we need much of a proof-of-concept for this method since we are simply exposing some CUDA entry-point with `extern "C"` and wrapping it in a Blink function, just like we do with standard C code. 

But the end goal of GPU functionality will take much longer to achieve. So I'm leaving this here for the sweet 0.0001% CUDA code on the language breakdown.

The vector example adds two four-element `f64` arrays on an NVIDIA GPU and checks
that the result is `[11, 22, 33, 44]`. It requires the CUDA toolkit (`nvcc`), a
CUDA-capable NVIDIA GPU with a working driver, and Blink's usual LLVM toolchain.

From the repository root:

```sh
make
make -C examples/cu run
# Also check optimized Blink code:
make -C examples/cu run OPT=-O2
```

Override `NVCC` or `LLC` if those tools are not on PATH.
Generated files stay in `examples/cu/build/`.

`runtime/stdlib/cu/vector_add.cu` exports `blink_cu_add_f64_4` with C linkage.
`runtime/stdlib/cu/vector.bl` exports the matching `@C` declaration, selected with
`import blink_cu_add_f64_4 from std.cu.vector;`. Blink's fixed-size arrays pass
pointers to contiguous elements; this API accepts exactly four doubles per
array. The CUDA wrapper copies host
inputs to device memory, launches the addition kernel, copies the result back,
and releases device memory. It returns zero on success or a CUDA error code.
The example reports errors and exits nonzero if CUDA fails or any sum is wrong.

The example Makefile links with `nvcc` to include the CUDA runtime. The ordinary
`compile` helper only links standard host libraries, so use this target for the
CUDA example. This is an optional module; ordinary Blink builds do not need CUDA.

## cuBLAS GEMM with heap arrays

`gemm.bl` passes two flat heap arrays and a heap output array to cuBLAS. It uses
`import blink_cu_sgemm_2x3_3x4, blink_cu_dgemm_2x3_3x4, from std.cu.blas;`
to select the `f32` and `f64` entry points. Both compute `C = alpha*A*B + beta*C`:

- A: row-major 2-by-3 matrix, `[f32; 6]` or `[f64; 6]`.
- B: row-major 3-by-4 matrix, 12 elements.
- C: row-major 2-by-4 matrix, 8 elements, supplied by the caller.

These shapes are fixed in the Blink API. Use `new [...]` to allocate the buffers
on the heap and `free a, b, c;` after use. The wrapper retains no host pointers
and finishes before returning. Inputs may share storage with the output.
Return codes are zero on success, positive CUDA runtime errors, or negative
cuBLAS errors. A failing operation's output should be discarded.

The native implementation calls NVIDIA's `cublasSgemm` / `cublasDgemm` directly.
It swaps the operands and dimensions to support row-major data without transpose
kernels. There is no custom multiplication kernel. `beta = 0` skips uploading C.
Each call creates a cuBLAS handle, allocates device memory, uploads inputs, runs
GEMM, downloads C, and cleans up. Those costs dominate tiny matrices; this example
verifies interop and does not promise a speedup for this small shape. Repeated
large multiplies would benefit from a future API retaining device buffers and a
handle across calls. `f32` is usually the appropriate throughput-oriented choice
on Jetson hardware; the wrapper does not enable reduced-precision math modes.

The build requires cuBLAS headers and libraries and links `-lcublas`:

```sh
make -C examples/cu run            # vector addition and heap-array SGEMM/DGEMM
make -C examples/cu run OPT=-O2
make -C examples/cu test           # SGEMM/DGEMM, scaling, aliasing, null errors
```

GPU execution needs access to NVIDIA device nodes. If compilation succeeds but
execution fails inside a sandbox, run the generated binaries with GPU access.

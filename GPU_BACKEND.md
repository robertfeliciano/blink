# GPU backend handoff

Blink now parses and type-checks `@global` kernels, direct calls to `@device`
helpers, and CUDA-style launches such as `kernel<<<grid, block>>>(args)`.
The frontend validates kernel arguments and launch geometry, defaults omitted
axes to `1`, and records checks for dynamic dimensions. GPU code can read
`threadIdx`, `blockIdx`, `blockDim`, `gridDim`, and `warpSize`. The CLI tests
exercise this through `-check-only` with a scalar launch fixture.
[Frontend PR](https://github.com/robertfeliciano/blink/pull/33) ·
[Scalar kernel fixture](frontend/test/fixtures/cuda/kernels.bl)

## Backend status

Blink emits NVIDIA PTX when a source module declares `enable cuda;`. For a CUDA
program with a host `main`, Blink emits host IR with embedded PTX. The lowered
launch evaluates grid, block, and arguments in source order and validates
dynamic dimensions.
The CUDA runtime loads the PTX, launches the named entry point, and waits for
completion. Run a CUDA example with `./compile examples/cu/vector_add.bl`
and `./new_output.o`.

Persistent device buffers would let a Blink program pass intermediate results
between kernel launches and read back the final result once.

First-class device functions, launch handles, closures, and automatic kernel
result copies are tracked in [GPU_TODO.md](GPU_TODO.md).

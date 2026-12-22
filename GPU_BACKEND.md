# GPU backend handoff

Blink now parses and type-checks `@global` kernels, direct calls to `@device`
helpers, and CUDA-style launches such as `kernel<<<grid, block>>>(args)`.
The frontend validates kernel arguments and launch geometry, defaults omitted
axes to `1`, and records checks for dynamic dimensions. GPU code can read
`threadIdx`, `blockIdx`, `blockDim`, `gridDim`, and `warpSize`. The scalar launch
example and CLI tests exercise this through `-check-only`.
[Frontend PR](https://github.com/robertfeliciano/blink/pull/33) ·
[Kernel example](examples/cu/kernels.bl)

## Backend status

Blink emits PTX for NVIDIA and a linked `.hsaco` for AMD. With `--cuda` and a
host `main`, Blink emits host IR with embedded PTX. The lowered launch evaluates
grid, block, and arguments in source order and validates dynamic dimensions.
The CUDA runtime loads the PTX, launches the named entry point, and waits for
completion. Run the scalar example with `./compile --cuda examples/cu/kernels.bl`
and `./new_output.o`.

HIP host launches, typed device buffers, and transfers are the next steps toward
running the same Blink vector-add program on both vendors and checking the
results after readback.

First-class device functions, launch handles, closures, and automatic kernel
result copies are tracked in [GPU_TODO.md](GPU_TODO.md).

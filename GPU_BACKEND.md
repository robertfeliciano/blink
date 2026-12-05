# GPU backend handoff

Blink now parses and type-checks `@global` kernels, direct calls to `@device`
helpers, and CUDA-style launches such as `kernel<<<grid, block>>>(args)`.
The frontend validates kernel arguments and launch geometry, defaults omitted
axes to `1`, and records checks for dynamic dimensions. GPU code can read
`threadIdx`, `blockIdx`, `blockDim`, `gridDim`, and `warpSize`. The scalar launch
example and CLI tests exercise this through `-check-only`.
[Frontend PR](https://github.com/robertfeliciano/blink/pull/33) ·
[Kernel example](examples/cu/kernels.bl)

## Backend next steps

1. **Carry GPU operations across the bridge.** Preserve execution space,
   built-in reads, and typed launches in the desugared AST and C++ bridge.
   Evaluate the grid and block expressions once, in that order, before the
   kernel arguments.
2. **Emit a module per target.** Reuse one LLVM generator implementation for
   the host and each selected GPU target. Give each module its own target
   triple and data layout. Lower kernel entry points and built-ins per target,
   producing PTX for NVIDIA and a linked `.hsaco` for AMD.
3. **Wire up the host runtime.** Load device images through CUDA or HIP. Check
   dynamic dimensions and device limits, pack arguments, and launch. Add typed
   device buffers, transfers, and synchronization for the first runnable example.
4. **Verify both targets.** Test device image generation without hardware,
   then run the same Blink vector-add program on NVIDIA and AMD and verify
   the results after readback.

First-class device functions, launch handles, closures, and automatic kernel
result copies are tracked in [GPU_TODO.md](GPU_TODO.md).

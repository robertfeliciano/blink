# GPU TODO

Blink emits NVIDIA PTX and AMD code objects for scalar `@global` kernels
and direct calls to `@device` helpers. The goal is for one Blink source
program to use GPU function values on NVIDIA and AMD.

## Prerequisite

- [x] Carry execution space and built-in reads through the desugared AST and
  C++ bridge. Emit an NVPTX or AMDGPU device image.
  [NVPTX backend](https://releases.llvm.org/16.0.0/docs/NVPTXUsage.html) ·
  [AMDGPU backend](https://releases.llvm.org/16.0.0/docs/AMDGPUUsage.html)
- [x] Lower typed CUDA host launches. Evaluate grid, block, and arguments in
  source order, validate geometry, and launch the named kernel from embedded PTX.
- [x] Automatically copy fixed-size scalar arrays into and out of CUDA launches.
  Verify vector addition and in-place updates with `examples/cu/vector_add.bl`.
- [ ] Add HIP host launches and device buffers. Run the same Blink program on
  both vendors to establish the kernel argument ABI and buffer semantics.

## Device function values

- [ ] Start with named, non-capturing `@device` helpers. Allow GPU code to
  store, select, pass, return, and call values such as `let op = helper;`,
  followed by `op(x)`. Include the execution space in the function type so
  assignment, argument checking, and returns preserve where it can be called.
  Use the existing identifier and call syntax. Decide the spelling for
  explicit device function types when signatures need annotations.
- [ ] Carry the callee type and execution space through the typed and
  desugared ASTs and the C++ bridge. Reuse signature checking and direct-call
  lowering when the callee is statically known. For runtime-selected callees,
  prove indirect calls on both LLVM targets, including device linkage and
  function addresses within the loaded device image. Evaluate dispatch over a
  finite set of known functions if a supported target needs it.
  [PTX indirect calls](https://docs.nvidia.com/cuda/archive/12.1.0/parallel-thread-execution/index.html#control-flow-instructions-call)
- [ ] Add typing and bridge tests for imported helpers, signature mismatches,
  and invalid host/device uses. Compile at `-O0` and `-O2`. On both vendors,
  select between two helpers using a value read at runtime, pass the selected
  helper through another device function, and check the result after readback.
  Include a helper that reads `threadIdx.x` through the indirect call.

## Kernel launch handles

- [ ] Let host code store, pass, and return a typed handle referring to an
  `@global` entry point. A launch through a handle must check the kernel
  signature and require the same grid and block configuration as a named
  launch. Reject ordinary calls on handles and uses of handles as device
  callbacks at the source expression.
- [ ] Resolve the kernel identity against the selected device image. Define
  the lifetime of the loaded module and its resolved function, including
  device changes and launches still in flight. Test choosing between two
  kernels at runtime and launching through the selected handle on both
  vendors. Cover missing kernels and invalid launch arguments.
  [CUDA module API](https://docs.nvidia.com/cuda/cuda-driver-api/cuda_driver_api/group__CUDA__MODULE.html) ·
  [HIP module API](https://rocm.docs.amd.com/projects/HIP/en/latest/doxygen/html/group___module.html)

## Device closures

- [ ] Once named device function values work, decide which values GPU
  closures can capture, where the captured data lives, and which closures
  can escape their defining scope. Extend closure lowering and test capture
  lifetime and address-space rules on both targets. Preserve source ranges
  for diagnostics on unsupported captures.

## Kernel return values (deferred)

- [ ] Let a Blink kernel launch yield a host value while the device entry
  point returns `void`. Type-check the declared result and lower its return
  statements to stores through a hidden device output parameter. Generate
  host launch code that allocates the output buffers, passes the device
  address, and completes the copy back before yielding the host result.
- [ ] Define how threads contribute to the result. Start with one value per
  logical element and an explicit result length. Specify how threads past
  that length skip their stores and how the host represents a result whose
  length is known only at runtime. Verify returned vector addition on both
  NVIDIA and AMD with a length that is not a multiple of the block size.

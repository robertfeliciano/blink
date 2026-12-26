# CUDA interoperability tests

These hardware tests exercise the `std.cu.vector` and `std.cu.blas` C bindings.
They require Blink, `nvcc`, cuBLAS, and access to an NVIDIA GPU. From the
repository root, build Blink and run the checks.

```sh
make
make -C frontend/test/fixtures/cuda_interop run
make -C frontend/test/fixtures/cuda_interop test
```

`run` checks vector addition and the single- and double-precision cuBLAS calls
from Blink. Use `OPT=-O2` to check optimized Blink code. `test` checks cuBLAS
scaling, aliasing, and null argument errors. Override `NVCC`, `LLC`, or `CLANG`
to select toolchain executables. Build artifacts stay in the fixture's `build/`
directory.

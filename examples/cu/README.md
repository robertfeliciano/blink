# CUDA examples

Run any of these commands from the repository root, followed by `./new_output.o`.

| Example | Compile | What it checks |
| --- | --- | --- |
| [Matrix multiplication](matmul.bl) | `./compile examples/cu/matmul.bl` | A 2-by-3 matrix times a 3-by-4 matrix, with one GPU thread per output element. |
| [Vector addition](vector_add.bl) | `./compile examples/cu/vector_add.bl` | Automatic array transfers for a separate output and an in-place addition. |
| [Shared memory](block_sync.bl) | `./compile examples/cu/block_sync.bl` | In each block, thread 0 uses `sync()` before reading the shared value written by thread 63. |

Each example starts with `enable cuda;`. Build Blink with `make` first.
Linking uses the CUDA Toolkit at `/usr/local/cuda`
by default. Set `CUDA_HOME` for another installation. Running requires an NVIDIA
GPU and a working driver. Blink targets the first GPU visible to the NVIDIA
driver. Use `--cuda-arch ARCH` to select a specific architecture, including when
compiling on a machine without an NVIDIA GPU.

Array parameters use `@global(in=[a, b], out=[out])` to specify the upload and
copy-back directions. Each block gets its own storage for a `shared` declaration.
All threads in the block must reach the same `sync()` barrier.

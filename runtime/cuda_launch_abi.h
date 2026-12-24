#pragma once

#include <stddef.h>
#include <stdint.h>

enum BlinkCudaTransferDirection {
    BLINK_CUDA_UPLOAD   = 1,
    BLINK_CUDA_DOWNLOAD = 2,
};

typedef struct BlinkCudaBufferLayout BlinkCudaBufferLayout;

typedef struct {
    size_t                       offset;
    size_t                       count;
    size_t                       stride;
    const BlinkCudaBufferLayout* target;
} BlinkCudaReference;

struct BlinkCudaBufferLayout {
    size_t                    bytes;
    size_t                    reference_count;
    const BlinkCudaReference* references;
};

typedef struct {
    size_t                       parameter;
    const BlinkCudaBufferLayout* layout;
    uint32_t                     directions;
} BlinkCudaBufferArgument;

#include "cuda.h"

#include <assert.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
    uint8_t code;
    double  value;
    bool    ready;
} Sample;

typedef int32_t Grid[2][2];
typedef struct Node {
    int32_t      value;
    struct Node* next;
    Grid*        grid;
} Node;

typedef struct {
    Node*  head;
    Node** members;
    Node*  optional;
    Grid*  output;
    bool   valid;
} Graph;

static union {
    float  vector[4];
    Sample sample;
    Node   node;
    Graph  graph;
    Grid   grid;
    Node*  members[2];
} buffers[16];
static size_t   sizes[16];
static uint64_t patches[16];

static enum { VectorAdd, ArrayDirections, ClassBuffer, ClassGraph } kernel_kind;
static const char* const entry_names[] = {
    "_BLM1_10vector_add_3add",
    "_BLM1_9transfers_3add",
    "_BLM1_12class_buffer_6update",
    "_BLM1_11class_graph_6update",
};
static unsigned int allocated, uploaded, downloaded, expected_downloads, launches;
static int          active, synchronized, failed;

static size_t buffer_size(void) {
    return kernel_kind == ClassBuffer ? sizeof(buffers[0].sample) : sizeof(buffers[0].vector);
}

static unsigned int buffer_index(CUdeviceptr device) {
    for (unsigned int i = 0; i < allocated; ++i) {
        uintptr_t base = (uintptr_t)&buffers[i];
        if (device >= base && device - base < sizes[i])
            return i;
    }
    abort();
}

static unsigned int buffer_bit(CUdeviceptr device) {
    return 1U << buffer_index(device);
}

static int fail_at(const char* operation) {
    const char* requested = getenv("BLINK_CUDA_FAIL");
    if (requested && strcmp(requested, operation) == 0) {
        failed = 1;
        return 1;
    }
    return 0;
}

static void check_cleanup(void) {
    assert(!active);
}

CUresult cuInit(unsigned int flags) {
    assert(flags == 0);
    if (launches == 0)
        assert(atexit(check_cleanup) == 0);
    return CUDA_SUCCESS;
}

CUresult cuDeviceGet(CUdevice* device, int ordinal) {
    assert(ordinal == 0);
    *device = ordinal;
    return CUDA_SUCCESS;
}

CUresult cuCtxCreate(CUcontext* context, unsigned int flags, CUdevice device) {
    assert(!active && flags == 0 && device == 0);
    active       = 1;
    synchronized = failed = 0;
    allocated = uploaded = downloaded = expected_downloads = 0;
    *context                                               = &active;
    return CUDA_SUCCESS;
}

CUresult cuCtxDestroy(CUcontext context) {
    assert(context == &active && active);
    if (!failed)
        assert(synchronized && downloaded == expected_downloads);
    active = 0;
    return CUDA_SUCCESS;
}

CUresult cuModuleLoadData(CUmodule* module, const void* image) {
    assert(active && strstr(image, ".visible .entry "));
    if (strstr(image, entry_names[ClassGraph]))
        kernel_kind = ClassGraph;
    else if (strstr(image, entry_names[ClassBuffer]))
        kernel_kind = ClassBuffer;
    else if (strstr(image, entry_names[ArrayDirections]))
        kernel_kind = ArrayDirections;
    else {
        assert(strstr(image, entry_names[VectorAdd]));
        kernel_kind = VectorAdd;
    }
    *module = &active;
    return CUDA_SUCCESS;
}

CUresult cuModuleGetFunction(CUfunction* function, CUmodule module, const char* name) {
    assert(module == &active && strcmp(name, entry_names[kernel_kind]) == 0);
    *function = &active;
    return CUDA_SUCCESS;
}

CUresult cuMemAlloc(CUdeviceptr* device, size_t bytes) {
    assert(active && allocated < sizeof(buffers) / sizeof(buffers[0]));
    assert(kernel_kind == ClassGraph ? bytes <= sizeof(buffers[0]) : bytes == buffer_size());
    sizes[allocated]   = bytes;
    patches[allocated] = 0;
    memset(&buffers[allocated], 0xA5, bytes);
    *device = (uintptr_t)&buffers[allocated++];
    return CUDA_SUCCESS;
}

CUresult cuMemcpyHtoD(CUdeviceptr device, const void* host, size_t bytes) {
    unsigned int index  = buffer_index(device);
    unsigned int bit    = 1U << index;
    size_t       offset = device - (uintptr_t)&buffers[index];
    assert(active && !synchronized && !(uploaded & bit) && bytes <= sizes[index] - offset);
    if (uploaded != 0 && fail_at("upload"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy((void*)device, host, bytes);
    if (bytes == sizes[index]) {
        assert(!patches[index]);
        uploaded |= bit;
    } else {
        assert(kernel_kind == ClassGraph && bytes == sizeof(void*) && offset < 64);
        uint64_t patch = UINT64_C(1) << offset;
        assert(!(patches[index] & patch));
        patches[index] |= patch;
    }
    return CUDA_SUCCESS;
}

CUresult cuMemcpyDtoH(void* host, CUdeviceptr device, size_t bytes) {
    unsigned int index = buffer_index(device);
    unsigned int bit   = 1U << index;
    assert(active && synchronized && (expected_downloads & bit) && !(downloaded & bit) &&
           device == (uintptr_t)&buffers[index] && bytes == sizes[index]);
    if (fail_at("download"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy(host, (const void*)device, bytes);
    downloaded |= bit;
    return CUDA_SUCCESS;
}

static void launch_array_kernel(void** params) {
    bool         uses_accumulator = kernel_kind == ArrayDirections;
    CUdeviceptr  left_device      = *(CUdeviceptr*)params[uses_accumulator ? 3 : 0];
    CUdeviceptr  right_device     = *(CUdeviceptr*)params[1];
    CUdeviceptr  out_device       = *(CUdeviceptr*)params[uses_accumulator ? 0 : 3];
    float*       left             = (float*)left_device;
    const float* right            = (const float*)right_device;
    float*       out              = (float*)out_device;
    uint32_t     count            = *(uint32_t*)params[2];
    assert(count == 4 && right != left);
    assert(uploaded == (buffer_bit(left_device) | buffer_bit(right_device)));
    if (uses_accumulator) {
        assert(out != left && (out == right) == (launches != 0));
        expected_downloads = buffer_bit(left_device) | buffer_bit(out_device);
    } else {
        assert(out != right && (out == left) == (launches != 0));
        expected_downloads = buffer_bit(out_device);
    }
    for (uint32_t i = 0; i < count; ++i) {
        out[i] = left[i] + right[i];
        if (uses_accumulator)
            left[i] += 1.0f;
    }
}

static void launch_class_kernel(void** params) {
    CUdeviceptr   result_device = *(CUdeviceptr*)params[0];
    CUdeviceptr   source_device = *(CUdeviceptr*)params[1];
    CUdeviceptr   state_device  = *(CUdeviceptr*)params[2];
    Sample*       result        = (Sample*)result_device;
    const Sample* source        = (const Sample*)source_device;
    Sample*       state         = (Sample*)state_device;
    assert(state != source && state != result && (source == result) == (launches != 0));
    assert(uploaded == (buffer_bit(source_device) | buffer_bit(state_device)));
    expected_downloads = buffer_bit(result_device) | buffer_bit(state_device);
    result->code       = source->code;
    result->ready      = source->ready;
    result->value      = source->value + state->value;
    state->value += 1.0;
}

static void launch_graph_kernel(void** params) {
    Graph*      graph  = (Graph*)*(CUdeviceptr*)params[0];
    const Node* source = (const Node*)*(CUdeviceptr*)params[1];
    Node*       alias  = (Node*)*(CUdeviceptr*)params[2];
    Node*       first  = graph->head;
    assert(allocated == 9 && launches == 0);
    assert(sizes[buffer_index((uintptr_t)graph)] == sizeof(Graph));
    assert(sizes[buffer_index((uintptr_t)first)] == sizeof(Node));
    assert(sizes[buffer_index((uintptr_t)graph->members)] == 2 * sizeof(void*));
    assert(sizes[buffer_index((uintptr_t)graph->output)] == sizeof(Grid));
    assert(graph->members[0] == first && graph->members[1] == alias);
    assert(first->next == alias && alias->next == first && !source->next && !graph->optional);
    const unsigned int source_bits = buffer_bit((uintptr_t)source) | buffer_bit((uintptr_t)source->grid);
    assert(uploaded == (source_bits | buffer_bit((uintptr_t)first) | buffer_bit((uintptr_t)first->grid) |
                        buffer_bit((uintptr_t)alias) | buffer_bit((uintptr_t)alias->grid)));
    assert(patches[buffer_index((uintptr_t)graph)] ==
           ((UINT64_C(1) << offsetof(Graph, head)) | (UINT64_C(1) << offsetof(Graph, members)) |
            (UINT64_C(1) << offsetof(Graph, optional)) | (UINT64_C(1) << offsetof(Graph, output))));
    assert(patches[buffer_index((uintptr_t)graph->members)] == (1 | (UINT64_C(1) << sizeof(void*))));
    assert(!patches[buffer_index((uintptr_t)graph->output)]);
    expected_downloads   = ((1U << allocated) - 1) & ~source_bits;
    int32_t value        = (*source->grid)[0][0] + alias->value + first->value;
    graph->valid         = true;
    first->value         = value;
    (*alias->grid)[1][1] = value + 1;
    const Grid output    = {{value, 2}, {3, 4}};
    memcpy(graph->output, output, sizeof(output));
}

CUresult cuLaunchKernel(CUfunction function, unsigned int gx, unsigned int gy, unsigned int gz, unsigned int bx,
                        unsigned int by, unsigned int bz, unsigned int shared, CUstream stream, void** params,
                        void** extra) {
    assert(active && function == &active && !synchronized && !failed);
    assert(gx == 1 && gy == 1 && gz == 1 && by == 1 && bz == 1);
    assert(kernel_kind == ClassGraph || allocated == (launches == 0 ? 3 : 2));
    assert(shared == 0 && !stream && !extra);
    if (kernel_kind == ClassGraph) {
        assert(bx == 1);
        launch_graph_kernel(params);
    } else if (kernel_kind == ClassBuffer) {
        assert(bx == 1);
        launch_class_kernel(params);
    } else {
        assert(bx == 8);
        launch_array_kernel(params);
    }
    ++launches;
    return CUDA_SUCCESS;
}

CUresult cuCtxSynchronize(void) {
    assert(active && launches != 0);
    if (fail_at("synchronize"))
        return CUDA_ERROR_LAUNCH_FAILED;
    synchronized = 1;
    return CUDA_SUCCESS;
}

CUresult cuGetErrorName(CUresult status, const char** name) {
    *name = status == CUDA_ERROR_LAUNCH_FAILED ? "CUDA_ERROR_LAUNCH_FAILED" : "CUDA_ERROR_INVALID_VALUE";
    return CUDA_SUCCESS;
}

CUresult cuGetErrorString(CUresult status, const char** message) {
    assert(status != CUDA_SUCCESS);
    *message = "simulated CUDA failure";
    return CUDA_SUCCESS;
}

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
    int32_t      visits;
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
static struct {
    size_t   size;
    uint64_t uploaded;
    uint64_t downloaded;
    uint64_t expected_download;
    unsigned upload_calls;
    unsigned download_calls;
} transfers[16];

static enum { VectorAdd, ArrayDirections, ClassBuffer, ClassGraph } kernel_kind;
static const char* const entry_names[] = {
    "_BLM1_10vector_add_3add",
    "_BLM1_9transfers_3add",
    "_BLM1_12class_buffer_6update",
    "_BLM1_11class_graph_6update",
};
static unsigned int allocated, launches;
static bool         upload_started;
static int          active, synchronized, failed;

static size_t buffer_size(void) {
    return kernel_kind == ClassBuffer ? sizeof(buffers[0].sample) : sizeof(buffers[0].vector);
}

static unsigned int buffer_index(CUdeviceptr device) {
    for (unsigned int i = 0; i < allocated; ++i) {
        uintptr_t base = (uintptr_t)&buffers[i];
        if (device >= base && device - base < transfers[i].size)
            return i;
    }
    abort();
}

static unsigned int buffer_bit(CUdeviceptr device) {
    return 1U << buffer_index(device);
}

static uint64_t byte_mask(size_t offset, size_t count) {
    assert(count != 0 && count < 64 && offset <= 64 - count);
    return ((UINT64_C(1) << count) - 1) << offset;
}

static void expect_flat_uploads(unsigned int selected) {
    for (unsigned int i = 0; i < allocated; ++i) {
        bool copy = (selected & (1U << i)) != 0;
        assert(transfers[i].uploaded == (copy ? byte_mask(0, transfers[i].size) : 0));
        assert(transfers[i].upload_calls == (unsigned)copy);
    }
}

static void expect_full_download(CUdeviceptr device) {
    unsigned int index                 = buffer_index(device);
    transfers[index].expected_download = byte_mask(0, transfers[index].size);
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
    allocated             = 0;
    upload_started        = false;
    memset(transfers, 0, sizeof(transfers));
    *context = &active;
    return CUDA_SUCCESS;
}

CUresult cuCtxDestroy(CUcontext context) {
    assert(context == &active && active);
    if (!failed) {
        assert(synchronized);
        for (unsigned int i = 0; i < allocated; ++i) {
            uint64_t expected = transfers[i].expected_download;
            assert(transfers[i].downloaded == expected);
            // Each run of contiguous bytes should be one copy call.
            uint64_t starts = expected & ~(expected << 1);
            assert(transfers[i].download_calls == (unsigned)__builtin_popcountll(starts));
        }
    }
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
    transfers[allocated].size = bytes;
    memset(&buffers[allocated], 0xA5, bytes);
    *device = (uintptr_t)&buffers[allocated++];
    return CUDA_SUCCESS;
}

CUresult cuMemcpyHtoD(CUdeviceptr device, const void* host, size_t bytes) {
    unsigned int index  = buffer_index(device);
    size_t       offset = device - (uintptr_t)&buffers[index];
    uint64_t     mask   = byte_mask(offset, bytes);
    assert(active && !synchronized && !(transfers[index].uploaded & mask) && bytes <= transfers[index].size - offset);
    if (upload_started && fail_at("upload"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy((void*)device, host, bytes);
    transfers[index].uploaded |= mask;
    ++transfers[index].upload_calls;
    upload_started = true;
    return CUDA_SUCCESS;
}

CUresult cuMemcpyDtoH(void* host, CUdeviceptr device, size_t bytes) {
    unsigned int index  = buffer_index(device);
    size_t       offset = device - (uintptr_t)&buffers[index];
    uint64_t     mask   = byte_mask(offset, bytes);
    assert(active && synchronized && !(mask & ~transfers[index].expected_download) &&
           !(mask & transfers[index].downloaded));
    if (fail_at("download"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy(host, (const void*)device, bytes);
    transfers[index].downloaded |= mask;
    ++transfers[index].download_calls;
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
    expect_flat_uploads(buffer_bit(left_device) | buffer_bit(right_device));
    if (uses_accumulator) {
        assert(out != left && (out == right) == (launches != 0));
        expect_full_download(left_device);
    } else {
        assert(out != right && (out == left) == (launches != 0));
    }
    expect_full_download(out_device);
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
    expect_flat_uploads(buffer_bit(source_device) | buffer_bit(state_device));
    expect_full_download(result_device);
    expect_full_download(state_device);
    result->code  = source->code;
    result->ready = source->ready;
    result->value = source->value + state->value;
    state->value += 1.0;
}

static void launch_graph_kernel(void** params) {
    Graph*      graph  = (Graph*)*(CUdeviceptr*)params[0];
    const Node* source = (const Node*)*(CUdeviceptr*)params[1];
    Node*       alias  = (Node*)*(CUdeviceptr*)params[2];
    Node*       first  = graph->head;
    assert(allocated == 9 && launches == 0);
    const unsigned int root    = buffer_index((uintptr_t)graph);
    const unsigned int members = buffer_index((uintptr_t)graph->members);
    const unsigned int output  = buffer_index((uintptr_t)graph->output);
    assert(transfers[root].size == sizeof(Graph));
    assert(transfers[members].size == 2 * sizeof(void*));
    assert(transfers[output].size == sizeof(Grid));
    assert(graph->members[0] == first && graph->members[1] == alias);
    assert(first->next == alias && alias->next == first && !source->next && !graph->optional);
    const uint64_t root_links = byte_mask(0, offsetof(Graph, valid));
    assert(transfers[root].uploaded == root_links && transfers[root].upload_calls == 4);
    assert(transfers[members].uploaded == byte_mask(0, transfers[members].size) &&
           transfers[members].upload_calls == 2);
    assert(!transfers[output].uploaded);
    transfers[root].expected_download = byte_mask(0, sizeof(Graph)) & ~root_links;
    const uint64_t node_data =
        byte_mask(0, offsetof(Node, next)) | byte_mask(offsetof(Node, visits), sizeof(Node) - offsetof(Node, visits));
    const Node* nodes[] = {source, first, alias};
    for (unsigned int i = 0; i < sizeof(nodes) / sizeof(nodes[0]); ++i) {
        unsigned int node = buffer_index((uintptr_t)nodes[i]);
        unsigned int grid = buffer_index((uintptr_t)nodes[i]->grid);
        assert(transfers[node].size == sizeof(Node) && transfers[node].uploaded == byte_mask(0, sizeof(Node)));
        assert(transfers[node].upload_calls == 4);
        assert(transfers[grid].size == sizeof(Grid) && transfers[grid].uploaded == byte_mask(0, sizeof(Grid)));
        assert(transfers[grid].upload_calls == 1);
        if (nodes[i] != source) {
            transfers[node].expected_download = node_data;
            expect_full_download((uintptr_t)nodes[i]->grid);
        }
    }
    expect_full_download((uintptr_t)graph->output);
    int32_t value = (*source->grid)[0][0] + alias->value + first->value;
    graph->valid  = true;
    first->value  = value;
    ++first->visits;
    (*alias->grid)[1][1] = value + 1;
    const Grid values    = {{value, 2}, {3, 4}};
    memcpy(graph->output, values, sizeof(values));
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

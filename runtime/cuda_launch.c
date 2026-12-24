#include "cuda_launch_abi.h"

#include <cuda.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

_Noreturn void blink_cuda_invalid_dimension(const char* location, const char* dimension) {
    fprintf(stderr, "%s: GPU launch %s dimension must be a positive u32.\n", location, dimension);
    exit(EXIT_FAILURE);
}

static _Noreturn void launch_error(const char* location, const char* kernel, const char* operation, CUresult status) {
    const char* name    = NULL;
    const char* message = NULL;
    cuGetErrorName(status, &name);
    cuGetErrorString(status, &message);
    fprintf(stderr, "%s: CUDA kernel %s: %s failed (%s, %d): %s\n", location, kernel, operation,
            name ? name : "unknown CUDA error", (int)status, message ? message : "no driver description");
    exit(EXIT_FAILURE);
}

#define NO_BUFFER SIZE_MAX

typedef struct {
    size_t offset;
    size_t target;
} BufferEdge;

typedef struct {
    unsigned char*               host;
    const BlinkCudaBufferLayout* layout;
    CUdeviceptr                  device;
    uint32_t                     directions;
    size_t                       next_pending;
    bool                         queued;
    BufferEdge*                  edges;
    size_t                       edge_count;
} DeviceBuffer;

typedef struct {
    DeviceBuffer* buffers;
    size_t        count;
    size_t        capacity;
    size_t        pending;
} TransferGraph;

static int overlaps(const DeviceBuffer* buffer, const void* host, size_t bytes) {
    if (buffer->layout->bytes == 0 || bytes == 0)
        return 0;
    uintptr_t first  = (uintptr_t)buffer->host;
    uintptr_t second = (uintptr_t)host;
    return first <= second ? second - first < buffer->layout->bytes : first - second < bytes;
}

static CUresult find_or_add_buffer(TransferGraph* graph, void* host, const BlinkCudaBufferLayout* layout, size_t* index,
                                   const char** operation) {
    for (size_t i = 0; i < graph->count; ++i) {
        const DeviceBuffer* buffer = &graph->buffers[i];
        if (buffer->host == host && buffer->layout->bytes == layout->bytes) {
            if (buffer->layout != layout && (buffer->layout->reference_count || layout->reference_count)) {
                *operation = "transferring aliased buffers with incompatible reference layouts";
                return CUDA_ERROR_INVALID_VALUE;
            }
            *index = i;
            return CUDA_SUCCESS;
        }
        if (overlaps(buffer, host, layout->bytes)) {
            *operation = "transferring partially overlapping buffer arguments";
            return CUDA_ERROR_INVALID_VALUE;
        }
    }
    if (graph->count == graph->capacity) {
        *operation = "allocating CUDA buffer graph";
        if (graph->capacity > SIZE_MAX / sizeof(*graph->buffers) / 2)
            return CUDA_ERROR_OUT_OF_MEMORY;
        size_t        capacity = graph->capacity ? graph->capacity * 2 : 8;
        DeviceBuffer* buffers  = realloc(graph->buffers, capacity * sizeof(*buffers));
        if (!buffers)
            return CUDA_ERROR_OUT_OF_MEMORY;
        graph->buffers  = buffers;
        graph->capacity = capacity;
    }
    *index                 = graph->count++;
    graph->buffers[*index] = (DeviceBuffer){.host = host, .layout = layout};
    return CUDA_SUCCESS;
}

static void merge_directions(TransferGraph* graph, size_t index, uint32_t directions) {
    DeviceBuffer* buffer = &graph->buffers[index];
    if ((buffer->directions | directions) == buffer->directions)
        return;
    buffer->directions |= directions;
    if (!buffer->queued) {
        buffer->queued       = true;
        buffer->next_pending = graph->pending;
        graph->pending       = index;
    }
}

static CUresult discover_edges(TransferGraph* graph, size_t index, const char** operation) {
    const DeviceBuffer*          buffer = &graph->buffers[index];
    const BlinkCudaBufferLayout* layout = buffer->layout;
    if (!layout->reference_count || buffer->edges)
        return CUDA_SUCCESS;

    const unsigned char* host       = buffer->host;
    size_t               edge_count = 0;
    for (size_t i = 0; i < layout->reference_count; ++i)
        edge_count += layout->references[i].count;

    *operation        = "allocating CUDA buffer references";
    BufferEdge* edges = calloc(edge_count, sizeof(*edges));
    if (!edges)
        return CUDA_ERROR_OUT_OF_MEMORY;
    graph->buffers[index].edges      = edges;
    graph->buffers[index].edge_count = edge_count;

    size_t next = 0;
    for (size_t i = 0; i < layout->reference_count; ++i) {
        const BlinkCudaReference* reference = &layout->references[i];
        for (size_t j = 0; j < reference->count; ++j) {
            size_t offset = reference->offset + j * reference->stride;
            void*  target;
            memcpy(&target, host + offset, sizeof(target));
            size_t child = NO_BUFFER;
            if (target) {
                CUresult status = find_or_add_buffer(graph, target, reference->target, &child, operation);
                if (status != CUDA_SUCCESS)
                    return status;
            }
            edges[next++] = (BufferEdge){offset, child};
        }
    }
    return CUDA_SUCCESS;
}

static CUresult group_buffers(TransferGraph* graph, void** arguments, const BlinkCudaBufferArgument* transfers,
                              size_t transfer_count, const char** operation) {
    if (!transfer_count)
        return CUDA_SUCCESS;
    *operation    = "allocating CUDA buffer roots";
    size_t* roots = calloc(transfer_count, sizeof(*roots));
    if (!roots)
        return CUDA_ERROR_OUT_OF_MEMORY;

    CUresult status = CUDA_SUCCESS;
    for (size_t i = 0; i < transfer_count && status == CUDA_SUCCESS; ++i) {
        const BlinkCudaBufferArgument* transfer = &transfers[i];
        void*                          host     = arguments[transfer->parameter];
        if (!host) {
            *operation = "transferring a null buffer argument";
            status     = CUDA_ERROR_INVALID_VALUE;
            break;
        }
        status = find_or_add_buffer(graph, host, transfer->layout, &roots[i], operation);
        if (status == CUDA_SUCCESS)
            merge_directions(graph, roots[i], transfer->directions);
    }

    // Revisit a node when it gains a direction through another root or cycle.
    while (status == CUDA_SUCCESS && graph->pending != NO_BUFFER) {
        size_t index                 = graph->pending;
        graph->pending               = graph->buffers[index].next_pending;
        graph->buffers[index].queued = false;
        status                       = discover_edges(graph, index, operation);
        if (status == CUDA_SUCCESS) {
            const DeviceBuffer* buffer = &graph->buffers[index];
            for (size_t i = 0; i < buffer->edge_count; ++i)
                if (buffer->edges[i].target != NO_BUFFER)
                    merge_directions(graph, buffer->edges[i].target, buffer->directions);
        }
    }

    if (status == CUDA_SUCCESS)
        for (size_t i = 0; i < transfer_count; ++i)
            arguments[transfers[i].parameter] = &graph->buffers[roots[i]].device;
    free(roots);
    return status;
}

static uintptr_t device_reference(const TransferGraph* graph, const BufferEdge* edge) {
    return edge->target == NO_BUFFER ? 0 : (uintptr_t)graph->buffers[edge->target].device;
}

static CUresult upload_buffers(TransferGraph* graph, const char** operation) {
    // Allocate every object before writing any device addresses.
    *operation = "cuMemAlloc";
    for (size_t i = 0; i < graph->count; ++i) {
        DeviceBuffer* buffer = &graph->buffers[i];
        size_t        bytes  = buffer->layout->bytes;
        CUresult      status = cuMemAlloc(&buffer->device, bytes ? bytes : 1);
        if (status != CUDA_SUCCESS)
            return status;
    }

    for (size_t i = 0; i < graph->count; ++i) {
        const DeviceBuffer* buffer = &graph->buffers[i];
        size_t              bytes  = buffer->layout->bytes;
        if ((buffer->directions & BLINK_CUDA_UPLOAD) && bytes != 0) {
            unsigned char* staging = NULL;
            if (buffer->edge_count) {
                *operation = "allocating CUDA upload staging memory";
                staging    = malloc(bytes);
                if (!staging)
                    return CUDA_ERROR_OUT_OF_MEMORY;
                memcpy(staging, buffer->host, bytes);
                for (size_t j = 0; j < buffer->edge_count; ++j) {
                    const BufferEdge* edge    = &buffer->edges[j];
                    uintptr_t         address = device_reference(graph, edge);
                    memcpy(staging + edge->offset, &address, sizeof(address));
                }
            }
            *operation      = "cuMemcpyHtoD";
            CUresult status = cuMemcpyHtoD(buffer->device, staging ? staging : buffer->host, bytes);
            free(staging);
            if (status != CUDA_SUCCESS)
                return status;
        } else {
            // Output-only objects need their device references, but no original scalar data.
            *operation = "cuMemcpyHtoD";
            for (size_t j = 0; j < buffer->edge_count; ++j) {
                const BufferEdge* edge    = &buffer->edges[j];
                uintptr_t         address = device_reference(graph, edge);
                CUresult          status  = cuMemcpyHtoD(buffer->device + edge->offset, &address, sizeof(address));
                if (status != CUDA_SUCCESS)
                    return status;
            }
        }
    }
    return CUDA_SUCCESS;
}

static CUresult download_buffers(const TransferGraph* graph, const char** operation) {
    for (size_t i = 0; i < graph->count; ++i) {
        const DeviceBuffer* buffer = &graph->buffers[i];
        size_t              bytes  = buffer->layout->bytes;
        if (!(buffer->directions & BLINK_CUDA_DOWNLOAD) || bytes == 0)
            continue;

        unsigned char* staging = NULL;
        if (buffer->edge_count) {
            *operation = "allocating CUDA download staging memory";
            staging    = malloc(bytes);
            if (!staging)
                return CUDA_ERROR_OUT_OF_MEMORY;
        }
        *operation      = "cuMemcpyDtoH";
        CUresult status = cuMemcpyDtoH(staging ? staging : buffer->host, buffer->device, bytes);
        if (status == CUDA_SUCCESS && staging) {
            for (size_t j = 0; j < buffer->edge_count; ++j) {
                size_t offset = buffer->edges[j].offset;
                memcpy(staging + offset, buffer->host + offset, sizeof(void*));
            }
            memcpy(buffer->host, staging, bytes);
        }
        free(staging);
        if (status != CUDA_SUCCESS)
            return status;
    }
    return CUDA_SUCCESS;
}

static void free_graph(TransferGraph* graph) {
    for (size_t i = 0; i < graph->count; ++i)
        free(graph->buffers[i].edges);
    free(graph->buffers);
}

static void launch(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                   uint32_t bx, uint32_t by, uint32_t bz, void** arguments, const BlinkCudaBufferArgument* transfers,
                   size_t transfer_count) {
    CUdevice   device;
    CUcontext  context;
    CUmodule   module;
    CUfunction function;

    CUresult status = cuInit(0);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, "cuInit", status);
    status = cuDeviceGet(&device, 0);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, "cuDeviceGet", status);
    status = cuCtxCreate(&context, 0, device);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, "cuCtxCreate", status);

    TransferGraph graph     = {.pending = NO_BUFFER};
    const char*   operation = "cuModuleLoadData";
    status                  = cuModuleLoadData(&module, ptx);
    if (status == CUDA_SUCCESS) {
        operation = "cuModuleGetFunction";
        status    = cuModuleGetFunction(&function, module, kernel);
    }
    if (status == CUDA_SUCCESS)
        status = group_buffers(&graph, arguments, transfers, transfer_count, &operation);
    if (status == CUDA_SUCCESS)
        status = upload_buffers(&graph, &operation);
    if (status == CUDA_SUCCESS) {
        operation = "cuLaunchKernel";
        status    = cuLaunchKernel(function, gx, gy, gz, bx, by, bz, 0, NULL, arguments, NULL);
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuCtxSynchronize";
        status    = cuCtxSynchronize();
    }
    if (status == CUDA_SUCCESS)
        status = download_buffers(&graph, &operation);

    // The per-launch context owns the device allocations and loaded module.
    CUresult cleanup = cuCtxDestroy(context);
    free_graph(&graph);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, operation, status);
    if (cleanup != CUDA_SUCCESS)
        launch_error(location, kernel, "cuCtxDestroy", cleanup);
}

void blink_cuda_launch(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                       uint32_t bx, uint32_t by, uint32_t bz, void** arguments) {
    launch(ptx, kernel, location, gx, gy, gz, bx, by, bz, arguments, NULL, 0);
}

void blink_cuda_launch_buffers(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy,
                               uint32_t gz, uint32_t bx, uint32_t by, uint32_t bz, void** arguments,
                               const BlinkCudaBufferArgument* transfers, size_t transfer_count) {
    launch(ptx, kernel, location, gx, gy, gz, bx, by, bz, arguments, transfers, transfer_count);
}

#include <cuda.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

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

typedef struct {
    size_t parameter;
    size_t bytes;
} ArrayArgument;

typedef struct {
    void*       host;
    size_t      bytes;
    CUdeviceptr device;
} DeviceArray;

static int overlaps(const DeviceArray* array, const void* host, size_t bytes) {
    if (array->bytes == 0 || bytes == 0)
        return 0;
    uintptr_t first  = (uintptr_t)array->host;
    uintptr_t second = (uintptr_t)host;
    return first <= second ? second - first < array->bytes : first - second < bytes;
}

static CUresult upload_arrays(void** arguments, const ArrayArgument* transfers, size_t transfer_count,
                              DeviceArray* arrays, size_t* array_count, const char** operation) {
    for (size_t i = 0; i < transfer_count; ++i) {
        ArrayArgument transfer = transfers[i];
        void*         host     = arguments[transfer.parameter];
        if (!host) {
            *operation = "transferring a null array argument";
            return CUDA_ERROR_INVALID_VALUE;
        }

        size_t slot = 0;
        for (; slot < *array_count; ++slot) {
            if (arrays[slot].host == host && arrays[slot].bytes == transfer.bytes)
                break;
            if (overlaps(&arrays[slot], host, transfer.bytes)) {
                *operation = "transferring partially overlapping array arguments";
                return CUDA_ERROR_INVALID_VALUE;
            }
        }

        DeviceArray* array = &arrays[slot];
        if (slot == *array_count) {
            array->host     = host;
            array->bytes    = transfer.bytes;
            *operation      = "cuMemAlloc";
            CUresult status = cuMemAlloc(&array->device, transfer.bytes ? transfer.bytes : 1);
            if (status != CUDA_SUCCESS)
                return status;
            ++*array_count;
            if (transfer.bytes != 0) {
                *operation = "cuMemcpyHtoD";
                status     = cuMemcpyHtoD(array->device, host, transfer.bytes);
                if (status != CUDA_SUCCESS)
                    return status;
            }
        }

        arguments[transfer.parameter] = &array->device;
    }
    return CUDA_SUCCESS;
}

static CUresult download_arrays(const DeviceArray* arrays, size_t count) {
    for (size_t i = 0; i < count; ++i) {
        if (arrays[i].bytes == 0)
            continue;
        CUresult status = cuMemcpyDtoH(arrays[i].host, arrays[i].device, arrays[i].bytes);
        if (status != CUDA_SUCCESS)
            return status;
    }
    return CUDA_SUCCESS;
}

static void launch(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                   uint32_t bx, uint32_t by, uint32_t bz, void** arguments, const ArrayArgument* transfers,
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

    DeviceArray* arrays      = transfer_count != 0 ? calloc(transfer_count, sizeof(*arrays)) : NULL;
    size_t       array_count = 0;
    const char*  operation   = "allocating CUDA array transfer metadata";
    status                   = CUDA_ERROR_OUT_OF_MEMORY;
    if (transfer_count == 0 || arrays) {
        operation = "cuModuleLoadData";
        status    = cuModuleLoadData(&module, ptx);
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuModuleGetFunction";
        status    = cuModuleGetFunction(&function, module, kernel);
    }
    if (status == CUDA_SUCCESS)
        status = upload_arrays(arguments, transfers, transfer_count, arrays, &array_count, &operation);
    if (status == CUDA_SUCCESS) {
        operation = "cuLaunchKernel";
        status    = cuLaunchKernel(function, gx, gy, gz, bx, by, bz, 0, NULL, arguments, NULL);
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuCtxSynchronize";
        status    = cuCtxSynchronize();
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuMemcpyDtoH";
        status    = download_arrays(arrays, array_count);
    }

    // The per-launch context owns the device allocations and loaded module.
    CUresult cleanup = cuCtxDestroy(context);
    free(arrays);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, operation, status);
    if (cleanup != CUDA_SUCCESS)
        launch_error(location, kernel, "cuCtxDestroy", cleanup);
}

void blink_cuda_launch(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                       uint32_t bx, uint32_t by, uint32_t bz, void** arguments) {
    launch(ptx, kernel, location, gx, gy, gz, bx, by, bz, arguments, NULL, 0);
}

void blink_cuda_launch_arrays(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy,
                              uint32_t gz, uint32_t bx, uint32_t by, uint32_t bz, void** arguments,
                              const ArrayArgument* transfers, size_t transfer_count) {
    launch(ptx, kernel, location, gx, gy, gz, bx, by, bz, arguments, transfers, transfer_count);
}

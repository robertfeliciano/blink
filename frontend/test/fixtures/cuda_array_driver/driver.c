#include "cuda.h"

#include <assert.h>
#include <stdlib.h>
#include <string.h>

static float        buffers[3][4];
static unsigned int allocated, uploaded, downloaded, launches;
static int          active, synchronized, failed;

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
    allocated = uploaded = downloaded = 0;
    *context                          = &active;
    return CUDA_SUCCESS;
}

CUresult cuCtxDestroy(CUcontext context) {
    assert(context == &active && active);
    if (!failed)
        assert(synchronized && downloaded == allocated);
    active = 0;
    return CUDA_SUCCESS;
}

CUresult cuModuleLoadData(CUmodule* module, const void* image) {
    assert(active && strstr(image, ".visible .entry _BLM1_10vector_add_3add(") != NULL);
    *module = &active;
    return CUDA_SUCCESS;
}

CUresult cuModuleGetFunction(CUfunction* function, CUmodule module, const char* name) {
    assert(module == &active && strcmp(name, "_BLM1_10vector_add_3add") == 0);
    *function = &active;
    return CUDA_SUCCESS;
}

CUresult cuMemAlloc(CUdeviceptr* device, size_t bytes) {
    assert(active && allocated < 3 && bytes == sizeof(buffers[0]));
    *device = (uintptr_t)buffers[allocated++];
    return CUDA_SUCCESS;
}

CUresult cuMemcpyHtoD(CUdeviceptr device, const void* host, size_t bytes) {
    assert(active && !synchronized && uploaded < allocated && bytes == sizeof(buffers[0]));
    if (uploaded == 1 && fail_at("upload"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy((void*)device, host, bytes);
    ++uploaded;
    return CUDA_SUCCESS;
}

CUresult cuMemcpyDtoH(void* host, CUdeviceptr device, size_t bytes) {
    assert(active && synchronized && downloaded < allocated && bytes == sizeof(buffers[0]));
    if (fail_at("download"))
        return CUDA_ERROR_INVALID_VALUE;
    memcpy(host, (const void*)device, bytes);
    ++downloaded;
    return CUDA_SUCCESS;
}

CUresult cuLaunchKernel(CUfunction function, unsigned int gx, unsigned int gy, unsigned int gz, unsigned int bx,
                        unsigned int by, unsigned int bz, unsigned int shared, CUstream stream, void** params,
                        void** extra) {
    assert(active && function == &active && !synchronized && !failed);
    assert(gx == 1 && gy == 1 && gz == 1 && bx == 8 && by == 1 && bz == 1);
    assert(shared == 0 && !stream && !extra);
    const float* left  = (const float*)*(CUdeviceptr*)params[0];
    const float* right = (const float*)*(CUdeviceptr*)params[1];
    uint32_t     count = *(uint32_t*)params[2];
    float*       out   = (float*)*(CUdeviceptr*)params[3];
    assert(count == 4 && right != left && right != out);
    assert(allocated == (launches == 0 ? 3 : 2) && uploaded == allocated);
    assert((left == out) == (launches != 0));
    for (uint32_t i = 0; i < count; ++i)
        out[i] = left[i] + right[i];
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

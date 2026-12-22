#include <assert.h>
#include <cuda.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

static char       context_handle;
static char       module_handle;
static char       function_handle;
static const char kernel_name[] = "_BLM1_7kernels_15inspect_threads";
static unsigned   next_step;

static void expect_step(unsigned step) {
    assert(next_step == step);
    ++next_step;
}

CUresult CUDAAPI cuInit(unsigned flags) {
    expect_step(0);
    assert(flags == 0);
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuDeviceGet(CUdevice* device, int ordinal) {
    expect_step(1);
    assert(ordinal == 0);
    *device = 0;
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuCtxCreate(CUcontext* context, unsigned flags, CUdevice device) {
    expect_step(2);
    assert(flags == 0 && device == 0);
    *context = (void*)&context_handle;
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuModuleLoadData(CUmodule* module, const void* image) {
    expect_step(3);
    assert(strstr(image, ".target sm_53") != NULL);
    assert(strstr(image, ".entry _BLM1_7kernels_15inspect_threads(") != NULL);
    *module = (void*)&module_handle;
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuModuleGetFunction(CUfunction* function, CUmodule module, const char* name) {
    expect_step(4);
    assert(module == (void*)&module_handle);
    assert(strcmp(name, kernel_name) == 0);
    *function = (void*)&function_handle;
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuLaunchKernel(CUfunction function, unsigned gx, unsigned gy, unsigned gz, unsigned bx, unsigned by,
                                unsigned bz, unsigned shared, CUstream stream, void** params, void** extra) {
    expect_step(5);
    assert(function == (void*)&function_handle);
    assert(gx == 16 && gy == 1 && gz == 1);
    assert(bx == 256 && by == 1 && bz == 1);
    assert(shared == 0 && stream == NULL && extra == NULL);
    assert(*(const uint32_t*)params[0] == 4096);
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuCtxSynchronize(void) {
    expect_step(6);
    return getenv("BLINK_TEST_CUDA_SYNC_FAILURE") ? CUDA_ERROR_LAUNCH_FAILED : CUDA_SUCCESS;
}

CUresult CUDAAPI cuCtxDestroy(CUcontext context) {
    expect_step(7);
    assert(context == (void*)&context_handle);
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuGetErrorName(CUresult result, const char** name) {
    assert(result == CUDA_ERROR_LAUNCH_FAILED);
    *name = "CUDA_ERROR_LAUNCH_FAILED";
    return CUDA_SUCCESS;
}

CUresult CUDAAPI cuGetErrorString(CUresult result, const char** message) {
    assert(result == CUDA_ERROR_LAUNCH_FAILED);
    *message = "simulated CUDA synchronization failure";
    return CUDA_SUCCESS;
}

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

void blink_cuda_launch(const char* ptx, const char* kernel, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                       uint32_t bx, uint32_t by, uint32_t bz, void** arguments) {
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

    const char* operation = "cuModuleLoadData";
    status                = cuModuleLoadData(&module, ptx);
    if (status == CUDA_SUCCESS) {
        operation = "cuModuleGetFunction";
        status    = cuModuleGetFunction(&function, module, kernel);
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuLaunchKernel";
        status    = cuLaunchKernel(function, gx, gy, gz, bx, by, bz, 0, NULL, arguments, NULL);
    }
    if (status == CUDA_SUCCESS) {
        operation = "cuCtxSynchronize";
        status    = cuCtxSynchronize();
    }

    // Destroying this context also releases its loaded module.
    CUresult cleanup = cuCtxDestroy(context);
    if (status != CUDA_SUCCESS)
        launch_error(location, kernel, operation, status);
    if (cleanup != CUDA_SUCCESS)
        launch_error(location, kernel, "cuCtxDestroy", cleanup);
}

#pragma once

// Driver API subset used by the CUDA array launch tests.
#include <stddef.h>
#include <stdint.h>

typedef int       CUresult;
typedef int       CUdevice;
typedef void*     CUcontext;
typedef void*     CUmodule;
typedef void*     CUfunction;
typedef void*     CUstream;
typedef uintptr_t CUdeviceptr;

enum { CUDA_SUCCESS = 0, CUDA_ERROR_INVALID_VALUE = 1, CUDA_ERROR_OUT_OF_MEMORY = 2, CUDA_ERROR_LAUNCH_FAILED = 719 };

CUresult cuInit(unsigned int flags);
CUresult cuDeviceGet(CUdevice* device, int ordinal);
CUresult cuCtxCreate(CUcontext* context, unsigned int flags, CUdevice device);
CUresult cuCtxDestroy(CUcontext context);
CUresult cuCtxSynchronize(void);
CUresult cuModuleLoadData(CUmodule* module, const void* image);
CUresult cuModuleGetFunction(CUfunction* function, CUmodule module, const char* name);
CUresult cuMemAlloc(CUdeviceptr* device, size_t bytes);
CUresult cuMemcpyHtoD(CUdeviceptr device, const void* host, size_t bytes);
CUresult cuMemcpyDtoH(void* host, CUdeviceptr device, size_t bytes);
CUresult cuLaunchKernel(CUfunction function, unsigned int gx, unsigned int gy, unsigned int gz, unsigned int bx,
                        unsigned int by, unsigned int bz, unsigned int shared, CUstream stream, void** params,
                        void** extra);
CUresult cuGetErrorName(CUresult status, const char** name);
CUresult cuGetErrorString(CUresult status, const char** message);

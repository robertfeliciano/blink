#include <assert.h>
#include <stdlib.h>
#include <string.h>

static int mode_is(const char* name) {
    const char* mode = getenv("BLINK_TEST_CUDA_DEVICE");
    return mode && strcmp(mode, name) == 0;
}

int cuInit(unsigned int flags) {
    assert(flags == 0 && !mode_is("forbidden"));
    return mode_is("absent") ? 100 : 0;
}

int cuDeviceGet(int* device, int ordinal) {
    assert(ordinal == 0);
    *device = 42;
    return 0;
}

int cuDeviceGetAttribute(int* value, int attribute, int device) {
    assert(device == 42 && (attribute == 75 || attribute == 76));
    *value = attribute == 75 ? (mode_is("unsupported") ? 99 : 8) : 7;
    return 0;
}

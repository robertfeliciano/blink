#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int32_t next_step = 1;

void expect_step(int32_t step) {
    assert(step == next_step);
    next_step++;
}

void blink_cuda_launch(const char* ptx, const char* symbol, const char* location, uint32_t gx, uint32_t gy, uint32_t gz,
                       uint32_t bx, uint32_t by, uint32_t bz, void** arguments) {
    assert(strstr(ptx, ".target sm_53") != NULL);
    if (strcmp(symbol, "_BLM1_7kernels_4noop") == 0) {
        expect_step(7);
        assert(strstr(ptx, ".entry _BLM1_7kernels_4noop(") != NULL);
        assert(strstr(location, "main.bl[10.5-") != NULL);
        assert(gx == 1 && gy == 1 && gz == 1);
        assert(bx == 1 && by == 1 && bz == 1);
        assert(arguments == NULL);
        return;
    }
    expect_step(5);
    assert(strcmp(symbol, "_BLM1_7kernels_7inspect") == 0);
    assert(strstr(ptx, ".entry _BLM1_7kernels_7inspect(") != NULL);
    assert(strstr(location, "main.bl[8.5-") != NULL);
    assert(gx == UINT32_MAX && gy == 4 && gz == 1);
    assert(bx == 4 && by == 8 && bz == 2);

    assert(*(const uint8_t*)arguments[0] == 1);
    assert(*(const int8_t*)arguments[1] == -8);
    assert(*(const uint16_t*)arguments[2] == 65530);
    assert(*(const int32_t*)arguments[3] == -42);
    assert(*(const uint64_t*)arguments[4] == UINT64_C(4294967299));
    assert(*(const float*)arguments[5] == 1.25f);
    assert(*(const double*)arguments[6] == -2.5);
}

void blink_cuda_invalid_dimension(const char* location, const char* dimension) {
    fprintf(stderr, "%s %s\n", location, dimension);
    exit(1);
}

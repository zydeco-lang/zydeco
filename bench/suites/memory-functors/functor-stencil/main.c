#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static void step0(volatile uint64_t *dst, uint64_t peer) {
    uint64_t cur = *dst;
    *dst = cur * UINT64_C(6364136223846793005) + peer + UINT64_C(1442695040888963407);
}

static void step1(volatile uint64_t *dst, uint64_t peer) {
    uint64_t cur = *dst;
    *dst = cur * UINT64_C(2862933555777941757) + peer + UINT64_C(3037000493);
}

int main(int argc, char **argv) {
    if (argc < 2) {
        return 2;
    }
    long n = strtol(argv[1], NULL, 10);
    volatile uint64_t *slots = (volatile uint64_t *)malloc(2 * sizeof(uint64_t));
    if (!slots) {
        return 41;
    }
    slots[0] = 1;
    slots[1] = 2;
    for (long i = 0; i < n; ++i) {
        uint64_t peer1 = slots[1];
        step0(&slots[0], peer1);
        uint64_t peer0 = slots[0];
        step1(&slots[1], peer0);
    }
    int64_t final0 = (int64_t)slots[0];
    free((void *)slots);
    printf("%" PRId64 "\n", final0);
    return 0;
}

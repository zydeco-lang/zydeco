#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    int64_t length;
    int64_t padding;
    uint64_t elements[64];
} HeaderArray;

int main(int argc, char **argv) {
    if (argc < 2) {
        return 2;
    }
    long n = strtol(argv[1], NULL, 10);
    HeaderArray *arr = (HeaderArray *)calloc(1, sizeof(HeaderArray));
    if (!arr) {
        return 41;
    }
    arr->length = 64;
    for (int i = 0; i < 64; ++i) {
        arr->elements[i] = (uint64_t)(i + 1);
    }
    uint64_t acc = 1;
    for (long iter = 0; iter < n; ++iter) {
        int64_t count = arr->length;
        if (count < 0 || count > 64) {
            free(arr);
            return 41;
        }
        long idx0 = iter % count;
        long idx1 = (iter * 7 + 3) % count;
        if (idx0 < 0 || idx0 >= 64 || idx1 < 0 || idx1 >= 64) {
            free(arr);
            return 41;
        }
        uint64_t v0 = arr->elements[idx0];
        uint64_t v1 = arr->elements[idx1];
        acc = acc * UINT64_C(6364136223846793005) + v0 + v1;
        arr->elements[idx0] = acc;
    }
    int64_t result = (int64_t)acc;
    free(arr);
    printf("%" PRId64 "\n", result);
    return 0;
}

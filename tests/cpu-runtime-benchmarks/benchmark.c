/* Original small implementations; protocol and algorithms match src/main.fe. */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int32_t scalar(int32_t n, int32_t seed, int32_t reps) {
    int32_t total = 0;
    for (int32_t r = 0; r < reps; ++r) {
        int32_t count = 0;
        for (int32_t q = seed; q < seed + n; ++q) {
            int32_t prime = q >= 2;
            for (int32_t d = 2; prime && d * d <= q; ++d)
                if (q % d == 0) prime = 0;
            count += prime;
        }
        total = (total + count) % 1000003;
        seed = (seed + total) % 1001;
    }
    return total;
}
static int32_t matrix(int32_t n, int32_t seed, int32_t reps) {
    int32_t *a = calloc((size_t)n * n + 1, sizeof(*a));
    int32_t *b = calloc((size_t)n * n + 1, sizeof(*b));
    if (!a || !b) exit(4);
    int32_t total = 0;
    for (int32_t r = 0; r < reps; ++r) {
        for (int32_t x = 0; x < n * n; ++x) {
            a[x] = (x + seed) % 17;
            b[x] = (3 * x + seed) % 17;
        }
        for (int32_t i = 0; i < n; ++i)
            for (int32_t j = 0; j < n; ++j) {
                int32_t cell = 0;
                for (int32_t k = 0; k < n; ++k)
                    cell += a[i * n + k] * b[k * n + j];
                total = (total + cell) % 1000003;
            }
        seed = (seed + total) % 1001;
    }
    free(a); free(b);
    return total;
}
int main(int argc, char **argv) {
    if (argc != 2 || (strcmp(argv[1], "scalar") && strcmp(argv[1], "matrix"))) return 2;
    unsigned char input[9];
    if (fread(input, 1, 9, stdin) != 9 || getchar() != EOF || ferror(stdin)) return 2;
    int32_t w[3] = {0};
    for (int i = 0; i < 9; ++i) w[i / 3] = w[i / 3] * 256 + input[i];
    int is_scalar = !strcmp(argv[1], "scalar");
    if (w[0] > (is_scalar ? 1000000 : 64) || w[1] > 1000 || w[2] > 100000) return 2;
    int32_t result = is_scalar ? scalar(w[0], w[1], w[2]) : matrix(w[0], w[1], w[2]);
    unsigned char out[3] = {(unsigned char)(result / 65536),
        (unsigned char)(result / 256 % 256), (unsigned char)(result % 256)};
    return fwrite(out, 1, 3, stdout) == 3 && fflush(stdout) == 0 ? 0 : 3;
}
